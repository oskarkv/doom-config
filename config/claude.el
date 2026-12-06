;;; config/claude.el -*- lexical-binding: t; -*-

;; Claude Code, which claude-code-ide runs in a ghostel terminal, and a
;; buffer to write its prompts in.

;;§ Setup

(after! claude-code-ide
  ;; ghostel draws Claude Code without vterm's flicker and broken
  ;; redraws, and lets evil set the cursor shape (see Terminals in
  ;; config.el). Its native module comes from Nix (see
  ;; ~/dotfiles/home.nix).
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; Let Claude use Emacs's xref, imenu, tree-sitter and project info
  ;; over MCP.
  (claude-code-ide-emacs-tools-setup))

;; I write my CLAUDE.md files (instructions for Claude Code) in org syntax.
(add-to-list 'auto-mode-alist '("/CLAUDE\\.md\\'" . org-mode))
;; And my Claude Code prompts, when I edit them in Claude Code's external
;; editor. Claude Code writes them to files named like this:
;; /tmp/claude-host-1000/claude-prompt-UUID.md
(add-to-list 'auto-mode-alist '("/claude-prompt-[^/]*\\.md\\'" . org-mode))

;; Check after upgrading: this reads claude-code-ide's internal
;; `claude-code-ide--session'. Check that `ok-select-claude-window' still
;; finds Claude's window.
(defun ok-claude-buffer-p (buffer)
  "Return non-nil if BUFFER is the terminal of a Claude Code session."
  (and (boundp 'claude-code-ide--session)
       (buffer-local-value 'claude-code-ide--session buffer)))

(defun ok-claude-window-p (window)
  "Return non-nil if WINDOW shows the terminal of a Claude Code session."
  (ok-claude-buffer-p (window-buffer window)))

(defun ok-select-claude-window ()
  "Select a window that shows Claude Code.
Take the first such window in the visible frames, in `next-window'
order starting after the selected window (so that with several, it
cycles through them). If there is none, show the current project's
Claude Code buffer with `claude-code-ide-switch-to-buffer'."
  (interactive)
  (if-let ((window (seq-find #'ok-claude-window-p
                             (window-list-1 (next-window nil nil 'visible)
                                            nil
                                            'visible))))
      (progn
        (unless (eq (window-frame window) (selected-frame))
          (select-frame-set-input-focus (window-frame window)))
        (select-window window))
    (claude-code-ide-switch-to-buffer)))

;; Claude Code turns on terminal mouse tracking, so ghostel sends it the
;; mouse wheel, and Claude then scrolls its own view inside a screenful
;; of the buffer, which hides the rest of the chat from searches. Let
;; the wheel scroll the Emacs buffer instead.
;;
;; Check after upgrading: this advises ghostel's internal
;; `ghostel--forward-scroll-event', which runs in the buffer under the
;; mouse and returns nil when the terminal did not take the event.
(defun ok-ghostel-forward-scroll-p (&rest _)
  "Return non-nil unless the current buffer is a Claude Code terminal."
  (not (ok-claude-buffer-p (current-buffer))))

(advice-add 'ghostel--forward-scroll-event :before-while
            #'ok-ghostel-forward-scroll-p)

;;§ Prompt buffer

;; Write prompts in an org buffer below Claude's window. In Claude's own
;; prompt, evil-ghostel only edits the line the cursor is on, and Claude's
;; external editor hides the chat until the editor is done.
;;
;; Check after upgrading: this reads Claude Code's screen: its prompt
;; between rows of ─, starting with ❯ and a no-break space, and "esc to
;; interrupt" above it while Claude works. It clears the prompt with
;; one C-c (two quit Claude). Check that `ok-claude-compose' still moves
;; typed text to the prompt buffer, and leaves Claude's prompt empty.

(defvar ok-claude-compose-height 30
  "Height in lines of the window that `ok-claude-compose' opens.")

(defvar-local ok-claude-compose-target nil
  "The Claude Code terminal buffer that the current prompt buffer is for.")

(defvar-local ok-claude-compose-buffer nil
  "The prompt buffer of the current Claude Code terminal buffer, or nil.")

(defun ok-claude-prompt-bounds (lines)
  "Return the indices (TOP . BOTTOM) of Claude Code's prompt in LINES.
LINES are the rows of a Claude Code terminal. Claude draws its prompt
between two rules: rows of ─ characters, where the top one has the
session's title in it once the session has one. The prompt's first row
starts with ❯ and a space (a no-break space, in Claude Code 2.1), and
the others with two spaces. BOTTOM is the index of the last row of
only ─, and TOP that of the last row before it that starts with ─. If
the row after TOP doesn't start with ❯ and a space, return nil."
  (let* ((bottom (cl-loop for line in lines
                          for i from 0
                          when (string-match-p "\\`─+\\'" line)
                          maximize i))
         (top (and bottom
                   (cl-loop for line in lines
                            for i below bottom
                            when (string-prefix-p "─" line)
                            maximize i))))
    (when (and top
               (string-match-p "\\`❯[ \u00a0]" (nth (1+ top) lines)))
      (cons top bottom))))

(defun ok-claude-prompt-draft (screen)
  "Return the text in Claude Code's prompt, as SCREEN shows it, or nil.
SCREEN is the text of a Claude Code terminal. The result is the rows
between the bounds from `ok-claude-prompt-bounds', each without its
first two characters (❯ and a space, or the indentation) and trailing
whitespace, joined with newlines, and with trailing whitespace removed.
Claude wraps long lines itself, so each wrapped row becomes a line."
  (let ((lines (split-string screen "\n")))
    (when-let ((bounds (ok-claude-prompt-bounds lines)))
      (string-trim-right
       (mapconcat (lambda (row)
                    (string-trim-right (substring row (min 2 (length row)))))
                  (seq-subseq lines (1+ (car bounds)) (cdr bounds))
                  "\n")))))

(defun ok-claude-busy-p (screen)
  "Return non-nil if SCREEN shows Claude Code working.
SCREEN is the text of a Claude Code terminal. Claude is working if one
of the 3 rows above the prompt (see `ok-claude-prompt-bounds') says
\"esc to interrupt\"."
  (let ((lines (split-string screen "\n")))
    (when-let ((bounds (ok-claude-prompt-bounds lines)))
      (seq-some (lambda (row) (string-search "esc to interrupt" row))
                (seq-subseq lines
                            (max 0 (- (car bounds) 3))
                            (car bounds))))))

(defun ok-display-below (window buffer height)
  "Show BUFFER in a new window HEIGHT lines high below WINDOW.
Return the new window. If WINDOW is a side window, the new window is a
side window on the same side, in the slot after WINDOW's; that is below
WINDOW on the left and right sides, but beside it at the top and
bottom."
  (if-let ((side (window-parameter window 'window-side)))
      (display-buffer-in-side-window
       buffer
       `((side . ,side)
         (slot . ,(1+ (or (window-parameter window 'window-slot) 0)))
         (window-height . ,height)))
    (let ((new (split-window window (- height) 'below)))
      (set-window-buffer new buffer)
      new)))

(define-minor-mode ok-claude-prompt-mode
  "Minor mode for Claude prompt buffers."
  :keymap (define-keymap "C-s" #'ok-claude-compose-hide))

(defun ok-claude-compose-new-buffer (target)
  "Return a new prompt buffer for the Claude Code terminal buffer TARGET."
  (let ((buffer (generate-new-buffer "*claude-prompt*")))
    (with-current-buffer buffer
      (org-mode)
      ;; solaire-mode (from Doom) gives buffers without a file another
      ;; background and current line face; make this one look like a
      ;; file's buffer.
      (when (bound-and-true-p solaire-mode)
        (solaire-mode -1))
      (setq-local ok-claude-compose-target target
                  ok-finish-function #'ok-claude-compose-finish)
      ;; Mark what I paste here, so that it reaches Claude as pasted
      ;; text (see `ok-claude-compose-finish').
      (add-hook 'yank-transform-functions #'ok-mark-yanked nil t)
      ;; Text properties are rear-sticky by default, so text typed right
      ;; after yanked text would be marked as yanked too.
      (setq-local text-property-default-nonsticky
                  (cons '(ok-yanked . t) text-property-default-nonsticky))
      (ok-finish-mode)
      (ok-claude-prompt-mode))
    buffer))

(defun ok-claude-compose ()
  "Open a buffer below the Claude Code window, to write a prompt in.
Run it in a Claude Code terminal buffer. If the terminal has a prompt
buffer that is still live (see `ok-claude-compose-hide'), open that
one, otherwise a new one. Move the text in Claude's prompt to the end
of the prompt buffer, on a line of its own, unless Claude is working,
since clearing the prompt (with C-c) would then interrupt it."
  (interactive)
  (let* ((target (current-buffer))
         (screen (buffer-substring-no-properties (point-min) (point-max)))
         (draft (ok-claude-prompt-draft screen))
         (busy (ok-claude-busy-p screen))
         (buffer (if (buffer-live-p ok-claude-compose-buffer)
                     ok-claude-compose-buffer
                   (setq-local ok-claude-compose-buffer
                               (ok-claude-compose-new-buffer target)))))
    (cond ((or (null draft) (string-empty-p draft))
           (setq draft nil))
          (busy
           (message "Claude is working, so its prompt's text stays there")
           (setq draft nil))
          (t (ghostel-send-key "c" "ctrl")))
    (when draft
      (with-current-buffer buffer
        (goto-char (point-max))
        (unless (bolp)
          (insert "\n"))
        (insert draft)))
    (select-window (or (get-buffer-window buffer)
                       (ok-display-below (selected-window)
                                         buffer
                                         ok-claude-compose-height)))
    (evil-insert-state)))

(defun ok-claude-compose-close (buffer)
  "Delete the window of prompt BUFFER, and select its Claude window.
The Claude window is the one showing BUFFER's `ok-claude-compose-target'."
  (let ((target (buffer-local-value 'ok-claude-compose-target buffer)))
    (when-let ((window (get-buffer-window buffer)))
      (ignore-errors (delete-window window)))
    (when-let ((window (and (buffer-live-p target)
                            (get-buffer-window target))))
      (select-window window))))

(defun ok-claude-compose-hide ()
  "Close the current prompt buffer's window, but keep the buffer.
Then select its Claude window. `ok-claude-compose' in that Claude
window opens the buffer again."
  (interactive)
  (ok-claude-compose-close (current-buffer)))

(map! :after evil-ghostel
      :map evil-ghostel-mode-map
      :ni "C-s" (ok-conditional-key
                 (lambda () (ok-claude-buffer-p (current-buffer)))
                 #'ok-claude-compose))

(defun ok-mark-yanked (string)
  "Return a copy of STRING with text property `ok-yanked' t on all of it.
For `yank-transform-functions'."
  (let ((copy (copy-sequence string)))
    (add-text-properties 0 (length copy) '(ok-yanked t) copy)
    copy))

;; Check after upgrading: this uses ghostel's internal
;; `ghostel--paste-text', and depends on Claude Code turning a typed
;; [Image #N] back into its image, and on a space closing its
;; completion list. Check that an image pasted in Claude's prompt
;; survives `ok-claude-compose' and sending, and that a message ending
;; in @word is sent.
(defun ok-claude-compose-finish (send)
  "Close the current prompt buffer and its window.
If SEND is non-nil, first send the buffer's text, without surrounding
whitespace, to its Claude Code terminal (`ok-claude-compose-target'),
then a space and RET. Text that was yanked into the buffer (marked by
`ok-mark-yanked') is pasted there, and the rest is typed. Then select
the Claude window."
  (let ((text (string-trim (buffer-string)))
        (target ok-claude-compose-target)
        (buffer (current-buffer)))
    (when (and send (not (buffer-live-p target)))
      (user-error "Its Claude Code buffer is gone"))
    (when (and send (not (string-empty-p text)))
      (with-current-buffer target
        ;; Claude Code marks pasted text as such for Claude, so only
        ;; paste what I pasted, and type what I wrote. Typing also
        ;; brings back images: Claude Code turns a typed [Image #N]
        ;; into its image, but not a pasted one.
        (pcase-dolist (`(,yanked . ,run) (ok-property-runs 'ok-yanked text))
          (if yanked
              (ghostel--paste-text run)
            (ghostel-send-string run)))
        ;; Typed text ending in @word or /command leaves Claude's
        ;; completion list open, and RET would pick from it. A space
        ;; closes it.
        (ghostel-send-string " "))
      ;; Give Claude a moment to take in the text before RET, as
      ;; `claude-code-ide-send-prompt' does.
      (run-at-time 0.1 nil
                   (lambda ()
                     (when (buffer-live-p target)
                       (with-current-buffer target
                         (ghostel-send-string "\r"))))))
    (ok-claude-compose-close buffer)
    (kill-buffer buffer)))

;;§ Quitting Emacs

;; When Emacs exits, ghostel kills Claude with SIGKILL, which gives it no
;; chance to clean up. Send SIGTERM first, which makes Claude quit as
;; usual.
;;
;; Check after upgrading: this uses ghostel's internal process property
;; `ghostel--native-pid'. Check that Claude processes started in Emacs
;; are gone after Emacs exits.

(defun ok-claude-quit-all-h ()
  "Send SIGTERM to every Claude Code in a terminal, and wait until they exit.
Wait at most 2 seconds. For `kill-emacs-hook'."
  (let ((processes (seq-keep (lambda (buffer)
                               (and (ok-claude-buffer-p buffer)
                                    (get-buffer-process buffer)))
                             (buffer-list))))
    (dolist (process processes)
      (when-let ((pid (process-get process 'ghostel--native-pid)))
        (signal-process pid 'SIGTERM)))
    (ok-wait-until (lambda () (not (seq-some #'process-live-p processes)))
                   2)))

;; Depth -50 runs this before ghostel's and claude-code-ide's own exit
;; cleanup, which kill the terminals.
(add-hook 'kill-emacs-hook #'ok-claude-quit-all-h -50)

;;; config/agent-shell.el -*- lexical-binding: t; -*-

;; agent-shell: AI agents in an ordinary Emacs buffer (no terminal), over
;; the Agent Client Protocol. Claude runs through claude-agent-acp, which
;; must be on PATH, and which uses Claude Code's login.

;; I write my CLAUDE.md files (instructions for Claude Code) in org syntax.
(add-to-list 'auto-mode-alist '("/CLAUDE\\.md\\'" . org-mode))

(after! agent-shell
  (setq agent-shell-preferred-agent-config 'claude-code
        ;; ESC interrupts without asking, as in Claude Code.
        agent-shell-confirm-interrupt nil
        ;; Show the whole conversation of a restored session, not just its
        ;; title.
        agent-shell-session-restore-verbosity 'full
        ;; What `agent-shell' puts in the prompt when started from
        ;; another buffer: the files marked in dired, or the selection.
        ;; Leave out the current line, which it would put there every
        ;; time.
        agent-shell-context-sources '(files region)
        ;; Run the Claude Code on PATH, which updates itself, and not the
        ;; one that comes with claude-agent-acp, which is only as new as
        ;; the adapter. Looked up when the agent starts; if there is
        ;; none, the adapter's own is used.
        agent-shell-anthropic-claude-environment
        (agent-shell-make-environment-variables
         "CLAUDE_CODE_EXECUTABLE" (lambda () (executable-find "claude")))))

;; The model option that follows Claude Code's default is named "Default
;; (recommended)", which is what the header and mode line show. Its
;; description is the model it currently is, such as "Opus 5.5", so show
;; that instead.
;;
;; Check after upgrading: this uses agent-shell's internal
;; `agent-shell--current-model-id' and `agent-shell--get-available-models',
;; and expects claude-agent-acp to call the option "default" and describe
;; it with the model's name. Check that the header names the model.
(defun ok-agent-shell-model-name-a (orig state)
  "Return the name of STATE's current model, naming the default model.
If the current model's ID is \"default\" and its description is not
empty, return the description followed by \" (default)\". Otherwise, return
what ORIG, `agent-shell-get-model-name', returns for STATE."
  (let* ((id (agent-shell--current-model-id state))
         (description
          (and (equal id "default")
               (map-elt (seq-find (lambda (model)
                                    (equal (map-elt model :model-id) id))
                                  (agent-shell--get-available-models state))
                        :description))))
    (if (and (stringp description) (not (string-empty-p description)))
        (concat description " (default)")
      (funcall orig state))))

(advice-add 'agent-shell-get-model-name :around #'ok-agent-shell-model-name-a)

(map! :after agent-shell
      :map agent-shell-mode-map
      ;; C-c C-c and S-RET send the prompt (C-c C-c in place of
      ;; interrupting the agent), and RET starts a new line, so that long
      ;; prompts are easy to write. ESC interrupts the agent (and rejects
      ;; the permissions it waits for), as in Claude Code. My escape key
      ;; (F13) still leaves insert state.
      "C-c C-c" #'agent-shell-submit
      :ni "S-<return>" #'agent-shell-submit
      :i "RET" #'newline
      :i [return] #'newline
      :ni [escape] #'agent-shell-interrupt)

(map! :after agent-shell
      :map agent-shell-mode-map
      :prefix "SPC"
      :n "d" #'agent-shell-help-menu)

;; Let C-i be my own binding (see `ok-move-TAB-to-tab' in config.el).
(after! agent-shell (ok-move-TAB-to-tab agent-shell-mode-map))

;; agent-shell's item commands insert the key that ran them, instead of
;; moving, when point is in the prompt being typed and the key is a
;; character, so that keys like n and p can still be typed there. In
;; normal state that is never wanted.
;;
;; Check after upgrading: they decide that with
;; `agent-shell--typing-at-prompt-p', which checks that
;; `last-command-event' is a character. Check that [ and ] in normal
;; state move point when it is in the prompt.
(defun ok-agent-shell-call-as-motion (command arg)
  "Calls COMMAND with ARG, with `last-command-event' bound to nil.
Returns what COMMAND returns."
  (let ((last-command-event nil))
    (funcall command arg)))

(defun ok-agent-shell-next-item (arg)
  "Run `agent-shell-next-item' with ARG, moving point even in the prompt."
  (interactive "P")
  (ok-agent-shell-call-as-motion #'agent-shell-next-item arg))

(defun ok-agent-shell-previous-item (arg)
  "Run `agent-shell-previous-item' with ARG, moving point even in the prompt."
  (interactive "P")
  (ok-agent-shell-call-as-motion #'agent-shell-previous-item arg))

;; In the transcript above the prompt, evil's insert commands would enter
;; insert state where text can't be typed, and the first key typed would
;; move point to the start of the prompt.
(defun ok-agent-shell-insert-in-input (command at-end)
  "Run COMMAND, an evil insert command, in the live prompt's input area.
If point is in that area, call COMMAND interactively. Otherwise, move
point to the end of the area if AT-END is non-nil, and to its start
otherwise, and enter insert state there."
  ;; Check after upgrading: this uses agent-shell's internal
  ;; `agent-shell--point-in-live-input-p', and expects the input area to
  ;; run from the end of the prompt in `comint-last-prompt' to the end of
  ;; the buffer. Check that a and l above the prompt still move to the
  ;; end and start of the input.
  (if (agent-shell--point-in-live-input-p)
      (call-interactively command)
    (goto-char (if (or at-end (not comint-last-prompt))
                   (point-max)
                 (cdr comint-last-prompt)))
    (evil-insert-state)))

(defun ok-agent-shell-append ()
  "Run `evil-append', or enter insert state at the end of the input.
See `ok-agent-shell-insert-in-input'."
  (interactive)
  (ok-agent-shell-insert-in-input #'evil-append t))

(defun ok-agent-shell-append-line ()
  "Run `evil-append-line', or enter insert state at the end of the input.
See `ok-agent-shell-insert-in-input'."
  (interactive)
  (ok-agent-shell-insert-in-input #'evil-append-line t))

(defun ok-agent-shell-insert ()
  "Run `evil-insert', or enter insert state at the start of the input.
See `ok-agent-shell-insert-in-input'."
  (interactive)
  (ok-agent-shell-insert-in-input #'evil-insert nil))

(defun ok-agent-shell-insert-line ()
  "Run `evil-insert-line', or enter insert state at the start of the input.
See `ok-agent-shell-insert-in-input'."
  (interactive)
  (ok-agent-shell-insert-in-input #'evil-insert-line nil))

;; The transcript above the prompt is read-only, so evil's paste commands
;; fail there. Paste into the prompt instead, and stay in the transcript,
;; so that more can be copied from it.
(defun ok-agent-shell-paste-in-input (command at-end)
  "Run COMMAND, an evil paste command, or paste into the input.
If point is in the input area of the live prompt, call COMMAND
interactively. Otherwise, insert the text of evil's current register
(the one given with \" or else the unnamed one), without text
properties, at the end of the input area if AT-END is non-nil, and at
its start otherwise, and leave point where it is.

Linewise text (yanked as whole lines) loses its final newline and goes
on lines of its own: at the end, after a newline, unless the input is
empty or ends with one; at the start, before a newline, unless the
input is empty."
  ;; Check after upgrading: see `ok-agent-shell-insert-in-input'. This
  ;; also recognizes linewise text by evil's `evil-yank-line-handler' in
  ;; its `yank-handler' property, as evil's paste commands do. Check
  ;; that p above the prompt puts lines yanked with yy on lines of their
  ;; own.
  (if (agent-shell--point-in-live-input-p)
      (call-interactively command)
    (let* ((text (or (evil-get-register (or evil-this-register ?\") t)
                     (user-error "Nothing to paste")))
           (linewise (eq (car-safe (get-text-property 0 'yank-handler text))
                         #'evil-yank-line-handler))
           (body (substring-no-properties
                  (if linewise (string-remove-suffix "\n" text) text)))
           (start (if comint-last-prompt
                      (marker-position (cdr comint-last-prompt))
                    (point-max)))
           (empty (= start (point-max))))
      (save-excursion
        (goto-char (if at-end (point-max) start))
        (insert (cond ((or (not linewise) empty) body)
                      ((not at-end) (concat body "\n"))
                      ((eq (char-before) ?\n) body)
                      (t (concat "\n" body)))))
      (setq evil-this-register nil)
      (message "Pasted at the %s of the prompt" (if at-end "end" "start")))))

(defun ok-agent-shell-paste-after ()
  "Run `evil-paste-after', or paste at the end of the input.
See `ok-agent-shell-paste-in-input'."
  (interactive)
  (ok-agent-shell-paste-in-input #'evil-paste-after t))

(defun ok-agent-shell-paste-before ()
  "Run `evil-paste-before', or paste at the start of the input.
See `ok-agent-shell-paste-in-input'."
  (interactive)
  (ok-agent-shell-paste-in-input #'evil-paste-before nil))

;; Normal state keys for moving around the transcript. They are bound from
;; this hook, which runs after evil-collection binds its own keys in
;; agent-shell, since some of them are the same keys.
;;
;; - ( and ) jump to the previous and next prompt.
;; - [ and ] jump to the previous and next item: prompts, tool calls,
;;   code blocks, links etc.
;; - C-n and C-i replace the prompt being typed with the previous and
;;   next one in the prompt history.
;; - When point is above the prompt being typed, a and A enter insert
;;   state at the end of the prompt, and l and L at its start. p and P
;;   paste at its end and start, without moving point.
;; - The tab key expands or collapses the tool call (or other foldable
;;   item) at point, and S-tab expands or collapses all of them.
;;
;; evil-collection also makes some normal state keys answer the agent's
;; latest permission request, while there is one. Two of them are my
;; left (n, for reject) and visual state (v, for showing the diff). Let
;; them do what they do elsewhere; ESC rejects.
(defun ok-agent-shell-evil-keys-h (mode _keymaps)
  "Set my normal state keys in agent-shell, when MODE is agent-shell."
  (when (eq mode 'agent-shell)
    (map! :map agent-shell-mode-map
          :n "(" #'comint-previous-prompt
          :n ")" #'comint-next-prompt
          :n "[" #'ok-agent-shell-previous-item
          :n "]" #'ok-agent-shell-next-item
          :n "a" #'ok-agent-shell-append
          :n "A" #'ok-agent-shell-append-line
          :n "l" #'ok-agent-shell-insert
          :n "L" #'ok-agent-shell-insert-line
          :n "p" #'ok-agent-shell-paste-after
          :n "P" #'ok-agent-shell-paste-before
          :n "C-n" #'comint-previous-input
          :n "C-i" #'comint-next-input
          :n "<tab>" #'agent-shell-ui-toggle-fragment
          :n "<backtab>" #'agent-shell-ui-toggle-all-fragments
          :n "n" nil
          :n "v" nil)))

(add-hook 'evil-collection-setup-hook #'ok-agent-shell-evil-keys-h)

(defun ok-agent-shell-buffer-p (buffer)
  "Return non-nil if BUFFER is in `agent-shell-mode' or a mode derived from it."
  (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                           'agent-shell-mode))

(defun ok-agent-window-p (window)
  "Return non-nil if `ok-agent-shell-buffer-p' does for WINDOW's buffer."
  (ok-agent-shell-buffer-p (window-buffer window)))

(defun ok-select-agent-window (arg)
  "Select a window that shows an agent shell, or show one.
Without ARG, take the first window for which `ok-agent-window-p'
returns non-nil, among the windows of the visible frames, in
`next-window' order starting after the selected window (so that with
several, it cycles through them).

- If that window is not the selected one, select it.
- If it is the selected one (it is the only such window), quit it with
  `quit-restore-window', which shows the buffer it showed before the
  agent (or deletes it, if it was made for the agent).
- If there is no such window, show the current project's agent shell
  or, if it has none, the most recently used one, with
  `agent-shell-display-action'.
- If there are no agent shells, run `agent-shell'.

When the first two cases select an agent shell and the current buffer
is not one, insert the context that `agent-shell' would insert (see
`agent-shell-context-sources', such as the active region) into that
shell's prompt.

With ARG, run `agent-shell' with ARG."
  (interactive "P")
  (require 'agent-shell)
  (let* ((window (seq-find #'ok-agent-window-p
                           (window-list-1 (next-window nil nil 'visible)
                                          nil
                                          'visible)))
         (buffer (or (seq-first (agent-shell-project-buffers))
                     (seq-first (agent-shell-buffers))))
         (target (if window (window-buffer window) buffer))
         ;; Read before leaving the current buffer, whose region it is.
         ;;
         ;; Check after upgrading: this uses agent-shell's internal
         ;; `agent-shell--context'. Check that this command, with lines
         ;; selected in a file, puts them in the shell's prompt.
         (context (and target
                       (not arg)
                       (not (ok-agent-shell-buffer-p (current-buffer)))
                       (agent-shell--context :shell-buffer target))))
    (cond
     (arg
      (agent-shell arg))
     ((eq window (selected-window))
      (quit-restore-window window 'bury))
     (window
      (unless (eq (window-frame window) (selected-frame))
        (select-frame-set-input-focus (window-frame window)))
      (select-window window))
     (buffer
      (select-window (display-buffer buffer agent-shell-display-action)))
     (t
      (agent-shell)))
    (when context
      (agent-shell-insert :text context :shell-buffer target))))

;; Its macro, below, has no autoload.
(require 'transient)

;; Commands that work in any buffer. In the shell itself,
;; `agent-shell-help-menu' has the commands for its session.
(transient-define-prefix ok-agent-shell-menu ()
  "Show a menu of agent-shell commands."
  [["Shells"
    ("s" "Show or start the project's shell" agent-shell)
    ("n" "New shell (or resume a session)" agent-shell-new-shell)
    ("b" "Switch to a shell" agent-shell-switch-buffer)
    ("w" "Toggle the shell's window" agent-shell-toggle)]
   ["Send to the shell"
    ("i" "Region, or error at point" agent-shell-send-dwim)
    ("f" "This file" agent-shell-send-current-file)
    ("F" "Another file" agent-shell-send-other-file)
    ("c" "Clipboard image" agent-shell-send-clipboard-image)
    ("p" "Prompt, from a new buffer" agent-shell-prompt-compose)]]
  (interactive)
  ;; Most of the commands above have no autoloads.
  (require 'agent-shell)
  (transient-setup 'ok-agent-shell-menu))

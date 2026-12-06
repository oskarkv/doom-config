;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; General settings and global keybindings. Language- and tool-specific
;; setup lives in `config/`, loaded at the end of this file.
;;
;; Keyboard layout note: I use Colemak, and move with n/e/u/i instead of
;; h/j/k/l:
;;
;; - `n` left, `e` down, `u` up, `i` right
;; - `l` insert (instead of `i`), and `l` for inner text objects
;; - `k` undo, `h`/`H` next/previous search match, `j` end of word
;;
;; `,` is Doom's leader and `, m` its localleader. `SPC` is my own prefix
;; for mode-specific commands (bound with `:prefix "SPC"`).

;;§ Libraries

;; My own libraries live in `lisp/`.
(add-load-path! "lisp")

;; Small helpers shared by my config and libraries (comment blocks etc.).
(require 'utils)
;; Structural editing of s-expressions with evil (bound in prog-mode).
(require 'esexp)
;; Fill comments and docstrings as markdown.
(require 'fill-as-markdown)

;;§ Personal info

(setq user-full-name "Oskar Kvist"
      user-mail-address "oskar.kvist@gmail.com")

;;§ Leader keys

;; `,` for Doom's commands; SPC is free for my own.
(setq doom-leader-key ","
      doom-localleader-key ", m")

;;§ UI

(setq mouse-wheel-scroll-amount '(15 ((shift) . hscroll)))
;; Move the screen faster when scrolling the wheel faster.
(setq mouse-wheel-progressive-speed nil)

(setq doom-font (font-spec :family "monospace" :size 14)
      doom-theme 'doom-molokai)

(defvar ok-char-families
  (list
   ;; Claude Code shows ⧉ in its prompt. My font lacks it, and the math
   ;; font Emacs falls back to makes the line half again as tall.
   (cons "⧉" "FreeMono"))
  "Maps strings of characters to the font family to show them in.
See `ok-set-char-families-h'.")

(defun ok-set-char-families-h ()
  "Set fonts by character from `ok-char-families'.
For every pair (CHARS . FAMILY) in it, set the font of every character
in the string CHARS to FAMILY, in the default fontset."
  (pcase-dolist (`(,chars . ,family) ok-char-families)
    (seq-doseq (char chars)
      (set-fontset-font t char (font-spec :family family)))))

;; Doom resets the fontsets when it sets the fonts, so set these after.
(add-hook 'after-setting-font-hook #'ok-set-char-families-h)

;; Start frames 101 columns wide.
(add-to-list 'default-frame-alist '(width . 101))

;; Wrap long lines instead of letting them go off screen.
(global-visual-line-mode)

;; Show the column number in the modeline.
(column-number-mode +1)

;; Don't ask before quitting.
(setq confirm-kill-emacs nil)

;;§§ Faces

;; rainbow-delimiters only defines 9 depth faces; add two more.
(defface rainbow-delimiters-depth-10-face '((t (:foreground "#CC00EE"))) "")
(defface rainbow-delimiters-depth-11-face '((t (:foreground "#9933FF"))) "")
(setq rainbow-delimiters-max-face-count 11)

;; :inherit default means the face inherits from the default face, and not some
;; other face. But that does not necessarily mean that it starts fresh, because
;; attributes may be defined for the same face in multiplace places, and they
;; stack.
(custom-set-faces!
  '(clojure-keyword-face :foreground "#89f")
  '(font-lock-function-name-face :foreground "#b6ef3e")
  '(show-paren-match :background "#333355" :foreground unspecified)
  '(font-lock-comment-face :foreground "#777777")
  '(font-lock-doc-face :foreground "#8888aa")
  '(fill-column-indicator :foreground "#602020" :background unspecified)
  '(outline-1 :foreground "#33dd33" :weight bold)
  '(outline-2 :foreground "#00FFFF" :weight bold)
  '(org-level-1 :inherit default :foreground "#33dd33")
  '(org-level-2 :inherit default :foreground "#FFb030")
  '(org-level-3 :inherit default :foreground "#FF44FF")
  '(org-level-4 :inherit default :foreground "#00FFFF")
  '(org-level-5 :inherit default :foreground "#FFFF55")
  '(org-level-6 :inherit default :foreground "#FF9966")
  '(org-level-7 :inherit default :foreground "#FFaaBB")
  '(org-level-8 :inherit default :foreground "#ff3333")
  '(rainbow-delimiters-depth-1-face :foreground "#CCCCCC")
  '(rainbow-delimiters-depth-2-face :foreground "#33FF33")
  '(rainbow-delimiters-depth-3-face :foreground "#008800")
  '(rainbow-delimiters-depth-4-face :foreground "#00FFFF")
  '(rainbow-delimiters-depth-5-face :foreground "#0066CC")
  '(rainbow-delimiters-depth-6-face :foreground "#DDFF11")
  '(rainbow-delimiters-depth-7-face :foreground "#FF6000")
  '(rainbow-delimiters-depth-8-face :foreground "#EE0000")
  '(rainbow-delimiters-depth-9-face :foreground "#FF88BB"))

(add-hook 'prog-mode-hook #'rainbow-delimiters-mode)

;;§ Editing

(setq-default scroll-margin 5
              abbrev-mode t
              evil-cross-lines t
              evil-ex-substitute-global t
              ;; Not needed when filling Clojure comments as markdown.
              markdown-enable-math nil)

;; Don't automatically insert closing parens, quotes, etc.
(remove-hook 'doom-first-buffer-hook #'smartparens-global-mode)

;; Don't continue comments when opening a new line with o/O.
(setq +evil-want-o/O-to-continue-comments nil)

;; I don't like format-on-save; just remove trailing whitespace.
(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; Avoid double backslashes in `re-builder`.
(setq reb-re-syntax 'string)

;; Keep undo-tree history files in one place.
(setq undo-tree-history-directory-alist '(("." . "~/.undo-tree/")))

;; Doom turns backups off. Turn them on; Doom already sets sensible
;; defaults (numbered, kept in `~/.config/emacs/.local/cache/backup/`).
(setq make-backup-files t)

;;§§ Fill column indicator

;; A thick bar at `fill-column`. The character is a 5/8 block, which is
;; about 5 pixels wide at this font size.
(setq-default display-fill-column-indicator-character ?▋)
(add-hook! '(text-mode-hook prog-mode-hook conf-mode-hook)
           #'display-fill-column-indicator-mode)

;;§§ Prose

;; Text buffers: hard-wrap at 64 columns, centred in the window with
;; olivetti.
(defun ok-text-mode-setup-h ()
  "Set up a text buffer for writing prose."
  (setq fill-column 64)
  (setq-local olivetti-body-width 92)
  (auto-fill-mode +1)
  (olivetti-mode +1))

(add-hook 'text-mode-hook #'ok-text-mode-setup-h)

;; html-mode derives from text-mode, but I want normal line lengths there.
(add-hook! 'html-mode-hook (setq fill-column 80))

;;§§ Abbrevs

;; Swedish abbreviations.
(define-abbrev-table 'global-abbrev-table
  '(("dvs" "d.v.s.")
    ("osv" "o.s.v.")
    ("pga" "p.g.a.")
    ;; Disabled because it fires when writing about TeX:
    ;; ("tex" "t.ex.")
    ))

(add-hook! 'minibuffer-setup-hook (abbrev-mode -1))

;;§§ Snippets

(after! yasnippet
  (map! :map yas-minor-mode-map
        :i "s-<tab>" yas-maybe-expand))

;; yasnippet would otherwise steal TAB in terminals.
(add-hook! 'term-mode-hook (yas-minor-mode -1) (setq yas-dont-activate t))

;;§§ File types

(add-to-list 'auto-mode-alist '("\\.wgsl\\'" . wgsl-ts-mode))

;; I write my CLAUDE.md files (instructions for Claude Code) in org syntax.
(add-to-list 'auto-mode-alist '("/CLAUDE\\.md\\'" . org-mode))
;; And my Claude Code prompts, when I edit them in Emacs (C-g in Claude
;; Code). Claude Code writes them to files named like this:
;; /tmp/claude-host-1000/claude-prompt-UUID.md
(add-to-list 'auto-mode-alist '("/claude-prompt-[^/]*\\.md\\'" . org-mode))

(after! treesit
  (add-to-list 'treesit-language-source-alist
               '(wgsl "https://github.com/szebniok/tree-sitter-wgsl")))

;; My indentation rules for WGSL, replacing wgsl-ts-mode's. The changes:
;; - closing braces of structs and blocks line up with the line that
;;   opened them, and block bodies are indented from that line;
;; - added rules for parameter lists, return types and struct fields.
;;
;; Check after upgrading: the rules use the grammar's node names.
(after! wgsl-ts-mode
  (setq wgsl-ts-mode--indent-rules
        `((wgsl
           ((parent-is "source_file") column-0 0)
           ((node-is ")") parent-bol 0)
           ((node-is "]") parent-bol 0)
           ((and (node-is "}") (parent-is "struct_declaration"))
            grand-parent 0)
           ((and (node-is "}") (parent-is "compound_statement"))
            grand-parent 0)
           ((and (parent-is "comment") c-ts-common-looking-at-star)
            c-ts-common-comment-start-after-first-star -1)
           ((parent-is "comment") prev-adaptive-prefix 0)
           ((parent-is "arguments") parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "assignment_statement")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "array_expression")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "binary_expression")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "compound_statement")
            grand-parent wgsl-ts-mode-indent-offset)
           ((parent-is "declaration_list")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "enum_variant_list")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "field_declaration_list")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "field_expression")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "field_initializer_list")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "let_declaration")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "var_declaration")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "parameters") parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "parameter_list") parent 0)
           ((node-is "function_return_type_declaration") parent-bol 2)
           ((parent-is "struct_pattern")
            parent-bol wgsl-ts-mode-indent-offset)
           ((parent-is "struct_declaration")
            parent-bol wgsl-ts-mode-indent-offset)))))

;;§§ Comment headings

;; Headings in code are comments with a marker right after the comment
;; characters: `;;§ Heading`, `;;§§ Subheading` and so on. They fold with
;; outline-minor-mode (TAB in normal state) and are coloured like org
;; headings. Comments starting with `;;;` or `;;;;` are just comments.

(defvar ok-heading-marker "§"
  "The character that turns a comment into a heading.
Repeat it for deeper levels. Must be a single character.")

(defun ok-heading-level ()
  "Return the level of the comment heading on the current line."
  (save-excursion
    (forward-line 0)
    (if (looking-at outline-regexp)
        (- (match-end 1) (match-beginning 1))
      1000)))

(defun ok-comment-headings-h ()
  "Use comment headings with outline-minor-mode in programming modes."
  (when (and (derived-mode-p 'prog-mode) comment-start)
    ;; Turn it off first, so its highlighting is set up again with the new
    ;; regexp.
    (outline-minor-mode -1)
    (setq-local outline-regexp
                (concat "\\(?:" (regexp-quote (string-trim comment-start))
                        "\\)+\\(" (regexp-quote ok-heading-marker) "+\\) ")
                outline-level #'ok-heading-level
                ;; Comment headings override their comment look, use outline-N
                ;; instead.
                outline-minor-mode-highlight 'override)
    (outline-minor-mode +1)))

;; Run after the mode hooks, since some of them (e.g. Doom's for Elisp)
;; set their own `outline-regexp'.
(add-hook 'after-change-major-mode-hook #'ok-comment-headings-h)

;;§ Buffers and windows

;; Let `next-buffer`/`previous-buffer` (M-f/M-p) also visit REPL buffers,
;; which Doom otherwise considers "unreal" and skips.
(defun ok-repl-buffer-p (buf)
  "Return non-nil if BUF is a Python or CIDER REPL buffer."
  (string-match-p (rx bos "*" (or "Python" "cider-repl")) (buffer-name buf)))

(add-hook 'doom-real-buffer-functions #'ok-repl-buffer-p)

(after! ace-window
  ;; Colemak home row.
  (setq aw-keys '(?a ?r ?s ?t ?n ?e ?i ?o ?d ?h)
        ;; Jump to windows in all frames.
        aw-scope 'global))

;; Check after upgrading: this reads claude-code-ide's internal
;; `claude-code-ide--session'. If it stops working, å and ä go to the
;; Claude window again, and C-z there stops opening the prompt buffer.
(defun ok-claude-buffer-p (buffer)
  "Return non-nil if BUFFER is the terminal of a Claude Code session."
  (and (boundp 'claude-code-ide--session)
       (buffer-local-value 'claude-code-ide--session buffer)))

(defun ok-claude-window-p (window)
  "Return non-nil if WINDOW shows the terminal of a Claude Code session."
  (ok-claude-buffer-p (window-buffer window)))

(defun ok-nth-next-window (n skip-p)
  "Return the window N steps after the selected window.
The steps go through the windows of the selected frame in the cyclic
order of `window-list', and only count windows for which SKIP-P returns
nil. The selected window is always counted, so if K windows are
counted, N = 0 or any multiple of K gives the selected window, and a
negative N counts backwards."
  (let* ((windows (window-list nil nil (selected-window)))
         (counted (cons (car windows)
                        (seq-remove skip-p (cdr windows)))))
    (nth (mod n (length counted)) counted)))

;; Doom's window-select module remaps `other-window' to `ace-window'. Bind
;; this to get plain `other-window'.
(defun ok-other-window (count)
  "Select the COUNTth next window, like plain `other-window'.
Skip windows that show Claude Code; `ok-select-claude-window' goes
there."
  (interactive "p")
  (select-window (ok-nth-next-window count #'ok-claude-window-p)))

(defun ok-ace-window (arg)
  "Run `ace-window' with ARG, but leave out windows that show Claude Code.
`ok-select-claude-window' goes there."
  (interactive "p")
  ;; Load it first, so that `let' binds the variable dynamically.
  (require 'ace-window)
  (let ((aw-ignored-buffers
         (append (mapcar #'buffer-name
                         (seq-filter #'ok-claude-buffer-p (buffer-list)))
                 aw-ignored-buffers)))
    (ace-window arg)))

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

(defun ok-kill-current-buffer ()
  "Kill the current buffer, but keep the window.
For a buffer opened with emacsclient, finish editing it instead (like
C-x #), so that emacsclient returns."
  (interactive)
  (if (bound-and-true-p server-buffer-clients)
      (server-edit)
    (kill-current-buffer)))

;; Check after upgrading: this replaces `evil-delete-buffer' (:bd, :bw),
;; which closes the windows that showed the buffer. Check that this still
;; does everything else that evil's version does.
(evil-define-command ok-evil-delete-buffer-a (buffer &optional bang)
  "Kill BUFFER, or the current buffer if BUFFER is nil, but keep windows.
Windows that showed it switch to other buffers, as with
`doom-kill-buffer-fixup-windows'. For a buffer opened with emacsclient,
finish editing it instead (like C-x #), so that emacsclient returns.
With BANG, kill it without asking to save it or to kill its processes."
  (interactive "<b><!>")
  (with-current-buffer (or buffer (current-buffer))
    (when bang
      (set-buffer-modified-p nil)
      (dolist (process (process-list))
        (when (eq (process-buffer process) (current-buffer))
          (set-process-query-on-exit-flag process nil))))
    (if (bound-and-true-p server-buffer-clients)
        (server-edit)
      (doom-kill-buffer-fixup-windows (current-buffer)))))

(advice-add 'evil-delete-buffer :override #'ok-evil-delete-buffer-a)

(defun ok-list-buffers ()
  "Show the buffer list in another window and select it."
  (interactive)
  (list-buffers)
  (select-window (get-buffer-window "*Buffer List*")))

;; These have to be bound after evil-collection has set up its own
;; bindings for `Buffer-menu-mode-map`.
(map! :after evil-collection-buff-menu
      :map Buffer-menu-mode-map
      :n "u" 'evil-previous-visual-line
      :n "n" 'evil-backward-char
      :n "i" 'evil-forward-char
      :n "e" 'evil-next-visual-line
      :n "C-u" 'ok-move-up-5-lines
      :n "C-e" 'ok-move-down-5-lines
      :n "a" 'Buffer-menu-save
      :n "k" 'Buffer-menu-unmark
      :n "K" 'Buffer-menu-unmark-all
      :n "gg" 'evil-goto-first-line
      :n "r" 'Buffer-menu-toggle-read-only
      :n "%" 'Buffer-menu-toggle-read-only
      :n "o" 'Buffer-menu-other-window
      :n "f" 'Buffer-menu-switch-other-window)

;;§§ C-c C-c and C-c C-k to finish a buffer

;; In buffers I write something in and then hand over, C-c C-c finishes
;; and keeps the text, and C-c C-k finishes and throws it away, as in
;; magit's commit message buffers. Such buffers are the ones opened with
;; emacsclient (like Claude Code's C-g, or any program that runs
;; $EDITOR), and my Claude prompt buffers (see Claude Code). Magit's have
;; the same keys from with-editor, so these commands hand over to it
;; there.

(defvar-local ok-finish-function nil
  "Function that finishes the current buffer, for `ok-finish-mode'.
It is called with one argument: non-nil to keep the text, nil to throw
it away.")

(defun ok-finish-done ()
  "Finish the current buffer and keep its text.
Call `ok-finish-function' with t. In org-mode, run org's C-c C-c
instead, which does this through `ok-org-finish-h' when it has nothing
else to do. Under with-editor (magit), run `with-editor-finish'."
  (interactive)
  (cond ((bound-and-true-p with-editor-mode)
         (call-interactively #'with-editor-finish))
        ((derived-mode-p 'org-mode)
         (call-interactively #'org-ctrl-c-ctrl-c))
        (t (funcall ok-finish-function t))))

(defun ok-finish-abort ()
  "Finish the current buffer and throw its text away.
Call `ok-finish-function' with nil. Under with-editor (magit), run
`with-editor-cancel'."
  (interactive)
  (if (bound-and-true-p with-editor-mode)
      (call-interactively #'with-editor-cancel)
    (funcall ok-finish-function nil)))

(defun ok-org-finish-h ()
  "Finish the current buffer and keep its text, if it has a finisher.
Call `ok-finish-function' with t, and return non-nil, if
`ok-finish-mode' is on. For `org-ctrl-c-ctrl-c-final-hook', which org
runs when C-c C-c has nothing else to do."
  (when (bound-and-true-p ok-finish-mode)
    (funcall ok-finish-function t)
    t))

(add-hook 'org-ctrl-c-ctrl-c-final-hook #'ok-org-finish-h)

(define-minor-mode ok-finish-mode
  "Finish the buffer with C-c C-c (keep the text) or C-c C-k (don't).
Both call `ok-finish-function', which must be set."
  :keymap (define-keymap
            "C-c C-c" #'ok-finish-done
            "C-c C-k" #'ok-finish-abort))

(defun ok-server-finish (save)
  "Finish editing the current emacsclient buffer, so emacsclient returns.
If SAVE is non-nil, save the buffer first. Otherwise revert it, so the
file keeps its last saved contents."
  (if save
      (save-buffer)
    (when (buffer-modified-p)
      (revert-buffer :ignore-auto :noconfirm)))
  (server-edit))

(defun ok-server-finish-mode-h ()
  "Turn on `ok-finish-mode', finishing with `ok-server-finish'."
  (setq-local ok-finish-function #'ok-server-finish)
  (ok-finish-mode))

(add-hook 'server-visit-hook #'ok-server-finish-mode-h)

;;§ Projects

;; A project can list extra files for projectile to find (e.g. files that
;; git ignores) in `.find-files`, one path per line, relative to the
;; project root.
;;
;; Check after upgrading: this advises `projectile-dir-files-alien'.
(defun ok-projectile-add-find-files-a (fn directory)
  "Call FN with DIRECTORY, and add the files in DIRECTORY/.find-files."
  (let ((files (funcall fn directory))
        (list-file (expand-file-name ".find-files" directory)))
    (if (file-readable-p list-file)
        (delete-dups (nconc files (file-to-lines list-file)))
      files)))

(after! projectile
  ;; Use the file list from git (or other tools) as is. Doom's default,
  ;; `hybrid', also applies projectile's own ignore settings, which is
  ;; slower.
  (setq projectile-indexing-method 'alien)
  (advice-add 'projectile-dir-files-alien :around
              #'ok-projectile-add-find-files-a))

;;§ Evil

;;§§ States

(add-to-list 'evil-emacs-state-modes 'term-mode)
(delete 'term-mode evil-insert-state-modes)

;; Search the whole buffer with t/f/s, not just the current line.
(setq evil-snipe-scope 'buffer
      evil-snipe-repeat-scope 'buffer)

(after! evil
  ;; Don't convert tabs to spaces when indenting with =.
  (setq evil-indent-convert-tabs nil)
  ;; Put the visual selection in the X primary selection (pasted with
  ;; middle-click), like any X program. Doom turns this off, because it
  ;; can be slow outside X and fill clipboard managers; neither applies
  ;; here (CopyQ ignores the primary selection).
  (setq evil-visual-update-x-selection-p t))

;;§§ Motions

(defmacro ok-define-line-motion (name lines)
  "Define an evil motion NAME that moves LINES visual lines.
Negative LINES moves up."
  `(evil-define-motion ,name ()
     :type line
     ,(if (< lines 0)
          `(evil-previous-visual-line ,(- lines))
        `(evil-next-visual-line ,lines))))

(ok-define-line-motion ok-move-down-15-lines 15)
(ok-define-line-motion ok-move-up-15-lines -15)
(ok-define-line-motion ok-move-down-5-lines 5)
(ok-define-line-motion ok-move-up-5-lines -5)

;;§§ Operators

(evil-define-operator ok-evil-reddit-yank
  (beg end type register yank-handler)
  "Yank text and indent every line with 4 spaces (Reddit code format)."
  (evil-yank beg end type register yank-handler)
  (kill-new (replace-regexp-in-string "^" "    " (car kill-ring)) t))

(evil-define-operator ok-evil-three-backticks-yank
  (beg end type register yank-handler)
  "Yank text and surround it with ``` lines (markdown code block).
No language is added after the first backticks, since some places I
paste into can't handle it."
  :move-point nil
  :repeat nil
  (evil-yank beg end type register yank-handler)
  (kill-new (concat "```\n" (car kill-ring) "```") t))

(evil-define-operator ok-yank-without-filling
  (beg end type register yank-handler)
  "Yank text with hard line breaks removed (paragraphs are kept).
Useful when pasting into web forms."
  :type line
  :repeat nil
  :move-point nil
  (evil-yank beg end type register yank-handler)
  (kill-new (->> (car kill-ring)
                 (replace-regexp-in-string "\n\n" "#@#@#@")
                 (replace-regexp-in-string "\n" " ")
                 (replace-regexp-in-string "#@#@#@" "\n\n")
                 s-trim)
            t))

;; Doom advises `evil-join` to remove comment characters when joining
;; lines (`+evil-join-a`), which used to be buggy. To try it again,
;; bind E to `evil-join` instead.
(evil-define-operator ok-evil-join (beg end)
  "Join the selected lines."
  :motion evil-line
  (let ((count (count-lines beg end)))
    (when (> count 1)
      (setq count (1- count)))
    (goto-char beg)
    (dotimes (_ count)
      (join-line 1))))

(defun ok-wrap-word-in-backticks ()
  "Surround the word at point with backticks."
  (interactive)
  (save-excursion
    (let ((sep "[][(){}[:space:]\n\r,\"]"))
      (re-search-backward sep)
      (forward-char)
      (insert "`")
      (re-search-forward sep)
      (backward-char)
      (insert "`"))))

;;§§ Macros

(evil-define-command ok-run-q-macro (count)
  "Run the macro in register q."
  :repeat nil
  (interactive "<c>")
  (evil-execute-macro count (evil-get-register ?q)))

(evil-define-command ok-run-w-macro (count)
  "Run the macro in register w."
  :repeat nil
  (interactive "<c>")
  (evil-execute-macro count (evil-get-register ?w)))

;;§ Global keybindings

(defvar ok-escape-key "<f13>"
  "My escape key: the key left of 1, which sends F13 in my layouts.
It's not a character, so it never inserts anything, and § is typed with
Caps+q (level 3) instead.")

;; In a terminal, F13 arrives as the code gnome-terminal sends for it,
;; `\e[25~`. Emacs's xterm support doesn't know that code, so without
;; this, Emacs reads ESC [ 2 5 ~, and in normal state ~ toggles case.
(defun ok-decode-f13-h ()
  "Read the terminal code `\\e[25~' as <f13> in this terminal."
  (define-key input-decode-map "\e[25~" [f13]))

(add-hook 'tty-setup-hook #'ok-decode-f13-h)

;;§§ TAB vs C-i

;; In GUI Emacs the tab key sends <tab>, which falls back to TAB (= C-i)
;; when <tab> is unbound. I bind C-i to my own things, so in maps where
;; TAB is bound, move that binding to <tab> and unbind TAB. Then the tab
;; key still does what the mode wants, and C-i does what I want.
(defun ok-move-TAB-to-tab (keymap)
  "Bind <tab> to TAB's binding in KEYMAP (unless already bound).
Then unbind TAB in KEYMAP."
  (unless (lookup-key keymap (kbd "<tab>"))
    (define-key keymap (kbd "<tab>") (lookup-key keymap (kbd "TAB"))))
  (define-key keymap (kbd "TAB") nil))

;;§§ Without state

(map! "C-i" 'end-of-line
      "C-n" 'beginning-of-line
      "C-s" 'save-buffer
      "M-c" 'evil-snipe-repeat-reverse
      "M-v" 'evil-snipe-repeat
      "M-w" 'er/expand-region
      :nmvi "TAB" nil)

;; Bindings that should win over every mode's own bindings. (Many modes
;; bind C-x as a prefix, and M-f/M-p for their own things.)
(map! :map general-override-mode-map
      :n "C-x" 'evil-numbers/inc-at-pt
      :nmvie "M-f" 'switch-to-prev-buffer
      :nmvie "M-p" 'switch-to-next-buffer)

;; Make ESC quit everything, like C-g.
(map! :map key-translation-map
      "ESC" (kbd "C-g"))

;;§§ Insert, replace and emacs state

(map! :i ok-escape-key 'evil-normal-state
      :i [escape] 'evil-normal-state
      :i [tab] 'complete-symbol
      :i "C-<tab>" (cmd! (insert "\t"))
      :i "C-e" 'doom/delete-backward-word
      :r ok-escape-key 'evil-normal-state
      :r [escape] 'evil-normal-state
      :ir "ESC" 'doom/escape
      :e "C-," 'evil-exit-emacs-state)

;;§§ Operator state

(map! :o "l" evil-inner-text-objects-map
      :o "i" nil
      :o "o" (cmd! (forward-evil-symbol))
      :o "e" 'evil-next-line
      :o "u" 'evil-previous-line)

;;§§ Motion state

(map! :m "SPC" nil
      :m "k" nil
      :m "E" nil
      :m "l" nil
      :m "L" nil
      :m "<C-i>" nil
      :m "u" 'evil-previous-visual-line
      :m "e" 'evil-next-visual-line
      :m "n" 'evil-backward-char
      :m "i" 'evil-forward-char
      :m "C-u" 'ok-move-up-15-lines
      :m "C-e" 'ok-move-down-15-lines
      :m "j" 'evil-forward-word-end
      :m "J" 'evil-forward-WORD-end
      :m "h" 'evil-ex-search-next
      :m "H" 'evil-ex-search-previous
      :m "å" 'ok-ace-window
      :m "ä" 'ok-other-window
      :m "ö" 'ok-select-claude-window
      :m "Ä" 'evil-window-prev
      ;; The same keys in my Spanish layout, where the keys of å, ä and ö
      ;; type ñ, ´ (a dead key) and ¿, and Shift+ä types Ü.
      :m "ñ" 'ok-ace-window
      :m [dead-acute] 'ok-other-window
      :m "¿" 'ok-select-claude-window
      :m "Ü" 'evil-window-prev
      :m "C-q" 'evil-visual-block
      :m "C-y" 'better-jumper-jump-backward
      :m "C-o" 'better-jumper-jump-forward
      :m "C-," 'evil-emacs-state)

;;§§ Normal state

;; Normal state looks up keys in the motion state map too, after its own
;; map. So binding a key to nil here removes evil's normal state binding,
;; and the key's motion state binding (above) works in normal state too.
(map! :n "C-n" nil
      :n "u" nil
      :n "e" nil
      :n "j" nil
      :n "J" nil
      :n "M" nil
      :n "n" nil
      :n "N" nil
      :n "h" nil
      :n "H" nil
      :n "i" nil
      :n "I" nil
      :n "SPC" nil
      :n "l" 'evil-insert
      :n "L" 'evil-insert-line
      :n "k" 'evil-undo
      :n "E" 'ok-evil-join
      :n "Å" 'newline-and-indent
      :n "Ñ" 'newline-and-indent
      :n ok-escape-key (cmd! (evil-ex-nohighlight) (evil-force-normal-state))
      :n "zx" 'ok-kill-current-buffer
      :n "C-x" 'evil-numbers/inc-at-pt
      :n "C-z" 'evil-numbers/dec-at-pt
      :n "M-t" 'ok-run-q-macro
      :n "M-d" 'ok-run-w-macro
      :n "M-y" 'goto-last-change
      :n "M-o" 'goto-last-change-reverse)

;; g-prefixed operators.
(map! :nv "gb" 'ok-yank-without-filling
      :nv "gh" 'ok-evil-webpaste
      :nv "go" '+evil:yank-unindented
      ;; Unbind Doom's gs (easymotion prefix) in all states first, so
      ;; that gs works as an operator followed by a motion.
      :nvm "gs" nil
      :nv "gs" 'ok-evil-three-backticks-yank
      :nvm "gy" 'ok-evil-reddit-yank
      :nvm "gq" 'ok-org-quote-block)

;;§§ Visual state

(map! :v "u" nil
      :v "i" nil
      :v "l" evil-inner-text-objects-map
      :v "L" 'evil-insert
      :v "A" 'evil-append
      :v ok-escape-key 'evil-exit-visual-state
      :v [escape] 'evil-exit-visual-state)

;;§§ SPC prefix (everywhere)

(map! :prefix "SPC"
      :n "v" 'browse-url-at-point
      :nv "gl" 'magit-log-buffer-file
      :n "gb" 'magit-blame-addition
      :n "q" 'ok-wrap-word-in-backticks
      :nv "f" 'fill-paragraph)

;; In code, fill comments and docstrings as markdown.
(map! :map prog-mode-map
      :prefix "SPC"
      :n "f" 'ok-fill-as-markdown)

;;§§ Leader (,)

(map! :leader
      ;; Apparently, one should bind this here, not in the file map.
      :desc "Find file in project" "fp" 'project-find-file
      :desc "Open config" "v" (cmd! (find-file "~/.doom.d/config.el"))
      :desc "Load config" "d" (cmd! (load-file "~/.doom.d/config.el"))
      :desc "Webpaste buffer" "h" 'webpaste-paste-buffer
      :desc "List buffers" "l" 'ok-list-buffers
      :desc "Claude Code" "c" 'claude-code-ide-menu
      :desc "code" "C" doom-leader-code-map
      "e" 'eval-expression
      "k" 'org-capture
      :desc "Search project for symbol at point"
      "#" '+default/search-project-for-symbol-at-point
      "*" nil
      "X" nil
      ";" nil)

(map! :map doom-leader-buffer-map
      "b" 'switch-to-buffer
      "l" 'ok-list-buffers)

;;§ Completion

;; Don't pop up the completion menu when idling in insert mode; only
;; complete on demand (TAB in insert state).
(setq company-idle-delay nil)

(map! :after company
      :map company-active-map
      "C-e" 'company-select-next
      "C-u" 'company-select-previous
      ok-escape-key 'company-abort)

(defun ok-file-name-before-point ()
  "Returns the text between point and the closest preceding whitespace,
quote, `=` or bracket character, or the beginning of the buffer if there
is no such character. Returns \"\" if point is right after one."
  (buffer-substring-no-properties
   (save-excursion
     (skip-chars-backward "^ \t\n\"'`=()[]{}<>")
     (point))
   (point)))

(defun ok-file-name-completions (name)
  "Returns the existing files and directories that complete `name`.
Each result is the directory part of `name` (possibly empty) followed by
a file name from that directory that starts with the non-directory part
of `name`; directory names end with `/`. Relative names are looked up in
`default-directory`. `./` and `../` are left out."
  (let ((dir (file-name-directory name)))
    (when (file-directory-p (expand-file-name (or dir ".")))
      (thread-last
        (file-name-all-completions (file-name-nondirectory name)
                                   (expand-file-name (or dir ".")))
        (seq-remove (lambda (f) (member f '("./" "../"))))
        (mapcar (lambda (f) (concat dir f)))))))

(defun ok-company-files (command &optional arg &rest _)
  "Completes the file name before point with company.
The name may be any absolute or relative file name, also one without
`./` in front; relative names are completed in `default-directory`."
  (interactive (list 'interactive))
  (pcase command
    ('interactive
     (require 'company)
     (company-begin-backend 'ok-company-files))
    ('prefix (ok-file-name-before-point))
    ('candidates (ok-file-name-completions arg))
    ('kind (if (string-suffix-p "/" arg) 'folder 'file))
    ;; After a directory is chosen, go on completing the files in it.
    ;; Company calls this while it is still finishing the completion,
    ;; with `company-backend` let-bound, so a new completion started here
    ;; would be undone when it returns; the timer starts it afterwards.
    ('post-completion
     (when (string-suffix-p "/" arg)
       (run-at-time 0 nil #'ok-company-files-restart)))))

(defun ok-company-files-restart ()
  "Starts `ok-company-files` at point and shows its candidates.
Does nothing if there are no candidates."
  ;; Company draws the tooltip and turns on `company-active-map` in
  ;; `company-post-command`, which only runs after a command, so this
  ;; runs it too. It aborts completion if `this-command` is nil, as it is
  ;; in a timer, so `this-command` is bound to the backend.
  (let ((this-command 'ok-company-files))
    (condition-case nil
        (progn
          (company-begin-backend 'ok-company-files)
          (company-post-command))
      (user-error nil))))

(map! :i "C-a" 'ok-company-files)

(map! :after vertico
      :map vertico-map
      "RET" 'vertico-directory-enter
      "C-e" 'vertico-next
      "C-u" 'vertico-previous
      "C-<return>" 'vertico-exit-input)

(map! :map minibuffer-local-map
      "C-n" 'evil-backward-word-begin
      "C-i" 'evil-forward-word-end
      "C-<return>" 'exit-minibuffer
      "M-n" 'doom/delete-backward-word)

;;§ Structural editing (esexp)

;; s-expression editing in all programming modes (and the CIDER REPL).
(map! :map (prog-mode-map cider-repl-mode-map)
      :n "(" 'esexp-backward-paren
      :n ")" 'esexp-forward-paren
      :n "M-i" 'esexp-transpose-sexps
      :n "M-n" (cmd! (esexp-transpose-sexps -1))
      :n "C-M-i" (cmd! (esexp-transpose-forms 1))
      :n "C-M-n" (cmd! (esexp-transpose-forms -1))
      :n "M-e" 'paredit-splice-sexp
      :n "M-u" 'paredit-raise-sexp
      :n "C-M-u" 'esexp-raise-form
      :n "C-i" 'esexp-forward-slurp-sexp
      :n "C-n" 'esexp-backward-slurp-sexp
      :n "C-m" 'esexp-backward-barf-sexp
      :n "C-ä" 'esexp-forward-barf-sexp
      :n "M-l" 'paredit-backward-up
      :n "M-q" 'paredit-backward-up
      ;; Since C-i is bound, the tab key needs its own binding.
      :n "<tab>" 'outline-cycle
      :n "S-<tab>" 'outline-cycle-buffer
      ;; Do nothing on RET in normal state.
      :n "<return>" (cmd!)
      :prefix "SPC"
      :n "<tab>" 'consult-outline
      :n "i" 'esexp-insert-at-end
      :n "n" 'esexp-insert-at-head
      ;; Wrap the form or element at point, and insert at the beginning
      ;; or end.
      :n "l" (cmd! (esexp-wrap 'form "(" ")" 'beg))
      :n "L" (cmd! (esexp-wrap 'form "(" ")" 'end))
      :n "w" (cmd! (esexp-wrap 'element "(" ")" 'beg))
      :n "W" (cmd! (esexp-wrap 'element "(" ")" 'end))
      :n "e[" (cmd! (esexp-wrap 'element "[" "]" 'beg))
      :n "e]" (cmd! (esexp-wrap 'element "[" "]" 'end))
      :n "e{" (cmd! (esexp-wrap 'element "{" "}" 'beg))
      :n "e}" (cmd! (esexp-wrap 'element "{" "}" 'end))
      :n "[" (cmd! (esexp-wrap 'form "[" "]" 'beg))
      :n "]" (cmd! (esexp-wrap 'form "[" "]" 'end))
      :n "{" (cmd! (esexp-wrap 'form "{" "}" 'beg))
      :n "}" (cmd! (esexp-wrap 'form "{" "}" 'end)))

;;§ Misc modes

(map! :map comint-mode-map
      "," nil)

(map! :map help-mode-map
      :n "i" nil)

(map! :map dired-mode-map
      :n "e" 'next-line
      :n "u" 'previous-line
      :n "q" nil)

(map! :map latex-mode-map
      :prefix "SPC"
      :n "et" (cmd! (shell-command "make")))

;;§§ Webpaste

(setq webpaste-provider-priority
      '("dpaste.com" "gist.github.com" "paste.mozilla.org" "dpaste.org"))

(evil-define-operator ok-evil-webpaste (beg end)
  "Paste the text to a pastebin and put the URL in the kill ring."
  :repeat nil
  :move-point nil
  (webpaste-paste-region beg end))

;;§§ Terminals

;; Settings for the terminals vterm and ghostel (Claude Code runs in
;; ghostel, see Claude Code).

;; A terminal wraps its own lines, so Emacs must not wrap them again.
;; With `global-visual-line-mode' (see UI), a line as wide as the window
;; wraps, which moves the cursor at its end to the line below and breaks
;; full-width lines like Claude Code's separators.
(defun ok-no-line-wrap-h ()
  "Turn off line wrapping in the current buffer.
Turn off `visual-line-mode', and truncate long lines instead."
  (visual-line-mode -1)
  (setq-local truncate-lines t))

(add-hook! '(vterm-mode-hook ghostel-mode-hook) #'ok-no-line-wrap-h)

(defun ok-terminal-send-newline ()
  "Send C-j to the terminal of the current buffer.
The buffer is a vterm or ghostel buffer. Claude Code reads C-j as a
newline in its prompt; shells read it as RET."
  (interactive)
  (if (derived-mode-p 'ghostel-mode)
      (ghostel-send-key "j" "ctrl")
    (vterm-send-key "j" nil nil t)))

;; evil-collection binds vim's keys in vterm, as versions that edit the
;; terminal's prompt instead of the buffer. Its bindings beat my global
;; ones, so redo them for my layout. It binds them in its setup function,
;; after `evil-collection-vterm' has loaded, so `:after' would run too
;; early; `evil-collection-setup-hook' runs after the setup.
(defun ok-vterm-evil-keys-h (mode _keymaps)
  "Rebind evil-collection's vterm keys for my layout, when MODE is vterm."
  (when (eq mode 'vterm)
    (map! :map vterm-mode-map
          ;; Let my global motion keys through: i right, u up, j end of
          ;; word.
          :n "i" nil
          :n "I" nil
          :n "u" nil
          :n "j" nil
          ;; Its insert, undo and down, on my keys. Its down stops at the
          ;; last prompt.
          :n "l" 'evil-collection-vterm-insert
          :n "L" 'evil-collection-vterm-insert-line
          :n "k" 'vterm-undo
          :n "e" 'evil-collection-vterm-next-line
          ;; In normal state, keys that no evil map binds (like I and U)
          ;; reach vterm's own map, which types them into the terminal.
          ;; Make them do nothing, as in other buffers.
          :n [remap vterm--self-insert] #'undefined
          ;; The program in the terminal edits the prompt, not Emacs, so
          ;; send it the keys for what these do elsewhere: TAB completes,
          ;; and C-w deletes the word before the cursor.
          :i [tab] 'vterm-send-tab
          :i "C-e" (cmd! (vterm-send-key "w" nil nil t))
          ;; S-RET inserts a newline elsewhere. claude-code-ide binds it
          ;; itself, but in Emacs's local map, which evil's insert state
          ;; map beats.
          :i "S-<return>" #'ok-terminal-send-newline
          ;; Terminal programs use ESC and C-g (Claude cancels with ESC,
          ;; and C-g opens its prompt in $EDITOR), so send them there in
          ;; both states. My escape key (F13) still leaves insert state.
          :ni [escape] #'vterm-send-escape
          :ni "C-g" #'vterm-send-C-g)))

(add-hook 'evil-collection-setup-hook #'ok-vterm-evil-keys-h)

;; evil-ghostel (from Nix, like ghostel) makes evil's commands drive the
;; terminal's line editor. It remaps evil's commands instead of binding
;; vim's keys, so my layout works as it is. The keys below do what the
;; vterm ones above do.
(use-package! evil-ghostel
  :hook (ghostel-mode . evil-ghostel-mode)
  :init
  ;; Send ESC in insert state to the terminal (Claude cancels with it).
  ;; My escape key (F13) still leaves insert state.
  (setq evil-ghostel-escape 'terminal)
  :config
  (map! :map evil-ghostel-mode-map
        ;; Its down stops at the last prompt; my down is e.
        :n [remap evil-next-visual-line] #'evil-ghostel-next-line
        ;; Keys that no evil map binds would type into the terminal.
        :n [remap self-insert-command] #'undefined
        :i [tab] (cmd! (ghostel-send-key "tab"))
        :i "C-e" (cmd! (ghostel-send-key "w" "ctrl"))
        ;; In Claude Code, opens a buffer to write the prompt in (see
        ;; Claude Code).
        :ni "C-s" (ok-conditional-key
                   (lambda () (ok-claude-buffer-p (current-buffer)))
                   #'ok-claude-compose)
        :i "S-<return>" #'ok-terminal-send-newline
        :n [escape] (cmd! (ghostel-send-key "escape"))
        :ni "C-g" #'ghostel-send-C-g))

;;§§ Claude Code

;; claude-code-ide runs Claude Code in a terminal buffer (, C opens its
;; menu).
(after! claude-code-ide
  ;; ghostel draws Claude Code without vterm's flicker and broken
  ;; redraws, and lets evil set the cursor shape (see Terminals). Its
  ;; native module comes from Nix (see ~/dotfiles/home.nix).
  (setq claude-code-ide-terminal-backend 'ghostel)
  ;; Let Claude use Emacs's xref, imenu, tree-sitter and project info
  ;; over MCP.
  (claude-code-ide-emacs-tools-setup))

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

;; Write prompts in an org buffer below Claude's window: C-z in the
;; Claude window opens it, C-c C-c sends it, and C-c C-k closes it. In
;; Claude's own prompt, evil-ghostel only edits the line the cursor is
;; on, and C-g (Claude's own editor) hides the chat until the editor is
;; done.
;;
;; Check after upgrading: this reads Claude Code's screen: its prompt
;; between rows of ─, starting with ❯ and a no-break space, and "esc to
;; interrupt" above it while Claude works. It clears the prompt with
;; one C-c (two quit Claude). Check that C-z still moves typed text to
;; the prompt buffer, and leaves Claude's prompt empty.

(defvar ok-claude-compose-height 20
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
;; survives C-z and sending, and that a message ending in @word is
;; sent.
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

;;§ Tests

(defun ok-run-tests (&optional selector)
  "Run the tests of my libraries (in `test/') in this Emacs.
The libraries and test files are loaded again first, so the tests check
the files as they are now. SELECTOR is a regexp for the test names;
with a prefix argument, ask for it. `test/run.sh' runs the tests in a
fresh Emacs instead."
  (interactive
   (list (if current-prefix-arg
             (read-regexp "Run tests matching: " "^ok-")
           "^ok-")))
  (require 'ert)
  (dolist (lib '("utils" "esexp" "fill-as-markdown"))
    (load (expand-file-name (concat "lisp/" lib) doom-user-dir) nil t))
  (dolist (file (directory-files (expand-file-name "test" doom-user-dir)
                                 t "-test\\.el\\'"))
    (load file nil t))
  (ert (or selector "^ok-")))

;;§ Language and tool configs

(load! "config/elisp")
(load! "config/clojure")
(load! "config/python")
(load! "config/org")
(load! "config/git")

;;; config/git.el -*- lexical-binding: t; -*-

;; Git: magit, git-rebase and smerge.

;;§ Magit

(after! magit
  ;; Don't highlight word-level changes within hunks.
  (setq magit-diff-refine-hunk nil
        ;; Show magit buffers in other windows, like magit does by default
        ;; (Doom changes this).
        magit-display-buffer-function #'magit-display-buffer-traditional
        ;; Quitting a magit buffer keeps its window (Doom's
        ;; `magit-mode-quit-window' deletes it if magit made it).
        magit-bury-buffer-function #'ok-bury-buffer-keep-window))

(defun ok-bury-buffer-keep-window (kill)
  "Bury the current buffer, or kill it if KILL is non-nil.
If the selected window shows the buffer, it shows the buffer that
`switch-to-prev-buffer' picks instead, preferring buffers that don't
belong in another window (see `ok-shown-elsewhere-p'). The window is
never deleted or resized."
  (let ((buffer (current-buffer)))
    (when (eq (window-buffer) buffer)
      (let ((switch-to-prev-buffer-skip #'ok-shown-elsewhere-p))
        (switch-to-prev-buffer nil 'bury)))
    (if kill
        (kill-buffer buffer)
      (bury-buffer buffer))))

(defun ok-magit-diff-master ()
  "Diff the working tree with master."
  (interactive)
  (apply #'magit-diff-range "master" (magit-diff-arguments)))

(defun ok-magit-diff-dev ()
  "Diff the working tree with dev."
  (interactive)
  (apply #'magit-diff-range "dev" (magit-diff-arguments)))

;; Add the two commands above to the diff menu, after "Show stash".
(after! magit-diff
  (transient-append-suffix 'magit-diff "t"
    '("m" "Diff with master" ok-magit-diff-master))
  (transient-append-suffix 'magit-diff "m"
    '("v" "Diff with dev" ok-magit-diff-dev)))

(defun ok-magit-copy-current-branch ()
  "Show the current branch in the echo area and add it to the kill ring."
  (interactive)
  (if-let* ((branch (magit-get-current-branch)))
      (progn (kill-new branch)
             (message "%s" branch))
    (user-error "There is no current branch")))

(map! :leader
      :desc "Copy current branch" "g M-y" 'ok-magit-copy-current-branch)

;;§§ Keybindings

(defun ok-rebind-in-keymaps (prefix suffix bindings)
  "Change BINDINGS in all keymap variables named PREFIX...SUFFIX.
BINDINGS is a list of (TO FROM) pairs, applied in order. TO is bound to
whatever FROM is bound to in that keymap, or unbound if FROM is nil."
  (mapatoms
   (lambda (sym)
     (let ((name (symbol-name sym)))
       (when (and (boundp sym)
                  (string-prefix-p prefix name)
                  (string-suffix-p suffix name)
                  (keymapp (symbol-value sym)))
         (let ((map (symbol-value sym)))
           (pcase-dolist (`(,to ,from) bindings)
             (define-key map (kbd to)
                         (and from (lookup-key map (kbd from)))))))))))

;; Magit binds keys in many maps, including the section maps that are
;; active on parts of the buffer (and take precedence over evil). Move
;; unstage from u/U to x/X everywhere (u is "up" for me), and renaming
;; (files, branches, remotes) from R to O, and free g/G and R.
(after! magit
  (ok-rebind-in-keymaps "magit" "-map"
                        '(("x" "u")
                          ("X" "U")
                          ("O" "R")
                          ("g" nil)
                          ("G" nil)
                          ("u" nil)
                          ("U" nil)
                          ("R" nil))))

;; The same keys in the magit-dispatch menu. evil-collection
;; changes the menu's keys to match its own keys in magit buffers (e.g. '
;; for Submodule); then use my keys for these.
;;
;; Check after upgrading: this runs after evil-collection's
;; `evil-collection-magit-adjust-popups'. Check the keys in
;; `magit-dispatch'.
(defun ok-magit-dispatch-keys-a (&rest _)
  "Use my keys for some commands in `magit-dispatch'."
  (transient-suffix-put 'magit-dispatch 'magit-reset :key "R")
  (transient-suffix-put 'magit-dispatch 'magit-discard :key "k")
  (transient-suffix-put 'magit-dispatch 'magit-unstage :key "x")
  (transient-suffix-put 'magit-dispatch 'magit-unstage-all :key "X"))

(advice-add 'evil-collection-magit-adjust-popups :after
            #'ok-magit-dispatch-keys-a)

;; All reset commands ask for a commit with this. By default it suggests
;; the branch or commit at point, or else the current branch (a useless
;; default when resetting). Add HEAD~1, to undo the last commit, and make
;; it the default when there's nothing at point.
;;
;; Check after upgrading: this overrides
;; `magit-reset-read-branch-or-commit'.
(defun ok-magit-reset-read-commit (prompt)
  "Read a commit to reset to, suggesting HEAD~1.
PROMPT is a format string, with %s for the current branch."
  (let ((at-point (or (magit-branch-at-point) (magit-commit-at-point))))
    (magit-completing-read
     (format prompt (or (magit-get-current-branch) "detached head"))
     (delete-dups (delq nil (cons at-point
                                  (cons "HEAD~1"
                                        (magit-list-refnames nil t)))))
     nil 'any nil 'magit-revision-history
     (or at-point "HEAD~1"))))

(advice-add 'magit-reset-read-branch-or-commit :override
            #'ok-magit-reset-read-commit)

(map! :after magit
      :map magit-blob-mode-map
      "n" nil
      :map magit-log-mode-map
      "u" 'previous-line
      "C-u" (cmd! (previous-line 10))
      "C-e" (cmd! (next-line 10))
      :map magit-blame-mode-map
      :n "<return>" 'magit-show-commit
      :map (magit-mode-map magit-log-select-mode-map magit-log-mode-map)
      "," doom-leader-map
      "å" 'evil-window-next
      "ä" 'ok-other-window
      :n "u" 'previous-line
      :n "e" 'next-line
      :v "u" 'evil-previous-visual-line
      :v "e" 'evil-next-visual-line
      :map (magit-status-mode-map magit-mode-map)
      "<tab>" 'magit-section-toggle
      ok-escape-key 'keyboard-quit
      "<f2>" 'magit-refresh-all
      "gg" 'evil-goto-first-line
      "G" 'evil-goto-line
      ":" 'evil-ex
      "/" 'evil-ex-search-forward
      "?" 'evil-ex-search-backward
      "M-h" 'magit-dispatch
      "h" 'evil-ex-search-next
      "H" 'evil-ex-search-previous
      "e" 'next-line
      "u" 'previous-line
      :n "i" 'evil-forward-char
      :n "n" 'evil-backward-char
      ;; Moving by section
      "C-u" 'magit-section-backward
      :nv "C-u" 'magit-section-backward
      "C-e" 'magit-section-forward
      "C-n" 'magit-section-backward-sibling
      "C-i" 'magit-section-forward-sibling
      ;; Moving by line
      "M-u" 'magit-previous-line
      "M-e" 'magit-next-line
      "M-C-u" 'ok-move-up-15-lines
      "M-C-e" 'ok-move-down-15-lines
      "C-q" 'set-mark-command
      ;; Reset HEAD and index to a commit, without the menu. With a prefix
      ;; argument, also reset the working tree.
      "C-r" 'magit-reset-quickly
      "x" 'magit-unstage
      "X" 'magit-unstage-all
      :nv "x" 'magit-unstage
      :nv "X" 'magit-unstage-all
      ;; Discard (on files and hunks)
      :nv "k" 'magit-delete-thing
      :nv "C-d" 'magit-delete-thing
      :n "R" 'magit-reset
      :n "O" 'magit-file-rename
      :n "gz" 'magit-jump-to-stashes
      :n "z" 'magit-stash)

;;§§ git-rebase (the interactive rebase todo list)

;; evil-collection binds its own keys in `git-rebase-mode-map' after
;; git-rebase loads, overriding some of these (u, e). Binding them from
;; the mode hook makes sure mine win.
(defun ok-git-rebase-keys-h ()
  "Set my keybindings in `git-rebase-mode-map'."
  (map! :map git-rebase-mode-map
        "," doom-leader-map
        "å" 'evil-window-next
        "ä" 'ok-other-window
        "M-u" 'git-rebase-move-line-up
        "M-e" 'git-rebase-move-line-down
        "a" 'git-rebase-edit
        "d" 'git-rebase-kill-line
        "p" 'git-rebase-pick
        "q" 'with-editor-cancel
        :n "u" 'previous-line
        :n "e" 'next-line
        :n "t" 'git-rebase-edit
        :n "k" 'git-rebase-undo
        :n "M-u" 'git-rebase-move-line-up
        :n "M-e" 'git-rebase-move-line-down
        :v "u" 'evil-previous-visual-line
        :v "e" 'evil-next-visual-line))

(add-hook 'git-rebase-mode-hook #'ok-git-rebase-keys-h)

;; Commit messages, rebase todo lists etc. start in insert state.
(add-hook 'with-editor-mode-hook #'evil-insert-state)

;; Go through earlier commit messages (including ones from canceled commits
;; and from commits undone with reset). Magit binds these to keys I use for
;; switching buffers.
(map! :after git-commit
      :map git-commit-mode-map
      :nie "C-<up>" 'git-commit-prev-message
      :nie "C-<down>" 'git-commit-next-message)

;;§ smerge (resolving merge conflicts)

(defvar ok-smerge-map (make-sparse-keymap)
  "Commands for resolving merge conflicts.")

(map! :map ok-smerge-map
      "u" 'smerge-keep-upper
      "e" 'smerge-keep-lower
      "a" 'smerge-keep-all
      "n" 'smerge-next
      "p" 'smerge-prev
      "d" 'smerge-ediff
      "r" 'smerge-refine)

(map! :map (prog-mode-map cider-repl-mode-map)
      :prefix "SPC"
      :n "u" ok-smerge-map)

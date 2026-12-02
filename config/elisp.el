;;; config/elisp.el -*- lexical-binding: t; -*-

;; Emacs Lisp: evaluation and documentation commands under SPC.

(defun ok-eval-region (beg end)
  "Evaluate the region from BEG to END and say so.
Plain `eval-region' is silent, so it's hard to tell that it did anything."
  (interactive "r")
  (eval-region beg end)
  (message "Evaluated region"))

(defun ok-eval-form ()
  "Evaluate the innermost form around point."
  (interactive)
  (apply #'ok-eval-region (or (esexp-true-form-positions)
                              (user-error "Not in a form"))))

;; Elisp docstrings: the first line is a summary of its own (checkdoc
;; wants that), and the other lines start in column 0.
(setq-hook! 'emacs-lisp-mode-hook
  ok-markdown-separate-first-line t
  ok-markdown-docstring-indent 0)

(map! :map (emacs-lisp-mode-map lisp-interaction-mode-map)
      :prefix "SPC"
      :n "dd" 'describe-symbol
      :n "dv" 'describe-variable
      :n "df" 'describe-function
      :n "sw" 'evil-goto-definition
      :n "et" 'eval-defun
      ;; With a prefix arg, `eval-defun' instruments the defun for edebug.
      :n "ed" (cmd! (eval-defun t))
      :n "eb" 'eval-buffer
      :n "ef" 'ok-eval-form
      :n "es" 'eval-last-sexp
      :v "et" 'ok-eval-region
      :n "m" 'macrostep-expand)

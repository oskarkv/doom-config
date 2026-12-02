;;; config/python.el -*- lexical-binding: t; -*-

;; Python: just a REPL and sending code to it.

(after! python
  ;; Don't use a pager for `help()` in the REPL.
  (add-to-list 'python-shell-process-environment "PAGER=cat"))

(map! :after python
      :map python-mode-map
      :prefix "SPC"
      :n "jj" 'run-python
      :n "eb" 'python-shell-send-buffer
      :n "ef" 'python-shell-send-defun
      :n "et" (cmd! (python-shell-send-region (pos-bol) (pos-eol)))
      :v "et" 'python-shell-send-region
      :n "f" 'python-fill-paragraph)

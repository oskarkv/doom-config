;;; test/test-helper.el -*- lexical-binding: t; -*-

;; Helpers for my ERT tests in this directory. The tests need this config
;; (evil, clojure-mode, my libraries), so run them with test/run.sh (in a
;; fresh Emacs), or with `M-x ok-run-tests' in a running Emacs.

(require 'ert)

(defmacro ok-test-with-buffer (mode text &rest body)
  "Run BODY in a temporary buffer in MODE, containing TEXT.
MODE is evaluated, e.g. `'clojure-mode'.
A `|` in TEXT marks where point starts, and is removed. Without one,
point starts at the beginning."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     (let ((start (when (search-forward "|" nil t)
                    (delete-char -1)
                    (point))))
       (funcall ,mode)
       (goto-char (or start (point-min)))
       ,@body)))

(defun ok-test-goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(defun ok-test-text (pos)
  "Return the buffer text between the positions in POS, a (BEG END) list."
  (and pos (buffer-substring-no-properties (car pos) (cadr pos))))

(defun ok-test-line ()
  "Return the current line's text."
  (buffer-substring-no-properties (pos-bol) (pos-eol)))

(provide 'test-helper)

;;; test/esexp-test.el -*- lexical-binding: t; -*-

;; Tests for lisp/esexp.el, on a Clojure sample.

(load (expand-file-name "test-helper"
                        (file-name-directory (or load-file-name
                                                 buffer-file-name)))
      nil t)

(defconst ok-esexp-test-code
  "(defn foo [x]
  (let [s \"a (string) here\"
        m #{:a :b}]
    (bar x (baz 1 2)) ; trailing
    @(atom {:k [1 2]})))")

(defmacro ok-esexp-test-at (string &rest body)
  "Run BODY in a Clojure buffer with the sample, point at STRING."
  (declare (indent 1))
  `(ok-test-with-buffer 'clojure-mode ok-esexp-test-code
     (evil-local-mode 1)
     (ok-test-goto ,string)
     ,@body))

;;§ Forms

(ert-deftest ok-esexp-form-inside ()
  (ok-esexp-test-at "baz 1"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "(baz 1 2)"))
    (should (equal (ok-test-text (esexp-form-positions nil))
                   "baz 1 2"))))

(ert-deftest ok-esexp-form-on-parens ()
  (ok-esexp-test-at "(baz"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "(baz 1 2)")))
  ;; The ) that closes (bar ...)
  (ok-esexp-test-at ") ; trailing"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "(bar x (baz 1 2))"))))

(ert-deftest ok-esexp-form-ignores-parens-in-strings ()
  (ok-esexp-test-at "string"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "[s \"a (string) here\"\n        m #{:a :b}]"))))

(ert-deftest ok-esexp-form-includes-prefix ()
  (ok-esexp-test-at "atom"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "@(atom {:k [1 2]})")))
  (ok-esexp-test-at ":a :b"
    (should (equal (ok-test-text (esexp-true-form-positions))
                   "#{:a :b}"))))

(ert-deftest ok-esexp-toplevel ()
  (ok-esexp-test-at "baz 1"
    (should (equal (ok-test-text (esexp-true-toplevel-positions))
                   ok-esexp-test-code))))

;;§ Strings, elements and comments

(ert-deftest ok-esexp-string ()
  (ok-esexp-test-at "string"
    (should (equal (ok-test-text (esexp-string-positions t))
                   "\"a (string) here\""))
    (should (equal (ok-test-text (esexp-string-positions nil))
                   "a (string) here"))))

(ert-deftest ok-esexp-element ()
  (ok-esexp-test-at "baz 1"
    (should (equal (ok-test-text (esexp-true-element-positions)) "baz")))
  (ok-esexp-test-at ":k"
    (should (equal (ok-test-text (esexp-true-element-positions)) ":k")))
  (ok-esexp-test-at "[1 2]"
    (should (equal (ok-test-text (esexp-true-element-positions))
                   "[1 2]")))
  (ok-esexp-test-at "\"a ("
    (should (equal (ok-test-text (esexp-true-element-positions))
                   "\"a (string) here\""))))

(ert-deftest ok-esexp-comment ()
  (ok-test-with-buffer 'clojure-mode
      ";; A comment\n;; on |two lines\n(def x 1) ; after code"
    (should (equal (ok-test-text (esexp-comment-positions nil))
                   "A comment\n;; on two lines"))
    (ok-test-goto "after")
    (should (equal (ok-test-text (esexp-comment-positions nil))
                   "after code"))))

(ert-deftest ok-esexp-no-form ()
  (ok-test-with-buffer 'clojure-mode "foo |bar"
    (should-not (esexp-true-form-positions))))

;;§ Commands

(ert-deftest ok-esexp-transpose ()
  (ok-esexp-test-at "x (baz"
    (esexp-transpose-sexps 1)
    (should (equal (ok-test-line) "    (bar (baz 1 2) x) ; trailing"))
    (should (eq (char-after) ?x))))

(ert-deftest ok-esexp-barf ()
  (ok-esexp-test-at "baz 1"
    (esexp-forward-barf-sexp)
    (should (equal (ok-test-line) "    (bar x (baz 1) 2) ; trailing"))))

(ert-deftest ok-esexp-raise ()
  (ok-esexp-test-at "baz 1"
    (esexp-raise-form)
    (should (equal (ok-test-line) "    (baz 1 2) ; trailing"))))

(ert-deftest ok-esexp-wrap ()
  (ok-esexp-test-at "x (baz"
    (esexp-wrap 'element "(" ")" 'beg)
    (should (equal (ok-test-line) "    (bar (x) (baz 1 2)) ; trailing"))
    (should (eq (char-before) ?\())))

(ert-deftest ok-esexp-insert-at-head-and-end ()
  (ok-esexp-test-at "baz 1"
    (esexp-insert-at-head)
    (should (looking-at-p "baz 1 2)")))
  (ok-esexp-test-at "baz 1"
    (esexp-insert-at-end)
    (should (looking-at-p ")) ; trailing"))))

(ert-deftest ok-esexp-paren-motions-skip-strings ()
  (ok-esexp-test-at "let [s"
    (esexp-forward-paren)
    (esexp-forward-paren)
    (should (eq (char-after) ?{)))
  (ok-esexp-test-at "here"
    (esexp-backward-paren)
    (should (eq (char-after) ?\[))))

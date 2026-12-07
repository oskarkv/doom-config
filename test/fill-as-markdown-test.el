;;; test/fill-as-markdown-test.el -*- lexical-binding: t; -*-

;; Tests for lisp/fill-as-markdown.el. The fill settings are set in each
;; test, so the tests check the library, not my mode hooks.

(load (expand-file-name "test-helper"
                        (file-name-directory (or load-file-name
                                                 buffer-file-name)))
      nil t)

(defun ok-fill-test (mode text settings search)
  "Return TEXT in MODE, after filling as markdown at SEARCH.
SETTINGS is an alist of buffer-local variables to set first."
  (ok-test-with-buffer mode text
    (pcase-dolist (`(,var . ,value) settings)
      (set (make-local-variable var) value))
    (ok-test-goto search)
    (ok-fill-as-markdown)
    (buffer-substring-no-properties (point-min) (point-max))))

(defconst ok-fill-test-clojure '((ok-markdown-fill-column . 72)))

(defconst ok-fill-test-elisp '((ok-markdown-fill-column . 80)
                               (ok-markdown-separate-first-line . t)
                               (ok-markdown-docstring-indent . 0)))

;;§ Comments

(ert-deftest ok-fill-clojure-comment ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat
      ";; This is a long comment paragraph that should be filled to column"
      " seventy two, joined with\n"
      ";; this line.\n"
      ";;\n"
      ";; - A list item that is long enough to wrap onto the next line with"
      " a hanging indent here.\n"
      ";; - Short.\n"
      ";;\n"
      ";; ```clojure\n"
      ";; (this is code that must not be filled, even though it is quite a"
      " long line of code yes)\n"
      ";; ```\n")
     ok-fill-test-clojure "column")
    (concat
     ";; This is a long comment paragraph that should be filled to column\n"
     ";; seventy two, joined with this line.\n"
     ";;\n"
     ";; - A list item that is long enough to wrap onto the next line with"
     " a\n"
     ";;   hanging indent here.\n"
     ";; - Short.\n"
     ";;\n"
     ";; ```clojure\n"
     ";; (this is code that must not be filled, even though it is quite a"
     " long line of code yes)\n"
     ";; ```\n"))))

(ert-deftest ok-fill-comment-not-joined-with-heading ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat ";;§ Heading\n"
             ";; A comment right below a heading that is long enough to"
             " need filling, yes indeed it is long.")
     ok-fill-test-clojure "A comment")
    (concat ";;§ Heading\n"
            ";; A comment right below a heading that is long enough to"
            " need filling,\n"
            ";; yes indeed it is long."))))

(ert-deftest ok-fill-paragraph-after-code-block ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat ";; Before code.\n;;\n;; ```\n;; (code)\n;; ```\n;;\n"
             ";; A paragraph after the code block that is long enough that"
             " it needs to be filled, yes.\n")
     ok-fill-test-clojure "Before")
    (concat ";; Before code.\n;;\n;; ```\n;; (code)\n;; ```\n;;\n"
            ";; A paragraph after the code block that is long enough that"
            " it needs to\n"
            ";; be filled, yes.\n"))))

;;§ Docstrings

(ert-deftest ok-fill-clojure-docstring ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat
      "(defn foo\n"
      "  \"Does foo. This is a long docstring first line that should"
      " definitely be filled at seventy two.\n"
      "\n"
      "   - A list item in the docstring that is long enough to wrap onto"
      " the next line, yes.\n"
      "   - Another.\"\n"
      "  [x]\n"
      "  x)")
     ok-fill-test-clojure "Does foo")
    (concat
     "(defn foo\n"
     "  \"Does foo. This is a long docstring first line that should"
     " definitely\n"
     "   be filled at seventy two.\n"
     "\n"
     "   - A list item in the docstring that is long enough to wrap onto"
     " the\n"
     "     next line, yes.\n"
     "   - Another.\"\n"
     "  [x]\n"
     "  x)"))))

(ert-deftest ok-fill-clojure-one-line-docstring ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat "(defn bar\n"
             "  \"A single line docstring that is long enough that it has to"
             " be wrapped onto more lines.\"\n"
             "  [])")
     ok-fill-test-clojure "A single")
    (concat "(defn bar\n"
            "  \"A single line docstring that is long enough that it has to"
            " be wrapped\n"
            "   onto more lines.\"\n"
            "  [])"))))

(ert-deftest ok-fill-docstring-escaped-quote-point-before ()
  ;; Point at the beginning of the docstring's line, before the quote.
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat "(defn foo\n"
             "  \"Says \\\"hello\\\" to everyone in the world, and this line"
             " is long enough that it must be filled.\n"
             "   More.\"\n"
             "  [])")
     ok-fill-test-clojure "  \"Says")
    (concat "(defn foo\n"
            "  \"Says \\\"hello\\\" to everyone in the world, and this line"
            " is long enough\n"
            "   that it must be filled. More.\"\n"
            "  [])"))))

(ert-deftest ok-fill-elisp-docstring ()
  (should
   (equal
    (ok-fill-test
     'emacs-lisp-mode
     (concat "(defun foo ()\n"
             "  \"Summary line stays alone.\n"
             "This is a long description that should be filled but not"
             " joined with the summary line above it at all.\"\n"
             "  nil)")
     ok-fill-test-elisp "long description")
    (concat "(defun foo ()\n"
            "  \"Summary line stays alone.\n"
            "This is a long description that should be filled but not"
            " joined with the summary\n"
            "line above it at all.\"\n"
            "  nil)"))))

(ert-deftest ok-fill-python-docstring-and-comment ()
  (let ((filled
         (ok-fill-test
          'python-mode
          (concat
           "def foo():\n"
           "    \"\"\"Summary line here.\n"
           "\n"
           "    A long paragraph in a python docstring that should be filled"
           " to the fill column nicely and properly.\n"
           "\n"
           "    - item one that is long enough to be wrapped onto another"
           " line in the docstring, yes it is.\n"
           "    \"\"\"\n"
           "    return 1\n")
          '((ok-markdown-fill-column . 80))
          "long paragraph")))
    (should
     (equal filled
            (concat
             "def foo():\n"
             "    \"\"\"Summary line here.\n"
             "\n"
             "    A long paragraph in a python docstring that should be"
             " filled to the fill\n"
             "    column nicely and properly.\n"
             "\n"
             "    - item one that is long enough to be wrapped onto another"
             " line in the\n"
             "      docstring, yes it is.\n"
             "    \"\"\"\n"
             "    return 1\n")))))

;;§ Other strings

(ert-deftest ok-fill-clojure-one-line-string ()
  (should
   (equal
    (ok-fill-test
     'clojure-mode
     (concat "(f (str \"A string that is not a docstring, and that is long"
             " enough to be filled onto more lines.\"\n"
             "        x))")
     ok-fill-test-clojure "A string")
    (concat "(f (str \"A string that is not a docstring, and that is long"
            " enough to be\n"
            "         filled onto more lines.\"\n"
            "        x))"))))

(ert-deftest ok-fill-clojure-string-ignores-indentation ()
  ;; The lines after the first start at column 0, at less than the text
  ;; column, and at it, and all end up at the text column.
  (dolist (indents '((0 0) (6 9) (9 4)))
    (should
     (equal
      (ok-fill-test
       'clojure-mode
       (concat "(f (str \"A string that is not a docstring, and that is\n"
               (make-string (car indents) ?\s)
               "split onto lines\n"
               (make-string (cadr indents) ?\s)
               "with different indentation.\"\n"
               "        x))")
       ok-fill-test-clojure "A string")
      (concat "(f (str \"A string that is not a docstring, and that is split"
              " onto lines\n"
              "         with different indentation.\"\n"
              "        x))")))))

;;§ Filling twice

(ert-deftest ok-fill-twice-changes-nothing ()
  (ok-test-with-buffer 'clojure-mode
      (concat ";; A paragraph that is long enough that it needs to be"
              " filled when it is filled, yes.\n"
              "(defn f\n"
              "  \"A docstring that is also long enough that it needs to be"
              " filled, really.\"\n"
              "  [])\n")
    (setq-local ok-markdown-fill-column 72)
    (dolist (search '("A paragraph" "A docstring"))
      (ok-test-goto search)
      (ok-fill-as-markdown))
    (let ((once (buffer-string)))
      (dolist (search '("A paragraph" "A docstring"))
        (ok-test-goto search)
        (ok-fill-as-markdown))
      (should (equal (buffer-string) once)))))

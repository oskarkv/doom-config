;;; fill-as-markdown.el -*- lexical-binding: t; -*-

;; Fill comments and docstrings, in any language, as markdown.
;;
;; `ok-fill-as-markdown' fills the comment block or string (e.g. a
;; docstring) at point as if it were markdown: paragraphs are filled, list
;; items get hanging indents, and headings and code blocks are left alone.
;; It copies the text, without comment characters or indentation, to a
;; temporary markdown-mode buffer, fills it there, and puts the result
;; back. The buffer itself never changes major mode.

(declare-function markdown-cleanup-list-numbers "markdown-mode")

(defvar-local ok-markdown-fill-column nil
  "Column to fill comments and docstrings to, or nil for `fill-column'.")

(defvar-local ok-markdown-docstring-indent nil
  "Indentation of the lines after the first in a docstring that has none.
A docstring that already has more than one line keeps its indentation.
If nil, line up with the text after the opening quote, or, for triple
quotes as in Python, with the line the docstring starts on.")

(defvar-local ok-markdown-separate-first-line nil
  "Non-nil means never join a docstring's first line with the next.
For languages where the first line is a summary of its own, like Elisp.")

;;@ Filling markdown

(defun ok--fill-markdown-string (text width)
  "Return TEXT, as markdown, filled to WIDTH columns."
  (with-temp-buffer
    ;; Don't run my markdown and text mode hooks; they change the fill
    ;; column and more.
    (delay-mode-hooks (markdown-mode))
    (setq fill-column width)
    (insert text)
    (goto-char (point-min))
    (while (not (eobp))
      ;; `fill-paragraph' skips code blocks in markdown-mode.
      (fill-paragraph)
      (forward-paragraph))
    (markdown-cleanup-list-numbers)
    (buffer-string)))

(defun ok--replace-region (beg end string)
  "Replace the text between BEG and END with STRING, if it differs.
Point and markers in unchanged parts of the text stay where they are."
  (unless (equal string (buffer-substring-no-properties beg end))
    (let ((source (generate-new-buffer " *ok-fill-as-markdown*" t)))
      (unwind-protect
          (progn
            (with-current-buffer source
              (insert string))
            (save-restriction
              (narrow-to-region beg end)
              (replace-buffer-contents source)))
        (kill-buffer source)))))

(defun ok--fill-column ()
  "Return the column to fill comments and docstrings to."
  (or ok-markdown-fill-column fill-column))

;;@ Comments

(defun ok--heading-line-p ()
  "Return non-nil if the current line is an outline heading.
Only when `outline-minor-mode' is on, e.g. `;;@ Heading` comments."
  (and (bound-and-true-p outline-minor-mode)
       (save-excursion
         (forward-line 0)
         (looking-at-p outline-regexp))))

(defun ok--comment-line-prefix ()
  "Return the comment prefix of the current line, or nil.
The prefix is the indentation and the comment characters, e.g. `  ;;`,
of a line that only contains a comment (and isn't a heading)."
  (when-let* ((chars (and comment-start (string-trim comment-start)))
              (_ (not (string-empty-p chars))))
    (save-excursion
      (forward-line 0)
      (when (and (looking-at (concat "[ \t]*\\(?:" (regexp-quote chars)
                                     "\\)+"))
                 (not (ok--heading-line-p)))
        (let ((prefix (match-string-no-properties 0)))
          ;; Make sure the characters really start a comment (and aren't
          ;; e.g. in a string).
          (when (nth 4 (syntax-ppss (match-end 0)))
            prefix))))))

(defun ok--fill-comment (prefix)
  "Fill the block of comment lines with PREFIX around point."
  (let ((beg (pos-bol))
        (end (pos-eol)))
    (save-excursion
      (while (and (= 0 (forward-line -1))
                  (equal (ok--comment-line-prefix) prefix))
        (setq beg (point))))
    (save-excursion
      (while (and (= 0 (forward-line 1))
                  (equal (ok--comment-line-prefix) prefix))
        (setq end (pos-eol))))
    (let* ((text (replace-regexp-in-string
                  (concat "^" (regexp-quote prefix) " ?") ""
                  (buffer-substring-no-properties beg end)))
           (width (- (ok--fill-column) (string-width prefix) 1))
           (filled (ok--fill-markdown-string text width)))
      (ok--replace-region
       beg end
       (mapconcat (lambda (line)
                    (if (string-empty-p line)
                        prefix
                      (concat prefix " " line)))
                  (split-string filled "\n")
                  "\n")))))

;;@ Strings and docstrings

(defun ok--string-bounds ()
  "Return (START . END) of the string at point, delimiters included.
Point can also be before the string on its first line, e.g. at the
indentation. Return nil if there's no string."
  (save-excursion
    (let ((ppss (syntax-ppss)))
      (unless (nth 3 ppss)
        (skip-chars-forward " \t")
        (setq ppss (syntax-ppss (min (1+ (point)) (point-max)))))
      (when (nth 3 ppss)
        (let ((start (nth 8 ppss))
              (quote-char (char-after (nth 8 ppss))))
          ;; With triple quotes, the string syntax may start at the last
          ;; of the three quotes.
          (goto-char start)
          (skip-chars-backward (string quote-char) (- start 2))
          (setq start (point))
          (goto-char (nth 8 ppss))
          (forward-sexp)
          (cons start (point)))))))

(defun ok--delimiter-length (start)
  "Return the length of the string delimiter at START, 1 or 3."
  (let ((char (char-after start)))
    (if (and (eq char (char-after (+ start 1)))
             (eq char (char-after (+ start 2))))
        3
      1)))

(defun ok--indentation (line)
  "Return the number of leading spaces and tabs in LINE."
  (string-match "\\`[ \t]*" line)
  (match-end 0))

(defun ok--fill-string (start end)
  "Fill the string between START and END (delimiters included)."
  (let* ((dlen (ok--delimiter-length start))
         (open-end (+ start dlen))
         (close-beg (- end dlen))
         (lines (split-string (buffer-substring-no-properties
                               open-end close-beg)
                              "\n"))
         (first (car lines))
         (rest (cdr lines))
         ;; Keep a last line with only whitespace (the indentation of a
         ;; closing quote on its own line) as it is.
         (tail (when (and rest (string-blank-p (car (last rest))))
                 (car (last rest))))
         (rest (if tail (butlast rest) rest))
         (text-col (save-excursion (goto-char open-end) (current-column)))
         (indents (mapcar #'ok--indentation
                          (seq-remove #'string-blank-p rest)))
         (indent (cond (indents (apply #'min indents))
                       (ok-markdown-docstring-indent)
                       ((= dlen 3)
                        (save-excursion
                          (goto-char start)
                          (current-indentation)))
                       (t text-col)))
         ;; Make the first line as long as it is in the buffer, where it
         ;; starts after the quote rather than at INDENT.
         (offset (if (string-empty-p first) 0 (max 0 (- text-col indent))))
         (separate (and ok-markdown-separate-first-line
                        (not (string-empty-p first))
                        rest
                        (not (string-blank-p (car rest)))))
         ;; A blank line after the first line keeps it on its own.
         (text (concat (make-string offset ?x)
                       first
                       (if separate "\n" "")
                       (mapconcat (lambda (line)
                                    (concat "\n"
                                            (if (string-blank-p line)
                                                ""
                                              (substring line indent))))
                                  rest
                                  "")))
         (filled (substring (ok--fill-markdown-string
                             text (- (ok--fill-column) indent))
                            offset))
         ;; Remove that blank line again. It's the first one, since the
         ;; first paragraph is just the first line.
         (blank (and separate (string-search "\n\n" filled)))
         (filled (if blank
                     (concat (substring filled 0 blank)
                             (substring filled (1+ blank)))
                   filled))
         (filled-lines (split-string filled "\n"))
         (margin (make-string indent ?\s)))
    (ok--replace-region
     open-end close-beg
     (concat (car filled-lines)
             (mapconcat (lambda (line)
                          (concat "\n"
                                  (if (string-empty-p line)
                                      ""
                                    (concat margin line))))
                        (cdr filled-lines)
                        "")
             (if tail (concat "\n" tail) "")))))

;;@ The command

(defun ok-fill-as-markdown ()
  "Fill the comment or string (e.g. docstring) at point as markdown.
On a line with only a comment, fill the block of comment lines with the
same comment prefix. In a string, or before one on its first line, fill
the string. Elsewhere, call `fill-paragraph'."
  (interactive)
  (require 'markdown-mode)
  (let (prefix bounds)
    (cond ((setq prefix (ok--comment-line-prefix))
           (ok--fill-comment prefix))
          ((setq bounds (ok--string-bounds))
           (ok--fill-string (car bounds) (cdr bounds)))
          (t (fill-paragraph)))))

(provide 'fill-as-markdown)

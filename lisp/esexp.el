;;; esexp.el -*- lexical-binding: t; -*-

;; Evil text objects and commands for editing s-expressions.
;;
;; Everything is based on Emacs's own syntax parser (`syntax-ppss',
;; `scan-lists'), so it works in any Lisp mode, and parens in strings,
;; comments and character literals (like Clojure's `\(`) are ignored.
;; Prefix characters, like `#` in Clojure's `#{}` or `@` in `@(f)`, are
;; part of the form after them.
;;
;; Positions are returned as (BEG END) lists. The `esexp-true-...'
;; functions return the whole thing, and the `esexp-...-positions'
;; functions the inner or around part used by the text objects.

(require 'evil)
(require 'paredit)
(require 'utils)

;;§ Finding things

(defun esexp--ppss (&optional pos)
  "Return `syntax-ppss' for POS, without moving point."
  (save-excursion (syntax-ppss pos)))

(defun esexp--prefix-start (pos)
  "Return the start of the prefix characters before POS, or POS."
  (save-excursion
    (goto-char pos)
    (backward-prefix-chars)
    (point)))

(defun esexp--skip-prefix-chars ()
  "Move point forward over prefix characters, like `#` in `#{`."
  (while (and (not (eobp))
              (let ((syntax (car (syntax-after (point)))))
                (or (eq (syntax-class-to-char (logand syntax #xFFFF)) ?')
                    ;; The "p" (prefix) flag.
                    (/= 0 (logand syntax (ash 1 20))))))
    (forward-char)))

(defun esexp--paren-at-point ()
  "Return `open' or `close' if point is on a real paren, else nil."
  (let ((ppss (esexp--ppss)))
    (unless (or (nth 3 ppss) (nth 4 ppss) (nth 5 ppss))
      (pcase (and (char-after) (char-syntax (char-after)))
        (?\( 'open)
        (?\) 'close)))))

(defun esexp--list-start ()
  "Return where the innermost list at point starts, or nil.
Point is inside that list, or on its opening or closing paren, or on the
prefix characters before it."
  (save-excursion
    (esexp--skip-prefix-chars)
    (pcase (esexp--paren-at-point)
      ('open (point))
      ('close (ignore-errors (scan-lists (1+ (point)) -1 0)))
      (_ (nth 1 (esexp--ppss))))))

(defun esexp--list-end (start)
  "Return the end of the list starting at START, or nil if unbalanced."
  (ignore-errors (scan-lists start 1 0)))

(defun esexp--string-start ()
  "Return where the string at point starts, or nil.
Point is inside the string, or on its opening quote."
  (let ((ppss (esexp--ppss)))
    (cond ((nth 3 ppss) (nth 8 ppss))
          ((and (not (nth 4 ppss))
                (not (nth 5 ppss))
                (char-after)
                (eq (char-syntax (char-after)) ?\"))
           (point)))))

(defun esexp--blank-line-p ()
  "Return non-nil if the current line is empty or only whitespace."
  (save-excursion
    (forward-line 0)
    (looking-at-p "[ \t]*$")))

(defun esexp--add-blank-lines (beg end &optional only-if-surrounded)
  "Return (BEG END) extended with the blank lines after, or else before.
BEG and END are at the beginning of lines. With ONLY-IF-SURROUNDED, only
extend if there are blank lines both before and after."
  (let ((after (save-excursion
                 (goto-char end)
                 (while (and (not (eobp)) (esexp--blank-line-p))
                   (forward-line 1))
                 (point)))
        (before (save-excursion
                  (goto-char beg)
                  (while (and (not (bobp))
                              (save-excursion
                                (forward-line -1)
                                (esexp--blank-line-p)))
                    (forward-line -1))
                  (point))))
    (cond ((and only-if-surrounded (or (= after end) (= before beg)))
           (list beg end))
          ((> after end) (list beg after))
          (t (list before end)))))

(defun esexp--add-whitespace (beg end)
  "Return (BEG END) extended with the spaces after, or else before."
  (let ((after (save-excursion
                 (goto-char end)
                 (skip-chars-forward " \t")
                 (point))))
    (if (> after end)
        (list beg after)
      (list (save-excursion
              (goto-char beg)
              (skip-chars-backward " \t")
              (point))
            end))))

;;§ Forms, strings, toplevel forms, elements and comments

(defun esexp-true-form-positions ()
  "Return (BEG END) of the innermost form at point, with prefix chars."
  (when-let* ((start (esexp--list-start))
              (end (esexp--list-end start)))
    (list (esexp--prefix-start start) end)))

(defun esexp-form-positions (around)
  "Return the inner, or with AROUND the whole, form at point."
  (when-let* ((start (esexp--list-start))
              (end (esexp--list-end start)))
    (if around
        (list (esexp--prefix-start start) end)
      (list (1+ start) (1- end)))))

(defun esexp-true-string-positions ()
  "Return (BEG END) of the string at point, with prefix chars."
  (when-let* ((start (esexp--string-start))
              (end (ignore-errors (scan-sexps start 1))))
    (list (esexp--prefix-start start) end)))

(defun esexp-string-positions (around)
  "Return the inner, or with AROUND the whole, string at point."
  (when-let* ((start (esexp--string-start))
              (end (ignore-errors (scan-sexps start 1))))
    (if around
        (list (esexp--prefix-start start) end)
      (list (1+ start) (1- end)))))

(defun esexp-true-toplevel-positions ()
  "Return (BEG END) of the toplevel form at point."
  (when-let* ((inner (esexp--list-start))
              (start (or (car (nth 9 (esexp--ppss inner))) inner))
              (end (esexp--list-end start)))
    (list (esexp--prefix-start start) end)))

(defun esexp-toplevel-positions (around)
  "Return the toplevel form at point.
With AROUND, return whole lines, and the blank lines after it (or else
before)."
  (when-let* ((pos (esexp-true-toplevel-positions)))
    (if (not around)
        pos
      (save-excursion
        (esexp--add-blank-lines
         (progn (goto-char (car pos)) (pos-bol))
         (progn (goto-char (cadr pos)) (forward-line 1) (point)))))))

(defun esexp-true-element-positions ()
  "Return (BEG END) of the element at point.
That's the string or form at point (point on a paren means that form),
or else the symbol, keyword or number at point."
  (save-excursion
    (esexp--skip-prefix-chars)
    (cond ((esexp--string-start)
           (esexp-true-string-positions))
          ((esexp--paren-at-point)
           (esexp-true-form-positions))
          ((when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
             (list (esexp--prefix-start (car bounds)) (cdr bounds)))))))

(defun esexp-element-positions (around)
  "Return the element at point, with AROUND also the spaces after it."
  (when-let* ((pos (esexp-true-element-positions)))
    (if around
        (apply #'esexp--add-whitespace pos)
      pos)))

(defun esexp-comment-positions (around)
  "Return the comment at point.
On lines with only comments, return the block of comment lines; with
AROUND, the whole lines and the blank lines after them, if surrounded by
blank lines. For a comment after code, return the comment; with AROUND,
also the spaces before it."
  (if-let* ((block (ok-comment-block-bounds)))
      (pcase-let ((`(,beg ,end ,prefix) block))
        (if around
            (esexp--add-blank-lines
             beg (save-excursion (goto-char end) (forward-line 1) (point))
             t)
          (list (save-excursion
                  (goto-char beg)
                  (looking-at (concat (regexp-quote prefix) " ?"))
                  (match-end 0))
                end)))
    ;; A comment after code
    (let ((ppss (esexp--ppss (pos-eol))))
      (when (nth 4 ppss)
        (save-excursion
          (goto-char (nth 8 ppss))
          (if around
              (progn (skip-chars-backward " \t")
                     (list (point) (pos-eol)))
            (skip-syntax-forward "<")
            (skip-chars-forward " \t")
            (list (point) (pos-eol))))))))

;;§ Text objects

(defmacro esexp--define-text-objects (key name &optional around-type)
  "Define inner and around text objects for NAME, bound to KEY.
They use `esexp-NAME-positions'. AROUND-TYPE is the type of the around
object, e.g. `line'."
  (let ((positions (intern (format "esexp-%s-positions" name)))
        (inner (intern (format "esexp-inner-%s" name)))
        (around (intern (format "esexp-around-%s" name))))
    `(progn
       (evil-define-text-object ,inner (count &optional beg end type)
         ,(format "Select the inner %s." name)
         :extend-selection t
         (or (,positions nil) (user-error "No %s here" ,name)))
       (evil-define-text-object ,around (count &optional beg end type)
         ,(format "Select the whole %s." name)
         :extend-selection t
         ,@(when around-type (list :type around-type))
         (or (,positions t) (user-error "No %s here" ,name)))
       (define-key evil-inner-text-objects-map ,key #',inner)
       (define-key evil-outer-text-objects-map ,key #',around))))

(esexp--define-text-objects "f" form)
(esexp--define-text-objects "s" string)
(esexp--define-text-objects "c" comment line)
(esexp--define-text-objects "t" toplevel line)
(esexp--define-text-objects "e" element)

;; Doom's text object for the defun at point.
(define-key evil-inner-text-objects-map "d" #'+evil:defun-txtobj)
(define-key evil-outer-text-objects-map "d" #'+evil:defun-txtobj)

;;§ Commands

(defun esexp--form-start-or-error ()
  "Return where the innermost form at point starts, or signal an error."
  (or (esexp--list-start) (user-error "Not in a form")))

(defun esexp-insert-at-head ()
  "Insert at the beginning of the form at point, after the paren."
  (interactive)
  (goto-char (1+ (esexp--form-start-or-error)))
  (evil-insert-state))

(defun esexp-insert-at-end ()
  "Insert at the end of the form at point, before the paren."
  (interactive)
  (goto-char (1- (or (esexp--list-end (esexp--form-start-or-error))
                     (user-error "Unbalanced form"))))
  (evil-insert-state))

(defun esexp-raise-form ()
  "Replace the form around the form at point with the latter."
  (interactive)
  (goto-char (esexp--prefix-start (esexp--form-start-or-error)))
  (paredit-raise-sexp))

(defun esexp-wrap (thing open close where)
  "Wrap THING at point in OPEN and CLOSE, and insert at WHERE.
THING is `form' or `element'. WHERE is `beg' (after OPEN) or `end'
\(before CLOSE)."
  (pcase-let ((`(,beg ,end)
               (or (pcase thing
                     ('form (esexp-true-form-positions))
                     ('element (esexp-true-element-positions)))
                   (user-error "No %s here" thing))))
    (goto-char end)
    (insert close)
    (goto-char beg)
    (insert open)
    (goto-char (if (eq where 'beg)
                   (+ beg (length open))
                 (+ end (length open))))
    (evil-insert-state)))

(defun esexp--transpose (positions-fn arg)
  "Transpose the thing found by POSITIONS-FN with the next ARG things.
Point stays at the same place in the moved thing."
  (pcase-let* ((p (point))
               (`(,_ ,end) (or (funcall positions-fn)
                               (user-error "Nothing to transpose")))
               (from-end (- end p)))
    (goto-char end)
    (condition-case nil
        (progn
          (transpose-sexps arg)
          (backward-char from-end))
      (scan-error (goto-char p)))))

(defun esexp-transpose-sexps (&optional arg)
  "Move the element at point ARG elements forward (or back if negative)."
  (interactive "p")
  (esexp--transpose #'esexp-true-element-positions (or arg 1)))

(defun esexp-transpose-forms (&optional arg)
  "Move the form at point ARG elements forward (or back if negative)."
  (interactive "p")
  (esexp--transpose #'esexp-true-form-positions (or arg 1)))

(defun esexp--slurp-or-barf (fn at-end arg)
  "Call the paredit command FN with ARG on the innermost form at point.
Works from inside strings too. AT-END means call it at the end of the
form (needed for backward slurping and barfing), otherwise just inside
its opening paren. Errors (nothing to slurp or barf) are ignored."
  (save-excursion
    (when-let* ((start (esexp--list-start))
                (end (esexp--list-end start)))
      (goto-char (if at-end (1- end) (1+ start)))
      (ignore-errors (funcall fn arg)))))

(defun esexp-forward-slurp-sexp (&optional arg)
  "Slurp the next element into the form at point."
  (interactive "P")
  (esexp--slurp-or-barf #'paredit-forward-slurp-sexp nil arg))

(defun esexp-forward-barf-sexp (&optional arg)
  "Barf the last element out of the form at point."
  (interactive "P")
  (esexp--slurp-or-barf #'paredit-forward-barf-sexp nil arg))

(defun esexp-backward-slurp-sexp (&optional arg)
  "Slurp the previous element into the form at point."
  (interactive "P")
  (esexp--slurp-or-barf #'paredit-backward-slurp-sexp t arg))

(defun esexp-backward-barf-sexp (&optional arg)
  "Barf the first element out of the form at point."
  (interactive "P")
  (esexp--slurp-or-barf #'paredit-backward-barf-sexp t arg))

(defun esexp--search-paren (forward)
  "Move to the next real paren, or the previous if FORWARD is nil."
  (let ((found nil))
    (save-excursion
      (when (and forward (not (eobp)))
        (forward-char))
      (while (and (not found)
                  (if forward
                      (re-search-forward "\\s(\\|\\s)" nil t)
                    (re-search-backward "\\s(\\|\\s)" nil t)))
        (goto-char (match-beginning 0))
        (when (esexp--paren-at-point)
          (setq found (point)))
        (when forward
          (forward-char))))
    (if found
        (goto-char found)
      (user-error "No more parens"))))

(defun esexp-forward-paren ()
  "Move to the next paren, bracket or brace (not in strings or comments)."
  (interactive)
  (esexp--search-paren t))

(defun esexp-backward-paren ()
  "Move to the previous paren, bracket or brace (not in strings or comments)."
  (interactive)
  (esexp--search-paren nil))

(provide 'esexp)

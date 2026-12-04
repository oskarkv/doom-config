;;; utils.el -*- lexical-binding: t; -*-

;; Small helpers shared by my config and libraries.

(defun file-to-lines (file-path)
  "Return a list of the non-empty lines in the file at FILE-PATH."
  (with-temp-buffer
    (insert-file-contents file-path)
    (split-string (buffer-string) "\n" t)))

(defun ok-property-runs (prop string)
  "Return STRING cut into runs of equal values of text property PROP.
Return a list of (VALUE . RUN) in the order of the runs in STRING. Each
RUN is a longest non-empty substring whose characters all have the
value VALUE for PROP (values compared with `eq'), and concatenating the
RUNs gives STRING. Example:

    (ok-property-runs \='p (concat \"a\" (propertize \"bc\" \='p t) \"d\"))
    => ((nil . \"a\") (t . \"bc\") (nil . \"d\"))"
  (let ((runs nil)
        (start 0)
        (end (length string)))
    (while (< start end)
      (let ((next (next-single-property-change start prop string end)))
        (push (cons (get-text-property start prop string)
                    (substring string start next))
              runs)
        (setq start next)))
    (nreverse runs)))

(defun ok-wait-until (pred seconds)
  "Wait until PRED returns non-nil, or until SECONDS have passed.
Call PRED with no arguments, first at once and then about every 0.05
seconds. In between, let Emacs run processes, timers and redisplay (with
`sit-for'), so that what PRED checks can change. Return the last value
PRED returned."
  (let ((deadline (+ (float-time) seconds))
        (result nil))
    (while (and (not (setq result (funcall pred)))
                (< (float-time) deadline))
      (sit-for 0.05))
    result))

;;§ Comments

(defun ok-heading-line-p ()
  "Return non-nil if the current line is an outline heading.
Only when `outline-minor-mode' is on, e.g. `;;§ Heading` comments."
  (and (bound-and-true-p outline-minor-mode)
       (save-excursion
         (forward-line 0)
         (looking-at-p outline-regexp))))

(defun ok-comment-line-prefix ()
  "Return the comment prefix of the current line, or nil.
The prefix is the indentation and the comment characters, e.g. `  ;;`,
of a line that only contains a comment (and isn't a heading)."
  (when-let* ((chars (and comment-start (string-trim comment-start)))
              (_ (not (string-empty-p chars))))
    (save-excursion
      (forward-line 0)
      (when (and (looking-at (concat "[ \t]*\\(?:" (regexp-quote chars)
                                     "\\)+"))
                 (not (ok-heading-line-p)))
        (let ((prefix (match-string-no-properties 0)))
          ;; Make sure the characters really start a comment (and aren't
          ;; e.g. in a string).
          (when (nth 4 (syntax-ppss (match-end 0)))
            prefix))))))

(defun ok-comment-block-bounds ()
  "Return (BEG END PREFIX) for the comment lines around point, or nil.
The block is the lines around point that only contain a comment with the
same PREFIX (see `ok-comment-line-prefix'). BEG is the beginning of the
first line, and END the end of the last."
  (when-let* ((prefix (ok-comment-line-prefix)))
    (let ((beg (pos-bol))
          (end (pos-eol)))
      (save-excursion
        (while (and (= 0 (forward-line -1))
                    (equal (ok-comment-line-prefix) prefix))
          (setq beg (point))))
      (save-excursion
        (while (and (= 0 (forward-line 1))
                    (equal (ok-comment-line-prefix) prefix))
          (setq end (pos-eol))))
      (list beg end prefix))))

;;§ Keys

(defun ok-conditional-key (pred def &optional fallback)
  "Return a key definition that runs DEF when PRED returns non-nil.
PRED is called with no arguments each time the key is looked up. When
it returns nil, the key runs FALLBACK instead, or, if FALLBACK is nil,
whatever the next keymap that binds the key binds it to."
  `(menu-item "" ,def
              :filter ,(lambda (cmd) (if (funcall pred) cmd fallback))))

(provide 'utils)

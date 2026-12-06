;;; config/org.el -*- lexical-binding: t; -*-

;; Org: editing, keybindings, and export to LaTeX/PDF.

;;§ Settings

;;§§ General

;; Must be set before org loads.
(setq org-directory "~/org/")

(after! org
  (setq org-clock-clocked-in-display nil
        org-M-RET-may-split-line nil
        org-export-with-smart-quotes nil
        org-export-with-sub-superscripts nil
        org-enforce-todo-dependencies nil
        org-enforce-todo-checkbox-dependencies nil
        org-fontify-done-headline nil
        org-todo-keywords
        '((sequence "TODO(t)" "INPR(p)" "WAIT(w)" "|" "DONE(d)"))
        org-todo-keyword-faces
        '(("TODO" . "#f00") ("INPR" . "#f7a")
          ("WAIT" . "#5af") ("DONE" . "#0f0"))))

(defun ok-org-mode-setup-h ()
  "Set up an org buffer."
  ;; Only blank lines separate paragraphs (not list items etc.).
  (setq-local paragraph-separate "[ \t\f]*$"
              paragraph-start "\f\\|[ \t]*$")
  ;; Don't break lines inside short ~code~ or =verbatim= when filling.
  ;; Added to org's own predicates (no accidental \\ line breaks etc.).
  (add-hook 'fill-nobreak-predicate #'ok-org-in-short-code-p nil t)
  (setq-local evil-auto-indent nil)
  (display-fill-column-indicator-mode -1)
  ;; `global-visual-line-mode' isn't enough for org, apparently.
  (visual-line-mode +1))

(add-hook 'org-mode-hook #'ok-org-mode-setup-h)

(add-hook 'org-capture-mode-hook #'evil-insert-state)

;; `org-cycle' on a heading cycles through 3 states (folded, children, all), not
;; just the current subtree's 2.
(after! evil-org
  (remove-hook 'org-tab-first-hook #'+org-cycle-only-current-subtree-h))

;; Let C-i be my own binding (see `ok-move-TAB-to-tab' in config.el).
(after! org (ok-move-TAB-to-tab org-mode-map))
(after! evil-org (ok-move-TAB-to-tab evil-org-mode-map))

;;§§ Markup

(defvar ok-org-emphasis-max-newlines 10
  "The most newlines inside *bold*, ~code~ etc. that is still fontified.
Larger values are slower in text with many lone markers, like `~/'
paths: each one makes org look this many lines ahead for its end.")

(after! org
  ;; Controls how *bold*, ~code~ etc. are recognized. The last element is
  ;; the maximum number of newlines inside such markup (default 1).
  (setq org-emphasis-regexp-components
        (list "-[:space:]¡¿('\"{"
              "-[:space:].,:!?;'\")}\\["
              "[:space:]"
              "."
              ok-org-emphasis-max-newlines))
  (org-set-emph-re 'org-emphasis-regexp-components
                   org-emphasis-regexp-components))

;; Check after upgrading: this depends on `org-fontify-extend-region'
;; (org's `font-lock-extend-after-change-region-function') returning
;; (BEG . END). Check that typing the closing ~ of a ~code~ span over
;; several lines still colours the whole span.
(defun ok-org-fontify-whole-markup-a (region)
  "Extend REGION by `ok-org-emphasis-max-newlines' lines each way.
REGION is a (BEG . END) cons.

Advice for `org-fontify-extend-region', which decides what to refontify
after a change. Without this, only the changed lines are refontified,
so markup over several lines loses its face, or never gets it: typing
the closing ~ of a ~code~ span that starts two lines up refontifies
only the line with the ~, where org can't see the opening one."
  (save-excursion
    (cons (progn (goto-char (car region))
                 (forward-line (- ok-org-emphasis-max-newlines))
                 (point))
          (progn (goto-char (cdr region))
                 (forward-line ok-org-emphasis-max-newlines)
                 (point)))))

(advice-add 'org-fontify-extend-region
            :filter-return #'ok-org-fontify-whole-markup-a)

;; Check after upgrading: this depends on `org-do-emphasis-faces'
;; fontifying one span per call and leaving point after the span's
;; opening marker. Check that =""=. =a= gets two verbatim spans and that
;; the =a= in *=a= b* gets the verbatim face.
(defun ok-org-fontify-span-contents-a (fontify limit)
  "Call FONTIFY with LIMIT, then fontify the span's contents and skip it.
Return what FONTIFY returns.

Advice for `org-do-emphasis-faces', which fontifies one span per call
and leaves point after the span's opening marker, where the next call
searches from. That causes two problems, which the parser doesn't have:

- Markup at the very start or end of a span's contents, as in *=a= b*
  or *a =b=*, is not fontified, since a marker must come after a space
  or other allowed character, or a line start, and before a space or
  punctuation, or a line end. `*' is none of those.
- If the span ends with a character that org allows before an opening
  marker, such as the \" in =\"\"=, the closing marker is taken as an
  opening one, and in =\"\"=. =a= everything from there to the last =
  gets the verbatim face.

So fontify all markup in the contents of *bold*, /italic/ etc. with the
buffer narrowed to the contents, where line starts and ends match at
the contents' edges, as when the parser parses them. Then move past the
closing marker. =Verbatim= and ~code~ contain no markup, so they are
only skipped."
  (let ((found (funcall fontify limit)))
    (when found
      (save-match-data
        (let* ((verbatim? (memq (char-before) '(?= ?~)))
               (bounds (save-excursion
                         ;; Back to the character before the marker,
                         ;; where org's emphasis regexps start matching.
                         (backward-char)
                         (unless (bolp) (backward-char))
                         (and (looking-at (if verbatim?
                                              org-verbatim-re
                                            org-emph-re))
                              (list (match-beginning 4)
                                    (match-end 4)
                                    (match-end 2))))))
          (when bounds
            (pcase-let ((`(,beg ,end ,span-end) bounds))
              (unless verbatim?
                (save-restriction
                  (narrow-to-region beg end)
                  (goto-char beg)
                  (while (org-do-emphasis-faces end))))
              (goto-char span-end))))))
    found))

(advice-add 'org-do-emphasis-faces :around #'ok-org-fontify-span-contents-a)

(defvar ok-org-unbreakable-code-length 20
  "Fill never breaks ~code~ or =verbatim= text up to this many characters.
Longer code is broken like other text.")

(defun ok-org-in-short-code-p ()
  "Return non-nil if a line break at point would split short code.
For `fill-nobreak-predicate'. Short code is ~code~ or =verbatim= text of
at most `ok-org-unbreakable-code-length' characters.

Fill calls this with point at the start of what would become the next
line, so look at the space before point, which becomes the line break.
Parse without org's cache, which fill's changes may have made stale."
  (and (> (point) (point-min))
       (let* ((pos (1- (point)))
              (object (save-excursion
                        (goto-char pos)
                        (let ((org-element-use-cache nil))
                          (org-element-context)))))
         (and (memq (org-element-type object) '(code verbatim))
              ;; Inside the markers, not in the blanks after the object.
              (< (org-element-begin object) pos)
              (< pos (- (org-element-end object)
                        (org-element-post-blank object)))
              (<= (length (org-element-property :value object))
                  ok-org-unbreakable-code-length)))))

;;§§ Link descriptions

;; When inserting a link, suggest a description: the site's name for web
;; links, and the file's name for file links.

(defun ok-site-name (host)
  "Return the name part of HOST, e.g. \"example\" for www.example.com.
For hosts like bbc.co.uk, skip the second-level domain (\"co\")."
  (let ((labels (reverse (split-string host "\\." t))))
    (if (and (nth 2 labels)
             (= (length (nth 0 labels)) 2)
             (member (nth 1 labels) '("co" "com" "org" "net" "ac" "gov" "edu")))
        (nth 2 labels)
      (or (nth 1 labels) (nth 0 labels)))))

(defun ok-make-link-description (link desc)
  "Return a description for LINK, or DESC if there already is one.
DESC is org's own suggestion, e.g. the selected text. For web links,
return the site's name, e.g. \"example\" for https://www.example.com/foo,
and for file links the file's name."
  (require 'url-parse)
  (cond ((and desc (not (string-empty-p desc))) desc)
        ((string-match-p "\\`https?://" link)
         (when-let* ((host (url-host (url-generic-parse-url link))))
           (ok-site-name host)))
        ;; file:~/notes/todo.org::*Heading, or just a path
        ((or (string-prefix-p "file:" link)
             (not (string-match-p "\\`[a-z]+:" link)))
         (file-name-nondirectory
          (car (split-string (string-remove-prefix "file:" link) "::"))))))

(setq org-link-make-description-function #'ok-make-link-description)

;;§ Cleaning up a buffer

;; Only paragraph elements are filled: `org-fill-paragraph' with point on
;; a source block fills the code in the block's language mode.
(defun ok-org-fill-paragraphs ()
  "Fill every paragraph element in the buffer.
This includes paragraphs in list items and quote blocks. Source blocks,
example blocks, tables etc. contain no paragraph elements, so they are
not changed."
  (let ((starts (org-element-map (org-element-parse-buffer 'element)
                    'paragraph
                  #'org-element-post-affiliated)))
    ;; Last first, so filling doesn't move the paragraphs still to fill.
    (dolist (start (reverse starts))
      (goto-char start)
      (org-fill-paragraph))))

(defun ok-org-chunks (node)
  "Return the chunks of the org element NODE, in buffer order.
A chunk is a list (ELEMENT BEG END): ELEMENT is an org element, BEG the
start of the chunk's first line and END the start of the line after its
last non-blank line, so a chunk has no trailing blank lines.

A headline gives a chunk for its heading line only, with the headline as
ELEMENT, followed by the chunks of its contents. `org-data' and
`section' give the chunks of their contents. Any other element gives one
chunk for the whole element, so a plain list, with all its items, is one
chunk."
  (pcase (org-element-type node)
    ((or 'org-data 'section)
     (mapcan #'ok-org-chunks (org-element-contents node)))
    ('headline
     (let ((beg (org-element-begin node)))
       (cons (list node beg (save-excursion (goto-char beg) (pos-bol 2)))
             (mapcan #'ok-org-chunks (org-element-contents node)))))
    (_
     (list (list node
                 (org-element-begin node)
                 (save-excursion
                   (goto-char (org-element-end node))
                   (skip-chars-backward " \t\n")
                   (pos-bol 2)))))))

(defun ok-org-logbook-p (element)
  "Return non-nil if the org ELEMENT is a clock line or a LOGBOOK drawer.
Compare the drawer's name case-insensitively."
  (pcase (org-element-type element)
    ('clock t)
    ('drawer (string-equal-ignore-case
              (org-element-property :drawer-name element)
              "LOGBOOK"))))

(defun ok-org-heading-metadata-p (element)
  "Return non-nil if the org ELEMENT is part of a heading's metadata.
That is, if it is a headline, planning line (SCHEDULED: etc.), property
drawer, or an element that `ok-org-logbook-p' accepts."
  (or (memq (org-element-type element) '(headline planning property-drawer))
      (ok-org-logbook-p element)))

(defun ok-org-blank-lines-between (element1 element2)
  "Return how many blank lines should separate two org elements.
ELEMENT1 is the first element and ELEMENT2 the one after it. Return 0
when:

- ELEMENT2 is a planning line or property drawer, which org recognizes
  only directly under their heading.
- `ok-org-heading-metadata-p' accepts ELEMENT1, and `ok-org-logbook-p'
  accepts ELEMENT2. This keeps a heading's metadata together.
- Both elements have the same type, and it is `keyword', `clock',
  `diary-sexp' or `babel-call'. These are one line each, so a run of
  them, like #+title and #+author, stays together.

Otherwise return 1."
  (let ((type1 (org-element-type element1))
        (type2 (org-element-type element2)))
    (if (or (memq type2 '(planning property-drawer))
            (and (ok-org-heading-metadata-p element1)
                 (ok-org-logbook-p element2))
            (and (eq type1 type2)
                 (memq type1 '(keyword clock diary-sexp babel-call))))
        0
      1)))

(defun ok-replace-blank-region (beg end string)
  "Replace the text between BEG and END with STRING, if it is blank.
Blank means only spaces, tabs and newlines. Do nothing if the text is
not blank or already equals STRING."
  (let ((text (buffer-substring-no-properties beg end)))
    (when (and (string-match-p "\\`[ \t\n]*\\'" text)
               (not (equal text string)))
      (delete-region beg end)
      (goto-char beg)
      (insert string))))

(defun ok-org-fix-blank-lines ()
  "Separate the org elements in the buffer by exactly one blank line.
Also remove blank lines at the start and end of the buffer. See
`ok-org-chunks' for what counts as an element (a list is one element,
so blank lines between its items are kept), and
`ok-org-blank-lines-between' for the exceptions."
  (let ((chunks (ok-org-chunks (org-element-parse-buffer 'element))))
    (when chunks
      (ok-replace-blank-region (nth 2 (car (last chunks))) (point-max) "")
      ;; Last gap first, so changing a gap doesn't move the ones still to
      ;; change.
      (cl-loop for (next prev) on (reverse chunks)
               while prev
               do (ok-replace-blank-region
                   (nth 2 prev)
                   (nth 1 next)
                   (make-string
                    (ok-org-blank-lines-between (car prev) (car next))
                    ?\n)))
      (ok-replace-blank-region (point-min) (nth 1 (car chunks)) ""))))

(defun ok-org-clean-buffer ()
  "Fill all paragraphs and put one blank line between elements.
See `ok-org-fill-paragraphs' and `ok-org-fix-blank-lines'."
  (interactive)
  ;; Org's element cache can get out of sync with many scattered edits,
  ;; and then warns on later edits, like undoing these. So keep the cache
  ;; out of the edits and rebuild it afterwards.
  (org-element-with-disabled-cache
    (save-excursion
      (ok-org-fill-paragraphs)
      (ok-org-fix-blank-lines)))
  (org-element-cache-reset))

;;§ Wrapping lines in blocks

(defun ok-org-wrap-in-block (beg end type)
  "Insert #+BEGIN_TYPE at BEG and #+END_TYPE at END."
  (goto-char end)
  (insert "#+END_" type)
  (goto-char beg)
  (insert "#+BEGIN_" type "\n"))

(evil-define-operator ok-org-quote-block (beg end)
  "Wrap the lines in a quote block."
  :type line
  :repeat nil
  :move-point nil
  (ok-org-wrap-in-block beg end "QUOTE"))

(evil-define-operator ok-org-src-block (beg end)
  "Wrap the lines in a source block."
  :type line
  :repeat nil
  :move-point nil
  (ok-org-wrap-in-block beg end "SRC"))

;;§ Keybindings

(defun ok-org-set-custom-id (id)
  "Set the CUSTOM_ID property of the current heading to ID."
  (interactive "sCustom ID: ")
  (org-set-property "CUSTOM_ID" id))

(defun ok-org-insert-file-link ()
  "Insert a link to a file (like `org-insert-link' with a prefix
argument)."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'org-insert-link)))

(map! :after org
      :map org-mode-map
      ;; Moving between headings
      :m "M-r" 'outline-next-visible-heading
      :m "M-w" 'outline-previous-visible-heading
      :m "M-s" 'org-forward-heading-same-level
      :m "M-a" 'org-backward-heading-same-level
      :m "M-q" (cmd! (ignore-errors (outline-up-heading 1)))
      ;; Moving and promoting/demoting subtrees (n/e/u/i = left/down/up/
      ;; right).
      :n "C-M-n" 'org-shiftmetaleft
      :n "C-M-i" 'org-shiftmetaright
      :n "C-M-u" 'org-shiftmetaup
      :n "C-M-e" 'org-shiftmetadown
      :n "M-n" 'org-metaleft
      :n "M-i" 'org-metaright
      :n "M-u" 'org-metaup
      :n "M-e" 'org-metadown
      :n "C-n" 'org-shiftleft
      :n "C-i" 'org-shiftright
      :i [tab] 'org-cycle
      :prefix "SPC"
      :n "<tab>" (cmd! (org-cycle '(64)))
      ;; Inserting headings
      :n "v" (cmd! (org-insert-todo-heading-respect-content)
                   (evil-append 1))
      :n "b" (cmd! (org-insert-heading-respect-content) (evil-append 1))
      :n "p" (cmd! (org-insert-todo-heading '(4)) (evil-append 1))
      :n "g" (cmd! (org-insert-heading) (evil-append 1))
      :n "t" (cmd! (org-insert-todo-subheading '(4)) (evil-append 1))
      :n "d" (cmd! (org-insert-subheading nil) (evil-append 1))
      ;; Other
      :n "n" 'org-narrow-to-subtree
      :n "w" 'widen
      :n "a" 'org-sparse-tree
      :n "m" 'org-refile
      :n "f" 'org-fill-paragraph
      :n "F" 'ok-org-clean-buffer
      :n "o" 'org-open-at-point
      :n "l" 'ok-org-insert-file-link
      :n "u" 'org-insert-link
      :n "e" 'org-edit-special
      :n "i" 'ok-org-set-custom-id
      :map org-src-mode-map
      :n "ce" 'org-edit-src-exit
      :n "cc" 'org-edit-src-abort)

(map! :after evil-org
      :map evil-org-mode-map
      :i "C-h" nil
      :i "<return>" 'newline-and-indent
      :nv "TAB" nil
      ;; Text objects under l instead of i (i is "right").
      :vo "ie" nil
      :vo "iE" nil
      :vo "ir" nil
      :vo "iR" nil
      :vo "i" nil
      :vo "le" #'evil-org-inner-object
      :vo "lE" #'evil-org-inner-element
      :vo "lr" #'evil-org-inner-greater-element
      :vo "lR" #'evil-org-inner-subtree
      :prefix "SPC"
      :nvm "q" 'ok-org-quote-block
      :nvm "s" 'ok-org-src-block)

;;§ Export

(setq org-odt-preferred-output-format "docx")

(after! ox-latex
  ;; =verbatim= becomes \textverb{...}, which ~/fixtex.clj turns into
  ;; \verb|...| (with a delimiter that doesn't occur in the text).
  (setf (alist-get 'verbatim org-latex-text-markup-alist) "\\textverb{%s}")

  ;; Syntax-highlight source blocks with the Emacs theme's colours.
  (setq org-latex-src-block-backend 'engraved)

  ;; Post-process the .tex file with ~/fixtex.clj before compiling.
  (setq org-latex-pdf-process
        `("bb /home/oskar/fixtex.clj %f"
          ,(concat "latexmk -f -pdf -%latex -shell-escape"
                   " -interaction=nonstopmode -output-directory=%o %f")))

  ;; Same as the default packages, but with coloured links.
  (setq org-latex-default-packages-alist
        '(("AUTO" "inputenc" t ("pdflatex"))
          ("T1" "fontenc" t ("pdflatex"))
          ("" "graphicx" t)
          ("" "longtable" nil)
          ("" "wrapfig" nil)
          ("" "rotating" nil)
          ("normalem" "ulem" t)
          ("" "amsmath" t)
          ("" "amssymb" t)
          ("" "capt-of" nil)
          ("colorlinks=true" "hyperref" nil)))

  ;; An article with blank lines between paragraphs instead of indents.
  (add-to-list 'org-latex-classes
               `("myclass"
                 ,(concat "\\documentclass[11pt]{article}\n"
                          "\\addtolength{\\parskip}{\\baselineskip}\n"
                          "\\setlength{\\parindent}{0 em}")
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))
  (setq org-latex-default-class "myclass"))

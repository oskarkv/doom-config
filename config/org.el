;;; config/org.el -*- lexical-binding: t; -*-

;; Org: editing, keybindings, and export to LaTeX/PDF.

;; Must be set before org loads.
(setq org-directory "~/org/")

;;§ Settings

(defvar ok-org-emphasis-max-newlines 10
  "The most newlines inside *bold*, ~code~ etc. that is still fontified.
Larger values are slower in text with many lone markers, like `~/'
paths: each one makes org look this many lines ahead for its end.")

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
        '(("TODO" . "#f00") ("INPR" . "#fff")
          ("WAIT" . "#33f") ("DONE" . "#0f0")))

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

;;§§ Markup over several lines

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

;; TAB on a heading cycles through 3 states (folded, children, all), not
;; just the current subtree's 2.
(after! evil-org
  (remove-hook 'org-tab-first-hook #'+org-cycle-only-current-subtree-h))

;; Let C-i be my own binding (see `ok-move-TAB-to-tab' in config.el).
(after! org (ok-move-TAB-to-tab org-mode-map))
(after! evil-org (ok-move-TAB-to-tab evil-org-mode-map))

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

(defun ok-org-fill-region (start end)
  "Fill every paragraph between START and END."
  (save-restriction
    (narrow-to-region start end)
    (goto-char (point-min))
    (while (not (eobp))
      (ignore-errors (org-fill-paragraph nil))
      (org-forward-paragraph))))

(defun ok-org-fill-buffer-excluding-code-blocks ()
  "Fill the buffer, except source blocks."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (let ((start (point)))
      (while (re-search-forward "^#\\+BEGIN_SRC" nil t)
        (ok-org-fill-region start (line-beginning-position))
        (when (re-search-forward "^#\\+END_SRC" nil t)
          (setq start (line-beginning-position 2))))
      (ok-org-fill-region start (point-max)))))

(defun ok-org-fix-blank-lines ()
  "Put exactly one blank line around headings and source blocks."
  (interactive)
  (goto-char (point-min))
  (while (re-search-forward "^\\*+\\s-" nil t)
    (goto-char (match-beginning 0))
    (insert "\n")
    (forward-char)
    (goto-char (1+ (pos-eol)))
    (insert "\n"))
  (goto-char (point-min))
  (while (re-search-forward "#\\+BEGIN_SRC" nil t)
    (goto-char (match-beginning 0))
    (beginning-of-line)
    (backward-char)
    (insert "\n")
    (re-search-forward "#\\+END_SRC" nil t)
    (forward-char)
    (insert "\n"))
  (replace-regexp-in-region "\n\n\n+" "\n\n" (point-min))
  (goto-char (point-min))
  (while (looking-at-p "$")
    (kill-whole-line)))

(defun ok-org-clean-buffer ()
  "Fill all paragraphs and normalize blank lines."
  (interactive)
  (save-excursion
    (ok-org-fill-buffer-excluding-code-blocks)
    (ok-org-fix-blank-lines)))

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
  "Insert a link to a file (like `org-insert-link' with C-u)."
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

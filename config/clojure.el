;;; config/clojure.el -*- lexical-binding: t; -*-

;; Clojure: clojure-mode, font lock, indentation, docstrings, CIDER,
;; clj-refactor and Portal.

;;§ clojure-mode

(defun ok-clojure-mode-setup-h ()
  "Set up a Clojure buffer."
  ;; Fill comments and docstrings to the docstring fill column.
  (setq-local ok-markdown-fill-column clojure-docstring-fill-column)
  ;; Stop electric-indent from removing indentation I add by hand, e.g.
  ;; leading spaces in docstrings.
  (setq electric-indent-inhibit t))

(add-hook 'clojure-mode-hook #'ok-clojure-mode-setup-h)

(after! clojure-mode
  (setq clojure-indent-style :always-align
        clojure-docstring-fill-column 72)
  (setq-default clojure-docstring-fill-prefix-width 3)

  ;; Which argument is the docstring in my def-like macros.
  (dolist (sym '(defconst def- defmacro- defmacro! defnc defnc-))
    (put sym 'clojure-doc-string-elt 2))

  ;; Indentation of my own macros (and some core ones I want indented
  ;; differently). See `clojure-indent-function' for the spec format.
  (dolist (spec '((match 1)
                  (-> 1)
                  (->$ 1)
                  (->> 1)
                  (->>$ 1)
                  (+>$ 1)
                  (+>>$ 1)
                  (add-event-handler 3)
                  (add-shutdown-hook 0)
                  (add-signal-hook 1)
                  (are 0)
                  (as-> 1)
                  (call-update-fns 2)
                  (call-update-fns* 2)
                  (cond* 0)
                  (cond->$ 1)
                  (cond->>$ 1)
                  (condf->$ 1)
                  (condf->>$ 1)
                  (condf->$1 1)
                  (condf->>$1 1)
                  (condf 1)
                  (condp* 2)
                  (defs 0)
                  (deftype- (2 nil nil (:defn)))
                  (defnav (:defn nil nil :defn))
                  (do-every-ms 2)
                  (do1 0)
                  (docstring-fix 0)
                  (dosync 0)
                  (dotimes* 1)
                  (error-printing-future :defn)
                  (event-handler 1)
                  (fx-run-later 0)
                  (if-lets 1)
                  (ignore-exception 0)
                  (macrolet (1 (:defn)))
                  (templatelet (1 (:defn)))
                  (templatelet-rm-nils (1 (:defn)))
                  (once-only 1)
                  (recursive-path 2)
                  (some-> :defn)
                  (some->> :defn)
                  (start-new-thread 1)
                  (symbol-macrolet 1)
                  (take-at-least-ms 1)
                  (try :defn)
                  (unqualify-syms 1)
                  (when-lets 1)
                  (when-run-as-script 0)
                  (while-let 1)
                  (with-gensyms 1)))
    (put-clojure-indent (car spec) (cadr spec))))

;;§§ Font lock

;; My rules are added around clojure-mode's own. Font lock applies rules
;; in order, and text that one rule has highlighted is left alone by the
;; later ones, so the rules that come first win.

(defface clojure-quote-face '((t (:foreground "#ff0088")))
  "Face for the quote characters ~ @ ' ` and #.")

(defface clojure-number-face '((t (:foreground "#d419ff")))
  "Face for numbers, and for true, false and nil.")

(defface clojure-dollar-face '((t (:foreground "#EFBF04")))
  "Face for symbols starting with $.")

(defun ok-clojure-def-rule (def-regexp face)
  "Return a font lock rule for `(def name ...)`-like forms.
DEF-REGEXP matches the def symbol, which gets the keyword face. The name
after it (possibly after type hints or metadata) gets FACE."
  `(,(concat "(\\(\\(?:" clojure--sym-regexp "/\\)?" def-regexp "\\)\\>"
             "[ \r\n\t]*"
             "\\(?:#?^\\(?:{[^}]*}\\|\\sw+\\)[ \r\n\t]*\\)*"
             "\\(" clojure--sym-regexp "\\)?")
    (1 font-lock-keyword-face)
    (2 ,face nil t)))

;; Check after upgrading: this recognizes two clojure-mode font lock
;; rules by their shape. If they change, the removal silently stops
;; (`let-foo` becomes a keyword again, `str/` gets the type face).
(defun ok-clojure-unwanted-font-lock-rule-p (rule)
  "Return non-nil for the clojure-mode font lock RULEs I don't want.
One makes any `let-...`, `when-...` or `while-...` symbol a keyword. The
other gives the alias in `str/join` the type face; without it, CIDER
highlights all of `str/join` as a function."
  (pcase rule
    (`(,(and (pred stringp) regexp) 0 font-lock-keyword-face)
     (string-match-p regexp "when-something"))
    (`(,_ (1 font-lock-type-face) (2 nil) (3 nil)) t)))

(after! clojure-mode
  (setq clojure-font-lock-keywords
        (append
         ;; Before clojure-mode's rules, so these win.
         `(;; Symbols starting with $
           (,(rx (or line-start (any " \t\r\n(,[{"))
                 (group "$" (* (or (syntax word) (syntax symbol)))))
            (1 'clojure-dollar-face))
           ;; Definitions of variables, types and functions. Any def-form
           ;; not listed is taken to define a function.
           ,(ok-clojure-def-rule
             (regexp-opt '("def" "def-" "defconst" "defonce" "defs"))
             'font-lock-variable-name-face)
           ,(ok-clojure-def-rule
             (regexp-opt '("defstruct" "deftype" "deftype-" "defprotocol"
                           "defrecord"))
             'font-lock-type-face)
           ,(ok-clojure-def-rule "def[^ \r\n\t]*"
                                 'font-lock-function-name-face)
           (,(rx symbol-start (or "true" "false" "nil") symbol-end)
            0 'clojure-number-face))
         (seq-remove #'ok-clojure-unwanted-font-lock-rule-p
                     clojure-font-lock-keywords)
         ;; After clojure-mode's rules, so these only apply to text nothing
         ;; else has highlighted (e.g. not to the 1 in the character \1).
         `((,(rx symbol-start (? (any "+-")) digit (*? any) symbol-end)
            0 'clojure-number-face)
           ("[~@'`#]" 0 'clojure-quote-face)))))

;;§§ Docstring indentation

(defun ok-clojure-indent-docstring-line ()
  "Indent a docstring line to line up with the text after the quote.
Return non-nil if the line is in a docstring. Used as `:before-until'
advice, so `clojure-indent-line' only runs for other lines. (By default
it indents docstrings by `clojure-docstring-fill-prefix-width' spaces,
regardless of where the docstring is.)"
  (when-let* ((start (save-excursion
                       (forward-line 0)
                       (and (clojure-in-docstring-p)
                            (nth 8 (syntax-ppss))))))
    (let ((column (save-excursion
                    (goto-char start)
                    (1+ (current-column)))))
      (if (<= (current-column) (current-indentation))
          (indent-line-to column)
        (save-excursion (indent-line-to column))))
    t))

(advice-add 'clojure-indent-line :before-until
            #'ok-clojure-indent-docstring-line)

;;§§ Unwinding threading macros

;; `clojure-unwind' only knows -> and ->>, and its regexps are
;; hard-coded. This is a copy that also handles my ->$, ->>$, +>$ and
;; +>>$. The only changes are `[-+]>` instead of `->` in the regexps, and
;; an optional `$` after the arrow.
;;
;; Check after upgrading: compare with the new `clojure-unwind'.
(defun ok-clojure-unwind (&optional n)
  "Unwind thread at point or above point by N levels.
Like `clojure-unwind', but also for ->$, ->>$, +>$ and +>>$.
With universal argument \\[universal-argument], fully unwind thread."
  (interactive "P")
  (setq n (cond ((equal n '(4)) 999)
                (n) (1)))
  (save-excursion
    (let ((limit (save-excursion
                   (beginning-of-defun-raw)
                   (point))))
      (ignore-errors
        (when (looking-at "(")
          (forward-char 1)
          (forward-sexp 1)))
      (while (> n 0)
        (search-backward-regexp "([^-]*[-+]>" limit)
        (if (clojure--nothing-more-to-unwind)
            (progn (clojure--pop-out-of-threading)
                   (clojure--fix-sexp-whitespace)
                   ;; Break out of the loop.
                   (setq n 0))
          (down-list)
          (cond
           ((looking-at "[^-]*[-+]>\\$?\\_>") (clojure--unwind-first))
           ((looking-at "[^-]*[-+]>>\\$?\\_>") (clojure--unwind-last)))
          (clojure--fix-sexp-whitespace 'move-out)
          (setq n (1- n)))))))

(advice-add 'clojure-unwind :override #'ok-clojure-unwind)

;;§ CIDER

(after! cider
  (set-popup-rules!
    '(("^\\*cider-error*" :ignore t)
      ("^\\*cider-repl" :ignore t)
      ("^\\*cider-repl-history" :vslot 2 :ttl nil)))
  (setq-default cider-repl-result-prefix ""
                cider-font-lock-reader-conditionals nil
                cider-print-fn 'fipp
                cider-repl-use-pretty-printing t
                cider-font-lock-dynamically t
                cider-prompt-for-symbol nil))

;; Make `cider-find-var' a jump, so that jumping back returns from it.
(evil-add-command-properties #'cider-find-var :jump t)

(add-hook 'cider-inspector-mode-hook #'evil-emacs-state)
(add-hook 'cider-repl-mode-hook #'rainbow-delimiters-mode)

;; Babashka reports a version with a "sci" suffix, which `version-to-list'
;; rejects, so CIDER fails to connect to it. This makes "sci" a pre-release
;; suffix, like "alpha" and "beta".
;;
;; Check after upgrading: try `cider-jack-in' in a Babashka project without
;; this. If it works, this is no longer needed.
(add-to-list 'version-regexp-alist '("^[-._+ ]?sci$" . -4))

;; CIDER picks the REPL to jack in from build files such as bb.edn, and
;; ignores shebang lines. Without a build file it uses
;; `cider-jack-in-default', so setting that makes Babashka scripts outside
;; of projects get a Babashka REPL.
(defun ok-cider-babashka-for-bb-scripts-h ()
  "Make `cider-jack-in' start Babashka if the buffer has a bb shebang.
Sets `cider-jack-in-default' to `babashka' in the buffer if its first
line starts with #! and has the word bb, as in #!/usr/bin/env bb."
  (when (save-excursion
          (goto-char (point-min))
          (looking-at "#!.*\\_<bb\\_>"))
    (setq-local cider-jack-in-default 'babashka)))

(add-hook 'clojure-mode-hook #'ok-cider-babashka-for-bb-scripts-h)

;; CIDER's dynamic font lock doesn't highlight locals as functions, and it
;; finds the locals of `(def v (f x))` as if `(f x)` were an arglist. So
;; `f` is taken for a local, and isn't highlighted as a function.
;;
;; Check after upgrading: this advises CIDER's private
;; `cider--read-locals-from-arglist'. Check that it still exists, and
;; whether CIDER has fixed the problem.
(defun ok-cider-no-locals-in-def-a (fn &rest args)
  "Call FN with ARGS, except right after `(def` or `(defconst`."
  (unless (looking-back "(\\(?:def\\|defconst\\)" (pos-bol))
    (apply fn args)))

(advice-add 'cider--read-locals-from-arglist :around
            #'ok-cider-no-locals-in-def-a)

;; My docstring lines line up with the text after the opening quote. The
;; doc buffer indents the docstring's first line by two spaces, so the
;; other lines end up one space further in. Remove that space.
;;
;; Check after upgrading: this depends on `cider-docview-render-info'
;; taking the arguments (BUFFER INFO ...).
(defun ok-cider-docview-dedent-a (args)
  "Dedent the docstring in ARGS, the args of `cider-docview-render-info'."
  (pcase-let ((`(,buffer ,info . ,rest) args))
    (when-let* ((doc (nrepl-dict-get info "doc")))
      (setq info (nrepl-dict-put (copy-sequence info) "doc"
                                 (replace-regexp-in-string "\n " "\n" doc))))
    `(,buffer ,info ,@rest)))

(advice-add 'cider-docview-render-info :filter-args
            #'ok-cider-docview-dedent-a)

(defun ok-cider-quit ()
  "Quit CIDER by killing all REPL buffers (and thus their processes)."
  (interactive)
  (let ((kill-buffer-query-functions nil))
    (kill-matching-buffers ".*cider-repl.*" nil t)))

(defun ok-cider-restart-and-run ()
  "Restart the REPL, load the current buffer and switch to the REPL.
The REPL's namespace is set to the buffer's namespace."
  (interactive)
  (let ((code-buffer (current-buffer))
        (ns (clojure-find-ns)))
    (ok-cider-quit)
    (letrec ((hook
              (lambda ()
                (remove-hook 'cider-connected-hook hook)
                (with-current-buffer code-buffer
                  ;; Wait for the load to finish before switching, since
                  ;; the namespace doesn't exist until then.
                  (cider-load-buffer
                   code-buffer
                   (cider-load-file-handler
                    code-buffer
                    (lambda (_)
                      (with-current-buffer code-buffer
                        (cider-repl-set-ns ns)
                        (cider-switch-to-repl-buffer)))))))))
      (add-hook 'cider-connected-hook hook)
      (with-current-buffer code-buffer
        (cider-jack-in-clj nil)))))

(defun ok-clj-reload ()
  "Reload changed namespaces with clj-reload."
  (interactive)
  (cider-interactive-eval "(clj-reload.core/reload)"))

(defun ok-cider-macroexpand-form ()
  "Macroexpand the innermost form around point once."
  (interactive)
  (save-excursion
    (goto-char (cadr (or (esexp-true-form-positions)
                         (user-error "Not in a form"))))
    (cider-macroexpand-1)))

(defun ok-cider-eval-form ()
  "Evaluate the innermost form around point with CIDER."
  (interactive)
  (apply #'cider-eval-region (or (esexp-true-form-positions)
                                 (user-error "Not in a form"))))

(defun ok-cider-xref-fn-refs-select (&optional ns symbol)
  "Pick a reference to NS/SYMBOL with `completing-read' and jump to it."
  (interactive)
  (cider-ensure-connected)
  (cider-ensure-op-supported "fn-refs")
  (if-let* ((ns (or ns (cider-current-ns)))
            (symbol (or symbol (cider-symbol-at-point)))
            (results (mapcar (lambda (d) (nrepl-dict-get d "name"))
                             (cider-sync-request:fn-refs ns symbol))))
      (cider--find-var
       (completing-read (format "References for %s: " symbol) results))
    (message "No references for %S found" symbol)))

;;§§ Portal

(defun ok-portal-open ()
  "Open Portal and send `tap>' values to it."
  (interactive)
  (cider-nrepl-sync-request:eval
   (concat "(do (ns dev)"
           " (def portal ((requiring-resolve 'portal.api/open)))"
           " (add-tap (requiring-resolve 'portal.api/submit)))")))

(defun ok-portal-clear ()
  "Clear Portal."
  (interactive)
  (cider-nrepl-sync-request:eval "(portal.api/clear)"))

(defun ok-portal-close ()
  "Close Portal."
  (interactive)
  (cider-nrepl-sync-request:eval "(portal.api/close)"))

;;§ clj-refactor

(defvar ok-clj-refactor-map (make-sparse-keymap)
  "All clj-refactor commands under their two-letter mnemonics.
Bound to SPC c in Clojure buffers.")

(defun ok-clean-ns ()
  "Evaluate the ns form, then clean it with clj-refactor."
  (interactive)
  (cljr--ensure-op-supported "clean-ns")
  (cider-eval-ns-form)
  (cljr--clean-ns nil nil))

(after! clj-refactor
  (setq cljr-warn-on-eval nil)
  ;; Entries look like ("ad" cljr-add-declaration "Add declaration" ...).
  (pcase-dolist (`(,key ,command . ,_) cljr--all-helpers)
    (define-key ok-clj-refactor-map (kbd key) command))
  (map! :map ok-clj-refactor-map
        ;; Clean ns without removing unused requires.
        "nn" (cmd! (cljr--clean-ns nil :no-prune))
        "cn" 'ok-clean-ns))

;;§ Keybindings

(map! :after cider
      :map cider-popup-buffer-mode-map
      :n "q" 'cider-popup-buffer-quit)

(map! :after (:or clojure-mode cider)
      :map (clojure-mode-map cider-repl-mode-map)
      :prefix "SPC"
      ;; Apropos
      :n "aa" 'cider-apropos
      :n "ad" 'cider-apropos-documentation
      :n "as" 'cider-apropos-documentation-select
      :n "al" 'clojure-align
      ;; Refactoring
      :n "c" ok-clj-refactor-map
      ;; Documentation
      :n "da" 'cider-clojuredocs-web
      :n "db" 'cider-browse-ns
      :n "dc" 'cider-javadoc
      :n "dd" 'cider-doc
      ;; Evaluation
      :n "eb" 'cider-load-buffer
      :n "ed" 'cider-debug-defun-at-point
      :n "ef" 'ok-cider-eval-form
      :n "en" 'cider-eval-ns-form
      :n "et" 'cider-eval-defun-at-point
      :n "er" 'ok-clj-reload
      :v "er" 'cider-eval-region
      :v "et" 'cider-eval-region
      ;; Navigation
      :n "gn" 'cider-find-ns
      :n "gr" 'cider-find-resource
      :n "sw" 'cider-find-var
      :n "sf" 'cider-xref-fn-refs
      :n "ss" 'ok-cider-xref-fn-refs-select
      :n "so" 'cider-clojuredocs-web
      :n "sr" 'cljr-rename-symbol
      ;; Jack in
      :n "jb" 'cider-jack-in-clj&cljs
      :n "jj" 'cider-jack-in
      :n "js" 'cider-jack-in-cljs
      :n "m" 'ok-cider-macroexpand-form
      ;; Portal
      :n "pc" 'ok-portal-clear
      :n "po" 'ok-portal-open
      :n "pe" 'ok-portal-close
      ;; Threading and REPL
      :n "ra" 'clojure-unwind-all
      :n "rb" 'clojure-thread-all-but-last
      :n "rc" 'cider-repl-clear-buffer
      :n "rf" 'clojure-thread-first-all
      :n "rl" 'clojure-thread-last-all
      :n "rt" 'clojure-thread
      :n "ru" 'clojure-unwind
      :n "rnr" (cmd! (cider-switch-to-repl-buffer t)
                     (sleep-for 0 100)
                     (cider-set-repl-type 'cljs))
      :n "rns" 'cider-repl-set-ns
      :n "rr" 'ok-cider-restart-and-run
      ;; Tests
      :n "tn" 'cider-test-run-ns-tests
      :n "tp" 'cider-test-run-project-tests
      :n "tt" 'cider-test-run-test)

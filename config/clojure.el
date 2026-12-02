;;; config/clojure.el -*- lexical-binding: t; -*-

;; Clojure: clojure-mode, indentation, docstrings, CIDER, clj-refactor and
;; Portal. Font-lock and indentation patches are in `lisp/patches.el`.

;;@ clojure-mode

(defun ok-clojure-mode-setup-h ()
  "Set up a Clojure buffer."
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
                  (while-let 1)
                  (with-gensyms 1)))
    (put-clojure-indent (car spec) (cadr spec))))

;;@ Filling docstrings and comments as markdown

(defun ok-before-docstring-p ()
  "Return non-nil if the next non-whitespace character is in a docstring."
  (save-excursion
    (re-search-forward "[^\s-]")
    (clojure-in-docstring-p)))

(defun ok-clojure-docstring-indent ()
  "Return the column of the opening quote of the docstring at point."
  (save-excursion
    (paredit-backward-up)
    (- (point) (ok-bol))))

(defun ok-clojure-fill-paragraph ()
  "Fill the docstring or comment at point as markdown.
Outside docstrings and comments, use `clojure-fill-paragraph'."
  (interactive)
  (with-undo-amalgamate
    (save-excursion
      (cond
       ((ok-before-docstring-p)
        (let ((fill-column (- clojure-docstring-fill-column
                              (ok-clojure-docstring-indent)
                              1)))
          (re-search-forward "[^\s-]")
          (ok-fill-docstring-as-markdown)))
       ((or (clojure--in-comment-p)
            (progn (goto-char (ok-bol)) (looking-at-p "\s*;")))
        (let ((fill-column (- clojure-docstring-fill-column
                              (ok-current-line-indent)
                              3)))
          (ok-fill-comment-as-markdown)))
       (t (clojure-fill-paragraph))))))

;;@ CIDER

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

;; Make `cider-find-var' a jump, so C-y jumps back.
(evil-add-command-properties #'cider-find-var :jump t)

(add-hook 'cider-inspector-mode-hook #'evil-emacs-state)
(add-hook 'cider-repl-mode-hook #'rainbow-delimiters-mode)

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

(defun ok-cider-eval-form ()
  "Evaluate the innermost form around point with CIDER."
  (interactive)
  (apply #'cider-eval-region (esexp-true-form-positions)))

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

;;@@ Portal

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

;;@ clj-refactor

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

;;@ Keybindings

(map! :after cider
      :map cider-popup-buffer-mode-map
      :n "q" 'cider-popup-buffer-quit)

(map! :map clojure-mode-map
      :prefix "SPC"
      :n "f" 'ok-clojure-fill-paragraph)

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
      :n "m" 'esexp-cider-macroexpand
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

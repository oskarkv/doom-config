;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; Packages beyond what Doom's modules install. Run `doom sync` and restart
;; Emacs after changing this file.

;; Show the keys and commands I type (for demos).
(package! command-log-mode
  :recipe (:host github :repo "lewang/command-log-mode"))

;; Paste text to a pastebin (gh in normal state, , h for the buffer).
(package! webpaste
  :recipe (:host github :repo "etu/webpaste.el"))

;; Major mode for BNF grammar files.
(package! bnf-mode
  :recipe (:host github :repo "sergeyklay/bnf-mode"))

;; Major mode for WGSL shaders. The package name doesn't match the repo,
;; but changing it would re-clone the repo and lose my local fix (see
;; `lisp/patches.el`).
(package! wgsl-mode
  :recipe (:host github :repo "acowley/wgsl-ts-mode"))

;; The old (pre-Emacs 29) tree-sitter bindings, used by `lisp/tsexp.el`.
;; Remove these once tsexp is ported to the built-in `treesit`.
(package! tree-sitter)
(package! tree-sitter-langs)

;; Centre text in the window (used in text-mode).
(package! olivetti)

;; Syntax highlighting of source blocks in LaTeX export.
(package! engrave-faces)

(package! rainbow-delimiters)

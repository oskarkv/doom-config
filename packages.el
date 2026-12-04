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

;; Major mode for WGSL shaders (from the wgsl-ts-mode repo, despite the
;; package name). My indentation rules for it are in config.el.
(package! wgsl-mode
  :recipe (:host github :repo "acowley/wgsl-ts-mode"))

;; reformatter (a dependency of nix-mode) renamed its default branch from
;; master to main, but its recipe doesn't say which branch to use, so
;; straight assumes master and updating it fails.
;;
;; Check after upgrading: remove this if reformatter's recipe gets a
;; :branch.
(package! reformatter :recipe (:branch "main"))

;; Centre text in the window (used in text-mode).
(package! olivetti)

;; Syntax highlighting of source blocks in LaTeX export.
(package! engrave-faces)

(package! rainbow-delimiters)

;; Claude Code in an Emacs buffer (vterm), connected to Emacs over MCP so
;; Claude sees the open file and selection and shows its edits in ediff.
;; Set up in config.el, under Claude Code.
(package! claude-code-ide
  :recipe (:host github :repo "manzaltu/claude-code-ide.el"))

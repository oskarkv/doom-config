#+title: Doom Emacs config

* What this is

My Doom Emacs config ($DOOMDIR). Doom itself is in
=~/.config/emacs=. I mostly write Clojure, some Elisp and a
little Python.

* Layout

- =init.el= :: Doom modules. Keep the language modules even if
  they look unused; they let me read files in those languages.
- =packages.el= :: Extra packages. After changing it,
  =doom sync= and a restart are needed.
- =config.el= :: General settings and global keybindings,
  grouped under headings (see [[*Conventions]]). Loads the files in
  =config/= at the end. Global keys stay here; there is no
  separate keys file.
- =config/= :: One file per language or tool (=clojure.el=,
  =elisp.el=, =python.el=, =org.el=, =git.el=, =agent-shell.el=), each
  with its own settings and keybindings.
- =lisp/= :: My own libraries, on the load path:
  - =utils.el= :: Helpers shared by the config and libraries.
    Only add what is used.
  - =esexp.el= :: Evil text objects and commands for
    s-expressions, built on =syntax-ppss=.
  - =fill-as-markdown.el= :: Fill comments and docstrings as
    markdown, in any language.
- =custom.el= :: Written by Customize; don't edit by hand.

* Keyboard layout

I use Colemak, and move with n/e/u/i instead of h/j/k/l. Many
bindings look wrong unless you know this:

- =n= left, =e= down, =u= up, =i= right
- =l= insert (instead of =i=), and =l= for inner text objects
- =k= undo, =h= / =H= next/previous search match, =j= end of
  word

Modifier variants follow the same pattern, e.g. =C-u= / =C-e=
move up/down in many modes.

=,= is Doom's leader and =, m= its localleader. =SPC= is my own
prefix for mode-specific commands, bound with =(map! ... :prefix
"SPC")=.

=C-i= is distinct from TAB.

* Conventions

- Headings in code are comments with =§= right after the comment
  characters: =;;§ Heading=, =;;§§ Subheading=. They fold with
  outline-minor-mode and are highlighted. Comments starting with
  =;;;= or =;;;;= are ordinary comments, not headings (except
  the first line of a file, =;;; file.el -*- lexical-binding: t;
  -*-=).
- Prefix my own functions, variables and commands with =ok-=.
  Hook functions end in =-h=.
- Use Doom's macros: =map!=, =after!=, =add-hook!=,
  =setq-hook!=, =cmd!= for interactive lambdas.
- Prefer built-in features over packages where they are as good
  (for example =display-fill-column-indicator-mode=, =treesit=).
- Change other packages' behaviour with settings, advice or
  =transient-suffix-put=, and put the change next to the related
  config. Say in a comment what it changes and why. Only copy a
  function when there is no other way.
- Every file must pass =check-parens= and stay within 80
  columns.
- Don't name keys in comments or docstrings, since they go stale
  when bindings change. Name the command instead. But in the
  case of my own commands, keep in mind that they can also go
  stale if the command is renamed, so do so only if it would be
  valuable or important (you can assume other commands won't get
  renamed).

* Gotchas found so far

- Doom remaps =other-window= to =ace-window=, so binding a key
  to =other-window= gives ace-window. Use =ok-other-window=.
- evil-collection binds keys in =git-rebase-mode-map= after
  git-rebase loads, so my bindings there are set from the mode
  hook.
- Magit's section keymaps are text properties and beat evil's
  maps. =ok-rebind-in-keymaps= in =config/git.el= changes keys
  in all of them.
- =general-override-mode-map= with evil states works like an
  intercept map; it's used for keys that must work in every
  mode.

* Check after upgrading Doom or packages

Code that changes other packages' behaviour can depend on code I
don't control, and silently stop working (or become unnecessary)
after =doom upgrade= or =doom sync -u=. Such code has a comment
starting with =Check after upgrading:=, saying what to check;
add one to new code like that. After upgrading, run the tests
(see [[*Testing changes]]), and check by hand each place that =grep
-rn "Check after upgrading:" --include='*.el'= finds.

* Testing changes

Don't touch my running Emacs. Start a separate daemon, query it,
and kill it afterwards:

#+begin_src sh
emacs --daemon=cfgtest
emacsclient -s cfgtest --eval '(key-binding (kbd "M-p"))'
emacsclient -s cfgtest --eval '(let ((kill-emacs-hook nil)) (kill-emacs))'
#+end_src

Kill it without =kill-emacs-hook=, or it saves its recentf,
savehist etc. over my real Emacs's.

=test/run.sh= runs the ERT tests in =test/= (for =esexp.el= and
=fill-as-markdown.el=) the same way. Run it after changing those
libraries and after upgrades, and add tests for new behaviour.

To check a mode's bindings, open a buffer in that mode with
=with-temp-buffer= or =find-file-noselect=, then use
=key-binding= or =lookup-key= with the evil state set.

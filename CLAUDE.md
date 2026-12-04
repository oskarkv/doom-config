#+title: Doom Emacs config

This file is in org-mode syntax, like all my CLAUDE.md files.

* What this is

My Doom Emacs config ($DOOMDIR). Doom itself is in =~/.config/emacs=.
I mostly write Clojure, some Elisp and a little Python.

* Layout

- =init.el= :: Doom modules. Keep the language modules even if they
  look unused; they let me read files in those languages.
- =packages.el= :: Extra packages. After changing it, =doom sync= and
  a restart are needed.
- =config.el= :: General settings and global keybindings, grouped
  under headings (see [[*Conventions]]). Loads the files in =config/=
  at the end. Global keys stay here; there is no separate keys file.
- =config/= :: One file per language or tool (=clojure.el=,
  =elisp.el=, =python.el=, =org.el=, =git.el=), each with its own
  settings and keybindings.
- =lisp/= :: My own libraries, on the load path:
  - =utils.el= :: Helpers shared by the config and libraries
    (comment blocks, =file-to-lines=, =ok-conditional-key=,
    =ok-property-runs=). Only add what is used.
  - =esexp.el= :: Evil text objects and commands for
    s-expressions, built on =syntax-ppss=.
  - =fill-as-markdown.el= :: Fill comments and docstrings as
    markdown, in any language (=SPC f= in code).
- =custom.el= :: Written by Customize; don't edit by hand.

* Keyboard layout

I use Colemak, and move with n/e/u/i instead of h/j/k/l. Many
bindings look wrong unless you know this:

- =n= left, =e= down, =u= up, =i= right
- =l= insert (instead of =i=), and =l= for inner text objects
- =k= undo, =h= / =H= next/previous search match, =j= end of word

Modifier variants follow the same pattern, e.g. =C-u= / =C-e= move
up/down in many modes.

=,= is Doom's leader and =, m= its localleader. =SPC= is my own prefix
for mode-specific commands, bound with =(map! ... :prefix "SPC")=.

=C-i= is distinct from TAB; see =ok-move-TAB-to-tab= in =config.el=.

The key left of 1 sends F13 in my layouts (=~/dotfiles/xkb=) and works
as my escape key (=ok-escape-key= in =config.el=); § is typed with
Caps+q.

* Conventions

- Headings in code are comments with =§= right after the comment
  characters: =;;§ Heading=, =;;§§ Subheading=. They fold with
  outline-minor-mode and are highlighted. Comments starting with =;;;=
  or =;;;;= are ordinary comments, not headings (except the first
  line of a file, =;;; file.el -*- lexical-binding: t; -*-=). The
  marker is set in =ok-heading-marker= in =config.el=.
- Prefix my own functions, variables and commands with =ok-=. Hook
  functions end in =-h=.
- Use Doom's macros: =map!=, =after!=, =add-hook!=, =setq-hook!=,
  =cmd!= for interactive lambdas.
- Prefer built-in features over packages where they are as good (for
  example =display-fill-column-indicator-mode=, =treesit=).
- Change other packages' behaviour with settings, advice
  or =transient-suffix-put=, and put the change next to the
  related config. Say in a comment what it changes and why. Only
  copy a function when there is no other way
  (like =ok-clojure-unwind=).
- Every file must pass =check-parens= and stay within 80 columns.

* Gotchas found so far

- Doom remaps =other-window= to =ace-window=, so binding a key to
  =other-window= gives ace-window. Use =ok-other-window=.
- evil-collection binds keys in =git-rebase-mode-map= after git-rebase
  loads, so my bindings there are set from the mode hook.
- Magit's section keymaps are text properties and beat evil's maps.
  =ok-rebind-in-keymaps= in =config/git.el= changes keys in all of
  them.
- =general-override-mode-map= with evil states works like an intercept
  map; it's used for keys that must work in every mode (=M-f=, =M-p=).

* Check after upgrading Doom or packages

These change other packages' behaviour and depend on code I don't
control, so they can silently stop working (or become unnecessary)
after =doom upgrade= or =doom sync -u=. Run the tests (see [[*Testing
changes]]), and check these by hand:

- =config/clojure.el=:
  - =ok-clojure-unwind= :: a full copy of clojure-mode's
    =clojure-unwind=, with support for my =->$= etc. Compare with the
    new upstream version.
  - =ok-cider-no-locals-in-def-a= :: advises CIDER's private
    =cider--read-locals-from-arglist=. Check that it still exists,
    and whether CIDER fixed =(def v (f x))= (=f= taken for a local).
  - =ok-cider-docview-dedent-a= :: depends on the arguments of
    =cider-docview-render-info= (BUFFER INFO ...).
  - =ok-clojure-unwanted-font-lock-rule-p= :: recognizes two
    clojure-mode font lock rules by their shape. If they change, the
    removal silently stops (=let-foo= becomes a keyword again, =str/=
    gets the type face).
- =config/git.el=:
  - =ok-magit-reset-read-commit= :: overrides
    =magit-reset-read-branch-or-commit=.
  - =ok-magit-dispatch-keys-a= :: runs after evil-collection's
    =evil-collection-magit-adjust-popups=; check the keys in =M-h=.
- =config/org.el=:
  - =ok-org-fontify-whole-markup-a= :: advises
    =org-fontify-extend-region= (org's
    =font-lock-extend-after-change-region-function=), and depends on
    it returning =(BEG . END)=. Check that typing the closing =~= of a
    =~code~= span over several lines still colours the whole span.
- =config.el=:
  - =ok-projectile-add-find-files-a= :: advises
    =projectile-dir-files-alien=.
  - =ok-claude-buffer-p= :: reads claude-code-ide's internal
    =claude-code-ide--session=. If it stops working, =å= / =ä= go to
    the Claude window again, and =C-z= there stops opening the prompt
    buffer.
  - =ok-claude-prompt-draft=, =ok-claude-busy-p= :: read Claude Code's
    screen: its prompt between rows of =─=, starting with =❯= and a
    no-break space, and "esc to interrupt" above it when it works.
    =ok-claude-compose= clears the prompt with one =C-c= (two quit
    Claude). Check that =C-z= still moves typed text to the prompt
    buffer, and leaves Claude's prompt empty.
  - =ok-claude-compose-finish= :: types my text into Claude's prompt
    and pastes only what I yanked into the buffer, with ghostel's
    internal =ghostel--paste-text=. It depends on Claude Code turning a
    typed =[Image #N]= back into its image, and on a space closing its
    completion list. Check that an image pasted in Claude's prompt
    survives =C-z= and sending, and that a message ending in =@word=
    is sent.
  - The WGSL indent rules :: use the grammar's node names.
- =packages.el=: =reformatter= is pinned to its =main= branch. Remove
  the override if its recipe gets a =:branch=.

* Testing changes

Don't touch my running Emacs. Start a separate daemon, query it, and
kill it afterwards:

#+begin_src sh
emacs --daemon=cfgtest
emacsclient -s cfgtest --eval '(key-binding (kbd "M-p"))'
emacsclient -s cfgtest --eval '(let ((kill-emacs-hook nil)) (kill-emacs))'
#+end_src

Kill it without =kill-emacs-hook=, or it saves its recentf, savehist
etc. over my real Emacs's.

=test/run.sh= runs the ERT tests in =test/= (for =esexp.el= and
=fill-as-markdown.el=) the same way. Run it after changing those
libraries and after upgrades, and add tests for new behaviour. In a
running Emacs, =M-x ok-run-tests= reloads the libraries and tests and
runs them there (faster, but in that Emacs's current state).

To check a mode's bindings, open a buffer in that mode with
=with-temp-buffer= or =find-file-noselect=, then use =key-binding= or
=lookup-key= with the evil state set.

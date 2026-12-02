#!/usr/bin/env bash
# Run my ERT tests (test/*-test.el) in a separate Emacs with this config,
# so the running Emacs isn't touched.
#
# Usage: test/run.sh [SELECTOR]
#
# SELECTOR is a regexp for the test names (default: all of mine, "^ok-").
# Exits with status 1 if any test failed.

cd "$(dirname "$0")/.." || exit 1
name="ok-tests-$$"
log=$(mktemp)

emacs --fg-daemon="$name" >"$log" 2>&1 &
pid=$!

# Wait for the daemon to load the config.
for _ in $(seq 1200); do
  emacsclient -s "$name" --eval t >/dev/null 2>&1 && break
  sleep 0.1
done

start=$(wc -l <"$log")
failed=$(emacsclient -s "$name" --eval "
  (progn
    (dolist (file (directory-files \"$PWD/test\" t \"-test\\\\.el\\\\'\"))
      (load file nil t))
    (ert-stats-completed-unexpected
     (ert-run-tests-batch \"${1:-^ok-}\")))")

# Exit without the exit hooks, which would save recentf, savehist etc.
# over the files of my real Emacs.
emacsclient -s "$name" --eval '(let ((kill-emacs-hook nil)) (kill-emacs))' \
  >/dev/null 2>&1
wait "$pid" 2>/dev/null

# Show the test output (what ERT printed after the config was loaded).
tail -n +"$((start + 1))" "$log"
rm -f "$log"

[ "$failed" = "0" ]

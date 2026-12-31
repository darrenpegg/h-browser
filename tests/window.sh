#!/bin/sh
# window.sh [BUILD]: the browser's window tried by a hand of its own, hidden, with the pages in tests/pages. SOURCE: Heartwood's sources. A picture of it is left in suites/window.bmp
cd "$(dirname "$0")/.." || exit 1; H=$PWD; SOURCE=${SOURCE:-$H/../heartwood}; B=${1:-$SOURCE/build}; T=$(mktemp -d "${TMPDIR:-/tmp}/h-browser.XXXXXX") || exit 1; mkdir -p "$T/settings" suites
E=$H/../h-script; sed -n 's/.*:files/:files/p; /:files/,$p' "$E/root.lisp" | tr ' \t()' '\n\n\n\n' | grep '^".*[.]lisp"' | awk '!seen[$0]++' | sed "s,^\"\(.*\)\"\$,(load \"$E/\1\")," > "$T/engine.lisp"
sed -n 's/.*:files/:files/p; /:files/,$p' root.lisp | tr ' \t()' '\n\n\n\n' | grep '^"system/' | awk '!seen[$0]++' | sed "s,^\"\(.*\)\"\$,(load \"$H/\1\")," > "$T/files.lisp"
port=; if command -v sbcl > /dev/null; then	# a machine that keeps one waiting
  sbcl --noinform --no-userinit --no-sysinit --disable-debugger --load tests/slow.lisp --eval "(serve \"$T/port\")" > "$T/slow.log" 2>&1 & slow=$!; trap 'kill $slow 2> /dev/null' EXIT
  i=0; while [ ! -s "$T/port" ] && [ $i -lt 100 ]; do sleep 0.1; i=$((i+1)); done; port=$(cat "$T/port" 2> /dev/null); [ -n "$port" ] || { echo "window: WRONG, the slow machine did not start"; grep -v "^[0-9]*: " "$T/slow.log" | head -5; exit 1; }
else echo "no SBCL here: the slow machine isn't tried"; fi
cat > "$T/start.lisp" <<X
(in-package "COMMON-LISP-USER") (defvar *out* (open "$T/answer" :direction :output))
(kernel::process-run-function "Hand" #'(lambda () (handler-case (let ((*package* *package*)) (load "$T/engine.lisp") (load "$T/files.lisp") (load "$H/apps/browser/browser.lisp") (load "$H/apps/browser/marking.lisp") (load "$H/tests/window.lisp") (sleep 0.5)
   (let ((f (clim::select-activity (clim::port-properties (clim:find-port) 'clim::frame-manager) (find-symbol "BROWSER" "BROWSER")))) (sleep 0.7) (setf (symbol-value (find-symbol "*OUT*" "BROWSER")) *out*) (funcall (find-symbol "TEST-WINDOW" "BROWSER") f "$H/" $port)))
  (error (e) (format *out* "WRONG stopped: ~A~%" e))) (finish-output *out*) (kernel::quit)))
X
HEARTWOOD_SETTINGS="$T/settings/" HEARTWOOD_SOURCE=$SOURCE HEARTWOOD_NO_APPS=1 HEARTWOOD_HIDDEN=1 HEARTWOOD_GPU_CHECK=1 HEARTWOOD_SCREEN=clim HEARTWOOD_KEYS="(load \"$T/start.lisp\")
" perl -e 'alarm(150);exec(@ARGV)' "$B/heartwood" "$B/heartwood.world" > "$T/log" 2>&1
cat "$T/answer"; grep -q ' 0 wrong$' "$T/answer" && ! grep -q WRONG "$T/answer"

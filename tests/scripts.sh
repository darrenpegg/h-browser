#!/bin/sh
# The web platform tests that test themselves with scripts (tests/scripts.lisp), in SBCL, JOBS at once: how many answers in each folder are right
#   SOURCE=heartwood's-folder sh tests/scripts.sh [FOLDER...]     as dom/nodes; without one all that count
#   KEEP=folder: what each page answered (all) and why something was wrong (why) are left there. A folder with fewer right than in tests/scripts.txt is wrong; SAVE=1 keeps the new numbers, when all were run
# There's no window, so what a script asks about places on the page has no answer here: those are left out of the list below, or count as wrong
cd "$(dirname "$0")/.." || exit 1; H=$PWD
source=$(cd "${SOURCE:-../heartwood}" && pwd) || exit 1; jobs=${JOBS:-14}; out=$(mktemp -d) || exit 1; trap 'rm -rf "${out:?}"' EXIT
all=; [ $# = 0 ] && { all=1; set -- dom domparsing url webstorage uievents html/dom html/semantics html/webappapis css/cssom css/cssom-view fetch/api xhr streams shadow-dom custom-elements; }
[ -d suites/wpt/dom ] || { echo "The suites aren't here: sh tests/fetch.sh"; exit 1; }
(cd suites/wpt && { grep -rl "testharness.js" "$@" --include='*.html' --include='*.htm' --include='*.xhtml' --include='*.xml' --include='*.svg'; find -L "$@" -name '*.any.js' -o -name '*.window.js'; }) | grep -Ev '/(crashtests|support|resources)/|tentative|worker' | LC_ALL=C sort -u > "$out/names"
i=0; while [ $i -lt "$jobs" ]; do
  echo "(defvar cl-user::*heartwood* \"$source/\") (setf sb-ext:*evaluator-mode* :compile) (load \"$H/tests/load.lisp\") (load \"$H/tests/scripts.lisp\") (in-package \"WEB-OBJECTS\") (run-list \"$out/names\" $i $jobs) (format t \"~&FINISHED~%\") (finish-output)" > "$out/r$i.lisp"
  timeout -s KILL "${LIMIT:-280}" sbcl --noinform --dynamic-space-size 6000 --disable-debugger --no-sysinit --no-userinit --load "$out/r$i.lisp" --eval '(sb-ext:exit :abort t)' > "$out/out$i" 2>&1 < /dev/null &
  i=$((i + 1)); done; wait
done=$(cat "$out"/out[0-9]* | grep -ac '^FINISHED'); [ "$done" = "$jobs" ] || echo "scripts: only $done of $jobs parts finished"
cat "$out"/out[0-9]* | grep -a '^RESULT' | LC_ALL=C sort -k4 > "$out/all"; cat "$out"/out[0-9]* | grep -a '^WHY' > "$out/why"
[ -n "$KEEP" ] && mkdir -p "$KEEP" && cp "$out/all" "$out/why" "$KEEP/"
awk '{ split($4, p, "/"); k = p[1]; if (k == "html" || k == "css" || k == "fetch") k = k "/" p[2]; r[k] += $2; t[k] += $3 } END { for (k in t) printf "%-20s %6d of %6d\n", k, r[k], t[k] }' "$out/all" | LC_ALL=C sort > "$out/new"
cat "$out/new"
[ "$done" = "$jobs" ] || exit 1
awk '{ n += $2 } END { exit n == 0 }' "$out/new" || { echo "scripts: WRONG, nothing was right"; grep -avh '^;' "$out/out0" | grep -v '^[0-9]*: (' | head -5 | cut -c1-200; exit 1; }
[ -n "$SAVE" ] && [ -n "$all" ] && { cp "$out/new" tests/scripts.txt; exit 0; }
[ -n "$all" ] || exit 0
awk 'NR == FNR { have[$1] = $2; next } have[$1] + 0 < $2 { print "WRONG: " $1 ": " have[$1] + 0 ", and it was " $2; bad = 1 } END { print bad ? "scripts: WRONG" : "scripts: right"; exit bad }' "$out/new" tests/scripts.txt

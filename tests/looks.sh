#!/bin/sh
# The web platform tests that compare pictures (tests/looks.lisp), in SBCL, JOBS at once: how many of each folder are right
#   SOURCE=heartwood's-folder tests/looks.sh [FOLDER...]     as css/CSS2/floats; without one all that tests/fetch.sh got
#   KEEP=file: each test's result is left there. Those right before are in tests/looks.txt: one of them that isn't now is named. SAVE=1 keeps the new list, when all were run
cd "$(dirname "$0")/.." || exit 1
source=${SOURCE:-../heartwood}; jobs=${JOBS:-12}; out=$(mktemp -d) || exit 1; trap 'rm -rf "${out:?}"' EXIT
[ $# = 0 ] && set -- css/CSS2 css/css-flexbox css/css-grid css/css-tables css/css-text css/css-backgrounds css/css-cascade css/css-variables css/css-lists css/css-position css/css-sizing css/css-ui svg
for f in "$@"; do (cd suites/wpt && find "$f" -type f \( -name '*.html' -o -name '*.htm' -o -name '*.xht' -o -name '*.xhtml' \) ! -path '*/reference/*' ! -path '*/support/*' ! -name '*-ref.*'); done | sort -u | sed 's,^,/,' > "$out/all"
cat > "$out/make.lisp" <<END
(setf *read-default-float-format* 'single-float)
(defvar cl-user::*heartwood* "$source/")
(load "tests/load.lisp") (load "tests/looks.lisp")
(sb-ext:save-lisp-and-die "$out/looks.core")
END
sbcl --noinform --no-sysinit --no-userinit --disable-debugger --load "$out/make.lisp" > "$out/make.log" 2>&1 < /dev/null
[ -f "$out/looks.core" ] || { grep -i -A4 'error\|unbound\|undefined' "$out/make.log" | head -20 | cut -c1-300; exit 1; }
i=0; while [ $i -lt $jobs ]; do
  { echo '(looks::run (quote ('; awk "NR % $jobs == $i" "$out/all" | sed 's/\\/\\\\/g; s/"/\\"/g; s/^/"/; s/$/"/'; echo ")) \"$out/r$i\")"; } > "$out/j$i.lisp"
  timeout -s KILL ${LIMIT:-500} sbcl --core "$out/looks.core" --noinform --no-sysinit --no-userinit --disable-debugger --load "$out/j$i.lisp" --eval '(sb-ext:exit :abort t)' > "$out/l$i" 2>&1 < /dev/null &
  i=$((i + 1)); done; wait
cat "$out"/r[0-9]* | sort -k2 > "$out/results"; [ -n "$KEEP" ] && cp "$out/results" "$KEEP"
awk '{ f = $NF; n = split(f, p, "/"); k = p[3]; if (p[3] == "CSS2") k = k "/" p[4]; all[k]++; if ($1 == "RIGHT") ok[k]++; else bad[$1]++; a++; if ($1 == "RIGHT") r++ } END { for (k in all) printf "%5d of %5d  %s\n", ok[k], all[k], k; printf "%5d of %5d  ALL", r, a; for (b in bad) printf "  %s %d", b, bad[b]; print "" }' "$out/results" | sort -k4
LC_ALL=C; export LC_ALL; awk '{ print $NF }' "$out/results" | sort > "$out/run"; awk '$1 == "RIGHT" { print $NF }' "$out/results" | sort > "$out/right"
[ -n "$SAVE" ] && { cp "$out/right" tests/looks.txt; exit 0; }
comm -23 tests/looks.txt "$out/right" | comm -12 - "$out/run" > "$out/lost"
[ -s "$out/lost" ] || { echo "looks: nothing lost"; exit 0; }
echo "looks: WRONG, $(wc -l < "$out/lost" | tr -d ' ') were right before"; head -${SHOW:-20} "$out/lost"; exit 1

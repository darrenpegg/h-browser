#!/bin/sh
# run.sh [BUILD]: all tests, side by side, in Heartwood (BUILD: a build's folder; ../heartwood/build if none's given), or in SBCL with LISP=sbcl. SOURCE: Heartwood's sources, if they aren't in ../heartwood.
# A count that's lower than in tests/scores.txt is wrong. SAVE=1 keeps the new ones there. sh tests/fetch.sh gets the suites first.
cd "$(dirname "$0")/.." || exit 1; H=$PWD; SOURCE=${SOURCE:-$H/../heartwood}; B=${1:-$SOURCE/build}; T=$(mktemp -d "${TMPDIR:-/tmp}/h-browser.XXXXXX") || exit 1
sh tests/names.sh system/* apps/browser || exit 1
[ -d suites/wpt ] || { echo "The suites aren't here: sh tests/fetch.sh"; exit 1; }
limit="perl -e alarm(120);exec(@ARGV)"; i=0; ps=""	# seconds
while IFS='|' read -r file package form; do
  [ "$LISP" = sbcl ] && [ "$file" = again ] && continue	# it needs whole pages, which SBCL doesn't have here
  i=$((i+1)); out=$T/$(printf %02d $i)
  echo "(load \"$H/tests/load.lisp\") (load \"$H/tests/$file.lisp\") (load \"$out.lisp\")" > "$out.all.lisp"
  echo "(in-package \"$package\") $form (format t \"~&~:{COUNT ~30A ~5D of ~5D~%~}\" (reverse *counts*)) (finish-output)" > "$out.lisp"
  if [ "$LISP" = sbcl ]; then
    { echo "(defvar cl-user::*heartwood* \"$SOURCE/\")"; cat "$out.all.lisp"; } > "$out.sb.lisp"; $limit sbcl --noinform --non-interactive --no-sysinit --no-userinit --load "$out.sb.lisp" > "$out" 2>&1 < /dev/null &
  else echo "(kernel::quit)" >> "$out.all.lisp"; printf '(load "%s")\n' "$out.all.lisp" | HEARTWOOD_SOURCE=$SOURCE $limit "$B/heartwood" -t "$B/heartwood.world" > "$out" 2>&1 &
  fi; ps="$ps $!"
done <<PARTS
address|ADDRESS-TESTS|(changing) (reading) (forms) (domains)
style|STYLE-TESTS|(syntax) (colors) (sums) (cascade) (fonts)
style|STYLE-TESTS|(many-values)
document|DOCUMENT-TESTS|(tokenizer)
document|DOCUMENT-TESTS|(spoiled)
document|DOCUMENT-TESTS|(tokenizer 1)
document|DOCUMENT-TESTS|(trees)
document|DOCUMENT-TESTS|(trees 1)
document|DOCUMENT-TESTS|(trees nil t) (encodings) (decoding)
search|SEARCH-TESTS|(searching)
ways|WAYS-TESTS|(both-ways)
net|NET-TESTS|(stores "$T/store") (cookies) (caching) #-sbcl (sockets)
again|AGAIN-TESTS|(changing)
PARTS
wait $ps
LC_ALL=C sed -n 's/^.*COUNT //p' "$T"/[0-9][0-9] > "$T/new"; cat "$T/new"
[ -s "$T/new" ] || { echo "h-browser: WRONG, nothing ran, see $T"; exit 1; }	# with nothing in it, what follows would compare the old numbers with themselves
[ -n "$SAVE" ] && cp "$T/new" tests/scores.txt
if [ "$LISP" = sbcl ]; then grep -v "for many processes\|^sockets\|^changes\|^styled side by side" tests/scores.txt > "$T/scores"; else cp tests/scores.txt "$T/scores"; fi	# SBCL has none of Heartwood's processes
awk 'NR==FNR { n=$0; sub(/ +[0-9]+ of +[0-9]+$/,"",n); c=$0; sub(/ of +[0-9]+$/,"",c); sub(/^.* /,"",c); have[n]=c+0; next } { n=$0; sub(/ +[0-9]+ of +[0-9]+$/,"",n); c=$0; sub(/ of +[0-9]+$/,"",c); sub(/^.* /,"",c); if (!(n in have)) { print "WRONG: no count for " n; bad=1 } else if (have[n] < c+0) { print "WRONG: " n ": " have[n] ", and it was " c; bad=1 } } END { print (bad ? "h-browser: WRONG, see '"$T"'" : "h-browser: right"); exit bad }' "$T/new" "$T/scores"

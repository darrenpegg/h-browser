#!/bin/sh
# starts.sh [BUILD]: Heartwood's own loader takes h-script and h-browser as roots, with no settings changed and with all of the browser's changed: a value that was kept is applied while the browser is still loading. SOURCE: Heartwood's sources
cd "$(dirname "$0")/.." || exit 1; H=$PWD; SOURCE=$(cd "${SOURCE:-$H/../heartwood}" && pwd) || exit 1; B=${1:-$SOURCE/build}; T=$(mktemp -d "${TMPDIR:-/tmp}/h-browser.XXXXXX") || exit 1; bad=0
E=$(cd "$H/../h-script" && pwd) || exit 1
for how in plain changed; do
  mkdir -p "$T/$how"; roots="(\"roots\" ((\"$H\" T) (\"$E\" T)))"; echo "$roots" > "$T/$how/settings"
  [ $how = changed ] && cat >> "$T/$how/settings" <<X
("browser-at-once" 7)
("browser-from-one" 3)
("browser-scripts" "all")
("browser-script-sites" "example.com")
("browser-cookies" "none")
("browser-cache" 439)
("browser-translate" t)
X
  cat > "$T/$how.lisp" <<X
(in-package "APPS")
(terpri) (load-apps)
(let ((all (remove-if-not #'(lambda (s) (eql 0 (search "browser-" (kernel::setting-key s)))) kernel::*settings*)))
  (format t "~&ANSWER ~A ~S ~S ~D settings, ~D changed~%" (if (find-package "BROWSER") "there" "missing") *root-trouble* *not-loaded* (length all) (count-if-not #'(lambda (s) (equal (kernel::setting-value s) (kernel::setting-default s))) all)))
(kernel::quit)
X
  printf '(load "%s")\n' "$T/$how.lisp" | HEARTWOOD_SETTINGS="$T/$how/" HEARTWOOD_SOURCE=$SOURCE perl -e 'alarm(60);exec(@ARGV)' "$B/heartwood" -t "$B/heartwood.world" > "$T/$how.out" 2>&1
  n=0; [ $how = changed ] && n=7; a=$(grep -a '^ANSWER' "$T/$how.out"); [ "$a" = "ANSWER there NIL NIL 7 settings, $n changed" ] || { bad=1; echo "WRONG, settings $how: ${a:-no answer, see $T/$how.out}" | cut -c1-400; }
done
[ $bad = 0 ] && echo "starts: right"; exit $bad

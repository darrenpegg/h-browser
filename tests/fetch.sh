#!/bin/sh
# sh tests/fetch.sh: gets the public test suites, each at a fixed version and only the folders that are used, into suites/ (git ignores it). Again does no harm
#   web-platform-tests (BSD, 3 clauses), html5lib-tests (MIT), css-parsing-tests (public domain, CC0)
cd "$(dirname "$0")/.." || exit 1; mkdir -p suites; bad=0
get() { # NAME ADDRESS VERSION FOLDER...
  name=$1 from=$2 version=$3; shift 3
  [ -d "suites/$name/.git" ] || git clone -q --filter=blob:none --no-checkout --depth 1 "$from" "suites/$name" || return 1
  git -C "suites/$name" sparse-checkout set --no-cone "$@" && { git -C "suites/$name" cat-file -e "$version" 2> /dev/null || git -C "suites/$name" fetch -q --filter=blob:none --depth 1 origin "$version"; } && git -C "suites/$name" -c advice.detachedHead=false checkout -q "$version"; }
get wpt https://github.com/web-platform-tests/wpt c2ded94c20d9e7b6fdba62966c3036960099d871 /LICENSE.md /url/resources/ /mimesniff/mime-types/resources/ /html/syntax/parsing/resources/ /encoding/resources/ '/css/*/parsing/' /css/CSS2/ /css/css-flexbox/ /css/css-grid/ /css/css-tables/ /css/css-text/ /css/css-backgrounds/ /css/css-cascade/ /css/css-variables/ /css/css-lists/ /css/css-position/ /css/css-sizing/ /css/css-ui/ /css/reference/ /css/support/ /fonts/ /interfaces/ /resources/ /common/ /dom/ /domparsing/ /html/dom/ /html/webappapis/ /html/semantics/scripting-1/ /html/syntax/serializing-html-fragments/ /html/syntax/dynamic-markup-insertion/ /fetch/api/ /xhr/ /webstorage/ /url/ /uievents/ /streams/ /shadow-dom/ /css/cssom/ /css/cssom-view/ /css/css-fonts/ /css/css-font-loading/ /svg/ /custom-elements/ & a=$!
get html5lib-tests https://github.com/html5lib/html5lib-tests c5495c539ca8a79c3c5107f5f14010bcff9a35d5 /LICENSE /tokenizer/ /encoding/ /serializer/ & b=$!
get css-parsing-tests https://github.com/SimonSapin/css-parsing-tests 203ce36bffd617db7f118c551e32794561fb273d '/*' & c=$!
for p in $a $b $c; do wait $p || bad=1; done
[ $bad = 0 ] && { echo "suites/:"; ls suites; } || { echo "not all of them could be got"; exit 1; }

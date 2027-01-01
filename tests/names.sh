#!/bin/sh
# names.sh FOLDER...: a function, macro, variable or structure that two files of one folder define in the same package is wrong, since the second silently takes the first one's place.
# Only what stands at the margin, or after #+x or #-x, is looked at; methods aren't, nor (defun (setf x)), nor a DEFVAR without a value, which only says that there's one
bad=0
for d in "$@"; do
  for f in "$d"/*.lisp; do LC_ALL=C grep -av '^(defvar [^ ]*)' "$f" | LC_ALL=C grep -aoE '^(#[-+][a-z]+ )?\((defun|defmacro|defvar|defparameter|defconstant|defgeneric|defstruct) \(?[^ 	()]+' | sed -E 's/^.*\((defun|defmacro|defgeneric) \(setf$//; s/^.*\((defun|defmacro|defgeneric) /f /; s/^.*\((defvar|defparameter|defconstant) /v /; s/^.*\(defstruct \(?/s /' | grep '^[fvs] [^(]' | sort -u | sed "s,$, $(basename "$f") $(sed -nE 's/^\(in-package "([^"]*)".*/\1/p' "$f" | tail -1),"; done |
    awk -v d="$d" '{ k = $4 " " $1 " " $2; if (k in w) { print "WRONG: " d ": " $2 " is in " w[k] " and in " $3; bad = 1 } w[k] = $3 } END { exit bad }' || bad=1
done
# and a package that uses another may not define a name that it gets from there: that would change the other's
for d in "$@"; do for f in "$d"/*.lisp; do
  LC_ALL=C sed 's/;.*//' "$f" | tr '\n\t' '  ' | awk 'BEGIN { RS = "[(]defpackage " } NR > 1 { p = $0; sub(/^"/, "", p); sub(/".*/, "", p); t = $0; while (match(t, /[(]:(use|export|shadow) [^)]*[)]/)) { c = substr(t, RSTART + 2, RLENGTH - 3); t = substr(t, RSTART + RLENGTH); n = split(c, w, / +/); for (i = 2; i <= n; i++) { x = w[i]; gsub(/["#:]/, "", x); if (x != "") print w[1], p, (w[1] == "use" ? toupper(x) : tolower(x)) } } }'
  LC_ALL=C grep -aoE '^((\(in-package "[^"]*)|((#[-+][a-z]+ )?\((defun|defmacro|defvar|defparameter|defconstant|defstruct) \(?[^ 	()]+))' "$f" | awk -v f="$f" '/in-package/ { sub(/.*"/, ""); p = $0; next } { n = $NF; sub(/^[(]/, "", n); if (n != "setf") print "def", p, tolower(n), f }'
done; done | sort -u | awk '$1 == "use" { uses[$2] = uses[$2] " " $3 } $1 == "export" { out[$2 " " $3] = 1 } $1 == "shadow" { own[$2 " " $3] = 1 } $1 == "def" { def[$2 " " $3] = $4 }
  END { for (k in def) if (!(k in own)) { split(k, a, " "); n = split(uses[a[1]], u, " "); for (i = 1; i <= n; i++) if (u[i] != a[1] && ((u[i] " " a[2]) in out)) { print "WRONG: " a[2] " in " def[k] " is the one of " u[i] ", which " a[1] " uses"; bad = 1 } } exit bad }' || bad=1
[ $bad = 0 ] && echo "names: right"; exit $bad

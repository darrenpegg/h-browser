#!/bin/sh
# names.sh FOLDER...: a function, macro, variable or structure that two files of one folder define in the same package is wrong, since the second silently takes the first one's place.
# Only what stands at the margin, or after #+x or #-x, is looked at; methods aren't, nor (defun (setf x)), nor a DEFVAR without a value, which only says that there's one
bad=0
for d in "$@"; do
  for f in "$d"/*.lisp; do LC_ALL=C grep -av '^(defvar [^ ]*)' "$f" | LC_ALL=C grep -aoE '^(#[-+][a-z]+ )?\((defun|defmacro|defvar|defparameter|defconstant|defgeneric|defstruct) \(?[^ 	()]+' | sed -E 's/^.*\((defun|defmacro|defgeneric) \(setf$//; s/^.*\((defun|defmacro|defgeneric) /f /; s/^.*\((defvar|defparameter|defconstant) /v /; s/^.*\(defstruct \(?/s /' | grep '^[fvs] [^(]' | sort -u | sed "s,$, $(basename "$f") $(sed -nE 's/^\(in-package "([^"]*)".*/\1/p' "$f" | tail -1),"; done |
    awk -v d="$d" '{ k = $4 " " $1 " " $2; if (k in w) { print "WRONG: " d ": " $2 " is in " w[k] " and in " $3; bad = 1 } w[k] = $3 } END { exit bad }' || bad=1
done
[ $bad = 0 ] && echo "names: right"; exit $bad

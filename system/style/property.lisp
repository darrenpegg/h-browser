;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; What a property is, and how its value's read. The properties themselves are in properties.lisp. Ours.
(in-package "WEB-STYLE")

;;; A style is a vector with a place for each property. Which place is known when a program's compiled, so to ask is as quick as with a structure.
(defstruct (property (:copier nil)) name index initial inherited reader computer sides)	;READER: values without spaces -> what's meant, or NIL. COMPUTER: that -> what it is for an element. SIDES: for margin-inline-start and the like, the places it stands for: (left-to-right . right-to-left)
(defstruct (shorthand (:copier nil)) name indexes reader)	;READER: values -> a list of (index . value), or NIL
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *places* (make-hash-table :test 'equal))	;name -> index
  (defvar *many* 0)
  (defun place-for (name) (or (gethash name *places*) (prog1 (setf (gethash name *places*) *many*) (incf *many*))))
  (defun place-named (name) (let ((name (string-downcase (string name)))) (or (gethash name *places*) (error "There's no property ~A" name)))))
(defvar *properties* (make-hash-table :test 'equal))	;name -> PROPERTY or SHORTHAND
(defvar *by-index* (make-array 256 :initial-element nil))
(defmacro defproperty (name initial &key inherited words read compute)
  "A property. WORDS: those that are a value by themselves. READ: a form with L, the values without spaces. COMPUTE: a form with V."
  `(progn (eval-when (:compile-toplevel :load-toplevel :execute) (place-for ,name))
	  (know ,@words)
	  (let ((p (make-property :name ,name :index (place-for ,name) :initial ,initial :inherited ,inherited :reader #'(lambda (l) (declare (ignorable l)) (or ,(if words `(among l ',words) nil) ,read)) :computer ,(if compute `#'(lambda (v) ,compute) nil)))) (setf (gethash ,name *properties*) p) (setf (svref *by-index* (property-index p)) p))))
(defmacro defsided (name ltr rtl)		;another name for one of two properties, by the direction of the text
  `(setf (gethash ,name *properties*) (make-property :name ,name :index nil :sides (cons (place-for ,ltr) (place-for ,rtl)) :reader (property-reader (gethash ,ltr *properties*)))))
(defmacro defshorthand (name longs form)	;FORM, with L, gives a list of (name . value), for all of LONGS
  `(setf (gethash ,name *properties*) (make-shorthand :name ,name :indexes (mapcar #'long-place ',longs) :reader #'(lambda (l) ,form))))
(defun long-place (name) (let ((p (gethash name *properties*))) (or (property-index p) p)))	;a place, or the property itself if it depends on the direction
(defmacro defsame (name old) `(setf (gethash ,name *properties*) (gethash ,old *properties*)))	;an older name

(defun among (l words) (if (and l (null (cdr l)) (eq (part-kind (car l)) :ident) (member (part-word (car l)) words)) (part-word (car l)) nil))
(defun only (l f) (if (and l (null (cdr l))) (funcall f (car l)) nil))
(defun word-in (p words) (if (and (eq (part-kind p) :ident) (part-word p) (member (part-word p) words)) (part-word p) nil))
(defun mark-p (p c) (and (eq (part-kind p) :mark) (eql (part-word p) c)))
(defun by-commas (l f)				;a list of what F makes of each, or NIL if one's wrong
  (let ((all nil)) (dolist (x (commas l) (nreverse all)) (let ((v (if x (funcall f x) nil))) (if v (push v all) (return nil))))))
(defun a-size-word (p words) (or (word-in p words) (let ((v (a-length-or-percent p))) (if (and v (not (below-zero-p v))) v nil))))
(defun not-below (v) (if (and v (not (below-zero-p v))) v nil))
(defun any-order (l &rest readers)		;each value goes to the first reader that takes it and hasn't one yet: a list as long as READERS, or :WRONG
  (let ((got (make-list (length readers) :initial-element nil)))
    (dolist (p l got) (if (do ((r readers (cdr r)) (g got (cdr g))) ((null r) t) (if (null (car g)) (let ((v (funcall (car r) p))) (if v (progn (setf (car g) v) (return nil)))))) (return :wrong)))))
(defun sides (l f)				;one to four values: top right bottom left
  (let ((v (mapcar f l))) (if (or (null v) (member nil v) (> (length v) 4)) nil (let* ((a (first v)) (b (or (second v) a)) (c (or (third v) a)) (d (or (fourth v) b))) (list a b c d)))))
(defun two (l f) (let ((v (mapcar f l))) (if (or (null v) (member nil v) (> (length v) 2)) nil (list (first v) (or (second v) (first v))))))
(defun named (names values) (if values (mapcar #'cons names values) nil))
(defun computed-lengths (l) (mapcar #'(lambda (v) (if (consp v) (computed-length v) v)) l))

;;; ---- an element's style, and what's around it while one is made
(defstruct (style (:copier nil)) values variables before after marker parent keyed cache inline first-letter first-line)	;VARIABLES: names and their values. BEFORE AFTER: styles of what's put in there. INLINE: it would have stood in a line, had it not been a float or placed. KEYED: the letters' size came from a word such as "medium"
(defmethod print-object ((s style) stream) (print-unreadable-object (s stream :type t)))
(defun place-of-name (name) (or (gethash name *places*) (place-named name)))
(defmacro style-value (style name)		;found while it's compiled, if the name's written out
  "A style's value of the property NAME."
  (cond ((stringp name) `(svref (style-values ,style) ,(place-named name))) ((and (consp name) (eq (car name) 'if) (stringp (third name)) (stringp (fourth name))) `(svref (style-values ,style) (if ,(second name) ,(place-named (third name)) ,(place-named (fourth name))))) (t `(svref (style-values ,style) (place-of-name ,name)))))
(defvar *own-color* 255)			;the element's color, while its other values are computed
(defun computed-color (v) (cond ((eq v :current) *own-color*) ((color-p v) (color-number v)) (t v)))

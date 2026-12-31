;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; What's kept from one layout of a page to its next, so that a change costs what it touches: each element knows the box it got and what that was made from. If that's all as it was, for the element and all that's in it, its box is taken again, with everything in it and where it stood. Ours.
(in-package "WEB-LAYOUT")

(defstruct (kept (:copier nil)) stamp style parts size box how apart counters fine (seen 0))	;SEEN: the last layout that asked for it: what one before that made may have been moved about since. of an element: STAMP: the layouts it's good for. PARTS: its children then, a text as its letters. SIZE: a picture's. BOX: NIL if it can't be taken again. HOW: the kind of box it was put in. COUNTERS: as they were before what's in it; it left them so. FINE: it's as it was, and so is all in it
(defvar *stamp* nil)				;(fonts . how many layouts there have been). NIL: nothing's kept, nor taken again
(defvar *letter-apart* nil)			;within one whose first letter has a style of its own: that's cut out of a box in it. Or within a table's column: what's in that is never laid out, and would stand where it was
(defvar *cut* nil)				;within columns: lines and boxes are moved after they've been laid out
(defun forget-box (e) "Something of the element E that its boxes are made from is another: an attribute, or what one has done in it." (setf (web-document:element-laid e) nil))

(defun shown-part (n) (cond ((web-document:text-p n) (data n)) (t n)))
(defun same-parts-p (e parts)
  (declare (type simple-vector parts))
  (if (or (web-document:element-shadow e) (eq (element-tag e) :slot)) nil
    (let ((i 0) (n (length parts))) (declare (fixnum i n))
      (do-children (c e) (if (and (< i n) (eq (shown-part c) (svref parts i))) (incf i) (return-from same-parts-p nil)))
      (= i n))))
(defun asks-pictures-p (style) (flet ((one (s) (and s (let ((c (style-value s "content"))) (and (consp c) (some #'(lambda (x) (and (consp x) (eq (car x) :url))) c)))))) (or (one (style-before style)) (one (style-after style)))))
(defun size-asked (e) (if *picture-size* (multiple-value-list (funcall *picture-size* e)) nil))
(defun look-at-kept (e)				;sets FINE of E and all in it. True if E's fine
  (let ((k (web-document:element-laid e)) (s (element-style e)))
    (cond
      ((or (null s) (eq (style-value s "display") :none)) (and k (eq (kept-style k) s) (eq (kept-stamp k) *stamp*)))	;nothing in it is asked for
      (t (let ((fine (and k (eq (kept-stamp k) *stamp*) (= (kept-seen k) (1- (cdr *stamp*))) (eq (kept-style k) s) (same-parts-p e (kept-parts k)))))
	   (if (picture-p e) (setq fine (and fine (equal (kept-size k) (size-asked e))))
	     (if (control-p e) (setq fine nil)
	       (flet ((one (c) (if (and (element-p c) (not (look-at-kept c))) (setq fine nil)))) (if (or (web-document:element-shadow e) (eq (element-tag e) :slot)) (mapc #'one (web-document:shown-children e)) (do-children (c e) (one c))))))
	   (if k (setf (kept-fine k) fine (kept-seen k) (cdr *stamp*))) fine)))))
(defun counters-now () (cons *quote-depth* (mapcar #'(lambda (c) (cons (car c) (cadr c))) *counters*)))
(defun keep-element (e style)			;called for each that's looked at, before it's known whether it gets a box
  (setf (web-document:element-laid e)
	(make-kept :stamp *stamp* :seen (cdr *stamp*) :style style :size (if (and style (picture-p e)) (size-asked e) nil)
	  :parts (let ((l nil)) (do-children (c e) (push (shown-part c) l)) (coerce (nreverse l) 'simple-vector)))))
(defun box-again (e style into)			;the box it had, or NIL
  (let ((k (and *stamp* (not *letter-apart*) (web-document:element-laid e))))
    (if (and k (kept-fine k) (kept-box k) (eq (kept-style k) style) (eq (kept-how k) (box-kind into)) (equal (kept-counters k) (counters-now)))
      (let ((b (kept-box k))) (setf (box-parent b) into (box-level b) nil (box-apart b) (kept-apart k)) b)
      nil)))
(defun keep-box (e b into before)		;BEFORE: the counters before what's in it
  (if (and *stamp* (not *letter-apart*) (not (member (element-tag e) '(:html :body))) (member (box-kind b) '(:block :flex :grid :table :picture)) (not (asks-pictures-p (box-style b))) (equal before (counters-now)))
    (let ((k (web-document:element-laid e))) (setf (kept-box k) b (kept-how k) (box-kind into) (kept-apart k) (box-apart b) (kept-counters k) before))
    (if *stamp* (setf (kept-box (web-document:element-laid e)) nil))))

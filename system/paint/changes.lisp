;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; What's another in a page's new view: the boxes that have to be drawn again, so that a page that changes a little is drawn a little. And what's still of use of the old one's surfaces. Ours.
(in-package "WEB-PAINT")

(defun same-data (a b)				;numbers, words, texts and lists of them. Of all else, only the same thing is the same
  (loop
    (cond ((eql a b) (return t))
	  ((and (consp a) (consp b)) (if (same-data (car a) (car b)) (setq a (cdr a) b (cdr b)) (return nil)))
	  ((and (stringp a) (stringp b)) (return (string= a b)))
	  ((and (simple-vector-p a) (simple-vector-p b)) (return (and (= (length a) (length b)) (every #'same-data a b))))
	  (t (return nil)))))
(defun same-font (a b) (or (eq a b) (and (eq (font-handle a) (font-handle b)) (eql (font-size a) (font-size b)))))
(defun same-word (a b) (or (eq a b) (and a b (eql (word-wide a) (word-wide b)) (same-data (word-wides a) (word-wides b)) (same-data (word-glyphs a) (word-glyphs b)))))
(defun same-letters (a b)			;of two marks' texts only what they show counts
  (destructuring-bind (font text start end places px base extra &optional hyphen back wide words) a
    (declare (type simple-string text) (type simple-vector places))
    (destructuring-bind (font2 text2 start2 end2 places2 px2 base2 extra2 &optional hyphen2 back2 wide2 words2) b
      (declare (type simple-string text2) (type simple-vector places2))
      (and (eql start start2) (eql end end2) (eql px px2) (eql base base2) (eql extra extra2) (eql hyphen hyphen2) (eql back back2) (eql wide wide2) (same-font font font2) (eq (null words) (null words2))
	   (do ((i start (1+ i))) ((>= i end) t) (if (and (eql (char text i) (char text2 i)) (eql (svref places i) (svref places2 i))) nil (return nil)))
	   (or (null words) (do ((i start (1+ i))) ((>= i end) t) (if (same-word (svref words i) (svref words2 i)) nil (return nil))))))))
(defun same-mark (a b)
  (and (eq (mark-kind a) (mark-kind b)) (eql (mark-left a) (mark-left b)) (eql (mark-top a) (mark-top b)) (eql (mark-right a) (mark-right b)) (eql (mark-bottom a) (mark-bottom b)) (eql (mark-color a) (mark-color b)) (eq (mark-fixed a) (mark-fixed b))
       (same-data (mark-clip a) (mark-clip b)) (same-data (mark-radii a) (mark-radii b)) (if (eq (mark-kind a) :text) (same-letters (mark-data a) (mark-data b)) (same-data (mark-data a) (mark-data b)))))
(defun mark-place (m k)				;the box that it's drawn in, on the page in the screen's dots: (left top right bottom fixed). Letters may reach beyond theirs, and shadows are soft
  (let* ((more (case (mark-kind m) (:text (ceiling (* k (- (mark-bottom m) (mark-top m))) 2)) (:shadow (+ 2 (ceiling (* k (first (mark-data m)))))) (t 1))) (c (mark-clip m)) (l (- (dot (* k (mark-left m))) more)) (tp (- (dot (* k (mark-top m))) more)) (r (+ (dot (* k (mark-right m))) more)) (b (+ (dot (* k (mark-bottom m))) more)))
    (if c (setq l (max l (dot (* k (first c)))) tp (max tp (dot (* k (second c)))) r (min r (dot (* k (third c)))) b (min b (dot (* k (fourth c))))))
    (if (and (< l r) (< tp b)) (list l tp r b (mark-fixed m)) nil)))

(defconstant +most-changes+ 400)		;more than that, and all is drawn again
(defun changed-places (old new)
  "Where NEW, a page's view, isn't as OLD, the one before it: a list of (left top right bottom fixed), in dots of the page; or :ALL, if there's too much of it, or it can't be told."
  (let* ((a (view-marks old)) (b (view-marks new)) (n (length a)) (m (length b)) (k (view-scale new)) (from 0) (end 0) (l nil) (count 0))
    (if (or (/= k (view-scale old)) (/= (view-wide old) (view-wide new)) (/= (view-color old) (view-color new))) (return-from changed-places :all))
    (loop (if (and (< from n) (< from m) (same-mark (aref a from) (aref b from))) (incf from) (return)))
    (loop (if (and (< end (- (min n m) from)) (same-mark (aref a (- n end 1)) (aref b (- m end 1)))) (incf end) (return)))
    (flet ((other (x) (if (> (incf count) +most-changes+) (return-from changed-places :all)) (let ((p (mark-place x k))) (if p (push p l))))
	   (key (x) (list (mark-kind x) (mark-left x) (mark-top x) (mark-right x) (mark-bottom x) (mark-color x))))
      (if (> (abs (- n m)) +most-changes+) (return-from changed-places :all))
      (let ((there (make-hash-table :test #'equal)) (last -1))	;of those between, which are still there, wherever they stand now
	(loop for i from (- n end 1) downto from do (push i (gethash (key (aref a i)) there)))
	(loop for j from from below (- m end) do
	  (let* ((x (aref b j)) (key (key x)) (i (find-if #'(lambda (i) (same-mark (aref a i) x)) (gethash key there))))
	    (cond ((null i) (other x)) (t (setf (gethash key there) (remove i (gethash key there))) (if (> i last) (setq last i) (other x))))))	;what's drawn in another order than before may cover something else
	(maphash #'(lambda (key all) (declare (ignore key)) (dolist (i all) (other (aref a i)))) there)))
    l))
(defun places-in-window (places x y wide high)
  "PLACES, as CHANGED-PLACES gives them, as boxes in a window of WIDE by HIGH dots that shows the page from X Y on: a few that cover them all, NIL if there's nothing to be seen of it, or :ALL if that's most of the window."
  (if (eq places :all) (return-from places-in-window :all))
  (let ((l nil))
    (labels ((size (p) (* (- (third p) (first p)) (- (fourth p) (second p))))
	     (both (p q) (list (min (first p) (first q)) (min (second p) (second q)) (max (third p) (third q)) (max (fourth p) (fourth q))))
	     (put (p) (let ((q (find-if #'(lambda (q) (<= (size (both p q)) (+ (size p) (size q) 4096))) l))) (if q (progn (setq l (remove q l :test #'eq)) (put (both p q))) (push p l)))))	;two that are nearly one
      (dolist (p places)
	(let* ((dx (if (fifth p) 0 x)) (dy (if (fifth p) 0 y)) (a (max 0 (- (first p) dx))) (b (max 0 (- (second p) dy))) (c (min wide (- (third p) dx))) (d (min high (- (fourth p) dy)))) (if (and (< a c) (< b d)) (put (list a b c d)))))
      (loop (if (<= (length l) 8) (return))		;too many: the two that go best together become one
	(let ((best nil) (much nil)) (loop for (p . more) on l do (dolist (q more) (let ((s (- (size (both p q)) (size p) (size q)))) (if (or (null much) (< s much)) (setq much s best (cons p q)))))) (setq l (remove (car best) (remove (cdr best) l :test #'eq) :test #'eq)) (put (both (car best) (cdr best)))))
      (if (> (* 5 (reduce #'+ (mapcar #'size l))) (* 3 wide high)) :all l))))

(defun take-over (old new)
  "What OLD, the view that was shown, has on the screen's side already, and NEW will ask for again, goes to NEW; the rest is given up."
  (let ((used (make-hash-table :test #'eq)) (kept nil))
    (if (eql (view-scale old) (view-scale new))
      (progn
	(loop for m across (view-marks new) do (if (eq (mark-kind m) :picture) (setf (gethash (first (mark-data m)) used) t)))
	(maphash #'(lambda (key v) (declare (ignore key)) (if (hash-table-p v) (setf (gethash v used) t))) (view-scaled new))
	(maphash #'(lambda (key table) (if (and (gethash key used) (null (gethash key (view-made new)))) (progn (setf (gethash key (view-made new)) table) (maphash #'(lambda (place s) (declare (ignore place)) (if (eq s :empty) nil (push s kept))) table)))) (view-made old))
	(setf (view-surfaces new) (append kept (view-surfaces new)))
	(let ((mine (make-hash-table :test #'eq))) (dolist (s kept) (setf (gethash s mine) t)) (setf (view-surfaces old) (remove-if #'(lambda (s) (gethash s mine)) (view-surfaces old))))))
    (setf (view-made old) (make-hash-table :test #'eq)) (forget-view old) nil))

;;; -*- Mode: Lisp; Package: BROWSER -*-
;;; A page's text marked with the mouse, and copied: what CLIM's windows have (clim/marking.lisp), but in the page's order, not straight across: what's beside an article isn't in it. Places are in pixels of the page. Ours
(in-package "BROWSER")

(defstruct (page-text (:include clim::piece-of-text) (:constructor new-page-text (clim::string clim::x1 clim::y1 clim::x2 clim::y2 clim::base clim::at whole start))) whole start)	;WHOLE: all the text of its block, that it's a part of from START on
(defun texts-of (view)				;in the order they're painted, which is the page's but for what's placed elsewhere
  (let ((l nil))
    (loop for m across (web-paint:view-marks view) do
      (if (and (eq (web-paint:mark-kind m) :text) (not (web-paint:mark-fixed m)))
	(destructuring-bind (font text start end places px base extra &optional hyphen back broad words) (web-paint:mark-data m)
	  (declare (ignore font hyphen words))
	  (let ((clip (web-paint:mark-clip m)) (x (/ px 64.0)) (part (subseq text start end)))
	    (if (and (< start end) (or (null clip) (and (< (first clip) (web-paint:mark-right m)) (> (third clip) (web-paint:mark-left m)) (< (second clip) (web-paint:mark-bottom m)) (> (fourth clip) (web-paint:mark-top m)))))
	      (let* ((start start) (places places) (back back) (extra (or extra 0)) (at #'(lambda (n) (let ((w (+ (- (svref places (+ start n)) (svref places start)) (* extra (count #\Space part :end n))))) (/ (if back (- broad w) w) 64.0)))))
		(push (new-page-text part x (web-paint:mark-top m) (+ x (max (funcall at 0) (funcall at (- end start)))) (web-paint:mark-bottom m) base at text start) l)))))))
    (nreverse l)))
(defvar *texts* nil)				;of the view asked for last: (view . texts)
(defun page-texts (s) (let ((v (slot-value s 'view)) (old *texts*)) (cond ((null v) nil) ((and old (eq (car old) v)) (cdr old)) (t (let ((l (texts-of v))) (setq *texts* (cons v l)) l)))))

(defun view-size (s) (float (web-paint:view-scale (slot-value s 'view)) 1.0))
(defmethod clim::marks-text-p ((s page-pane)) (and (slot-value s 'view) t))
(defmethod clim::click-there-p ((s page-pane) x y) (link-at s x y))
(defmethod clim::mark-ink ((s page-pane)) (clim::faded (make-rgb-color 0.15 0.45 1.0) 0.3))	;it's over the letters
(defmethod clim::where-written ((s page-pane) x y) (multiple-value-bind (px py) (clim::in-picture s x y) (let ((k (view-size s))) (values (/ (+ px (slot-value s 'x)) k) (/ (+ py (slot-value s 'y)) k)))))
(defmethod clim::where-seen ((s page-pane) x y)
  (let ((k (view-size s)) (p (clim::port-scale (port s)))) (multiple-value-bind (a b) (bounding-rectangle* (sheet-region s)) (values (+ a (/ (- (* k x) (slot-value s 'x)) p)) (+ b (/ (- (* k y) (slot-value s 'y)) p))))))
(defmethod clim::written-in ((s page-pane) y1 y2) (if y1 (remove-if-not #'(lambda (p) (and (< (page-text-y1 p) y2) (> (page-text-y2 p) y1))) (page-texts s)) (page-texts s)))

(defun in-lines (parts)				;(text from to), in order: those that follow each other on a line together
  (let ((out nil) (before nil))
    (dolist (q parts (nreverse (mapcar #'reverse out))) (let ((p (first q))) (if (and before (< (abs (- (page-text-base p) (page-text-base before))) 3)) (push q (car out)) (push (list q) out)) (setq before p)))))
(defmethod clim::all-parts ((s page-pane)) (in-lines (mapcar #'(lambda (p) (list p 0 (length (page-text-string p)))) (page-texts s))))
(defun nearest-text (texts x y)
  (let ((best nil) (far nil))
    (dolist (p texts best)
      (flet ((off (v low high) (cond ((< v low) (- low v)) ((> v high) (- v high)) (t 0)))) (let ((d (+ (* 20 (off y (page-text-y1 p) (page-text-y2 p))) (off x (page-text-x1 p) (page-text-x2 p))))) (if (or (null far) (< d far)) (setq best p far d)))))))
(defmethod clim::parts-between ((s page-pane) x1 y1 x2 y2)
  (let* ((texts (page-texts s)) (p (nearest-text texts x1 y1)) (q (nearest-text texts x2 y2)))
    (if (null p) nil
      (let ((c (clim::character-at s p x1)) (d (clim::character-at s q x2)) (i (position p texts :test #'eq)) (j (position q texts :test #'eq)))
	(if (or (> i j) (and (= i j) (> c d))) (progn (rotatef p q) (rotatef c d) (rotatef i j)))
	(in-lines (remove-if #'(lambda (q) (>= (second q) (third q))) (loop for k from i to j for text in (nthcdr i texts) collect (list text (if (= k i) c 0) (if (= k j) d (length (page-text-string text)))))))))))
(defmethod clim::text-of-parts ((s page-pane) lines)	;a paragraph is one line, however it was broken
  (let ((out (make-string-output-stream)) (before nil) (to nil))
    (dolist (q (sort-pieces (apply #'append lines)))
      (let* ((p (first q)) (from (+ (page-text-start p) (second q))))
	(if before
	  (cond ((and (eq (page-text-whole p) (page-text-whole before)) (>= from to)) (let ((gap (subseq (page-text-whole p) to from))) (cond ((find #\Newline gap) (terpri out)) ((or (find #\Space gap) (find #\Tab gap)) (write-char #\Space out)))))
		((< (abs (- (page-text-base p) (page-text-base before))) 3) (write-char #\Tab out))
		(t (terpri out) (if (> (- (page-text-y1 p) (page-text-y2 before)) (* 0.3 (- (page-text-y2 p) (page-text-y1 p)))) (terpri out)))))
	(write-string (page-text-string p) out :start (second q) :end (third q)) (setq before p to (+ (page-text-start p) (third q)))))
    (get-output-stream-string out)))
(defun sort-pieces (l)				;pieces of the same block come in the text's order, where some of it runs the other way
  (let ((out nil)) (loop (if (null l) (return (nreverse out))) (let* ((whole (page-text-whole (first (car l)))) (n (or (position-if-not #'(lambda (q) (eq (page-text-whole (first q)) whole)) l) (length l)))) (dolist (q (stable-sort (subseq l 0 n) #'< :key #'(lambda (q) (page-text-start (first q))))) (push q out)) (setq l (nthcdr n l))))))

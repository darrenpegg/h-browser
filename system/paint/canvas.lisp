;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; Marks drawn into an array of pixels, by the processor alone: for tests, and wherever there's no window. Right rather than fast. Ours.
(in-package "WEB-PAINT")

(defstruct (canvas (:copier nil) (:constructor new-canvas (wide high dots))) (wide 0 :type fixnum) (high 0 :type fixnum) (dots nil :type (simple-array (unsigned-byte 32) (*))))	;DOTS: #xRRGGBB, a row after another
(defun make-canvas (wide high &optional (color #xffffff)) (new-canvas wide high (make-array (* wide high) :element-type '(unsigned-byte 32) :initial-element color)))
(defvar *letter-shape* nil)			;(font code) -> width, height, left, top and an array of octets: how much of each dot is covered; or NIL
(declaim (inline mixed))
(defun mixed (under color part)			;PART: of 255
  (declare (fixnum under color part))
  (flet ((one (u c) (declare (fixnum u c)) (let ((v (+ (* u (- 255 part)) (* c part) 127))) (declare (fixnum v)) (floor v 255))))
    (logior (ash (one (logand 255 (ash under -16)) (logand 255 (ash color -16))) 16) (ash (one (logand 255 (ash under -8)) (logand 255 (ash color -8))) 8) (one (logand 255 under) (logand 255 color)))))
(defun map-dots (f canvas m)			;F of the canvas's array, and each dot's index and place, of those that the mark could touch
  (let* ((c (mark-clip m)) (l (max 0 (floor (mark-left m)))) (tp (max 0 (floor (mark-top m)))) (r (min (canvas-wide canvas) (ceiling (mark-right m)))) (b (min (canvas-high canvas) (ceiling (mark-bottom m)))))
    (if c (setq l (max l (floor (first c))) tp (max tp (floor (second c))) r (min r (ceiling (third c))) b (min b (ceiling (fourth c)))))
    (loop for y from tp below b do (loop for x from l below r do (funcall f (canvas-dots canvas) (+ x (* y (canvas-wide canvas))) x y)))))
(defun box-cover (x y l tp r b radii)		;how much of the dot at X Y is in the box: 0 to 1
  (let ((w (- (min r (+ x 1)) (max l x))) (h (- (min b (+ y 1)) (max tp y))))
    (cond ((or (<= w 0) (<= h 0)) 0)
	  ((or (null radii) (not (corner-p x y l tp r b radii))) (* w h))
	  (t (let ((n 0)) (dotimes (i 4) (dotimes (j 4) (if (in-round-p (+ x 0.125 (* i 0.25)) (+ y 0.125 (* j 0.25)) l tp r b radii) (incf n)))) (/ n 16.0))))))
(defun corner-p (x y l tp r b radii)
  (destructuring-bind (a c d e) radii (or (and (< x (+ l (car a))) (< y (+ tp (cdr a)))) (and (> (1+ x) (- r (car c))) (< y (+ tp (cdr c)))) (and (> (1+ x) (- r (car d))) (> (1+ y) (- b (cdr d)))) (and (< x (+ l (car e))) (> (1+ y) (- b (cdr e)))))))
(defun in-round-p (x y l tp r b radii)
  (and (<= l x r) (<= tp y b)
       (destructuring-bind (a c d e) radii
	 (flet ((out (p cx cy inside) (and inside (> (car p) 0) (> (cdr p) 0) (let ((u (/ (- x cx) (car p))) (v (/ (- y cy) (cdr p)))) (> (+ (* u u) (* v v)) 1)))))
	   (not (or (let ((cx (+ l (car a))) (cy (+ tp (cdr a)))) (out a cx cy (and (< x cx) (< y cy)))) (let ((cx (- r (car c))) (cy (+ tp (cdr c)))) (out c cx cy (and (> x cx) (< y cy)))) (let ((cx (- r (car d))) (cy (- b (cdr d)))) (out d cx cy (and (> x cx) (> y cy)))) (let ((cx (+ l (car e))) (cy (- b (cdr e)))) (out e cx cy (and (< x cx) (> y cy))))))))))
(defun shape-cover (x y p)			;of a shape without dents
  (let ((n 0)) (dotimes (i 4) (dotimes (j 4)
    (let ((px (+ x 0.125 (* i 0.25))) (py (+ y 0.125 (* j 0.25))) (up nil) (down nil))
      (do ((q p (cddr q))) ((null q)) (let* ((x0 (first q)) (y0 (second q)) (nx (if (cddr q) (third q) (first p))) (ny (if (cddr q) (fourth q) (second p))) (s (- (* (- nx x0) (- py y0)) (* (- ny y0) (- px x0))))) (cond ((> s 0) (setq up t)) ((< s 0) (setq down t)))))
      (if (not (and up down)) (incf n))))) (/ n 16.0)))
(defun draw-marks (marks canvas)
  (loop for m across marks do (draw-mark m canvas)) canvas)
(defun draw-mark (m canvas)
  (let* ((color (ash (mark-color m) -8)) (alpha (logand 255 (mark-color m))) (l (mark-left m)) (tp (mark-top m)) (r (mark-right m)) (b (mark-bottom m)) (data (mark-data m)) (radii (mark-radii m)))
    (flet ((put (v i k) (if (> k 0) (let ((k (if (>= k 1) alpha (round (* k alpha))))) (setf (aref v i) (if (= k 255) color (mixed (aref v i) color k)))))) (put-color (v i c k) (setf (aref v i) (mixed (aref v i) (ash c -8) (round (* k alpha (logand c 255)) 255)))))
      (ecase (mark-kind m)
	(:fill (if (and (null radii) (integerp l) (integerp tp) (integerp r) (integerp b)) (map-dots #'(lambda (v i x y) (declare (ignore x y)) (put v i 1)) canvas m) (map-dots #'(lambda (v i x y) (put v i (box-cover x y l tp r b radii))) canvas m)))
	(:ring (destructuring-bind (il itp ir ib in) data (map-dots #'(lambda (v i x y) (put v i (- (box-cover x y l tp r b radii) (if (and (< il ir) (< itp ib)) (box-cover x y il itp ir ib in) 0)))) canvas m)))
	(:shape (map-dots #'(lambda (v i x y) (put v i (shape-cover x y data))) canvas m))
	(:shadow (destructuring-bind (blur bl bt br bb &optional inner) data
	  (map-dots #'(lambda (v i x y) (let ((k (if (= blur 0) (if inner (box-cover x y bl bt br bb nil) (box-cover x y (mark-real m 0) (mark-real m 1) (mark-real m 2) (mark-real m 3) radii)) (if inner (soft-cover x y bl bt br bb blur) (soft-cover x y (mark-real m 0) (mark-real m 1) (mark-real m 2) (mark-real m 3) blur))))) (put v i (if inner (- 1 k) (if (and (<= bl x) (< x br) (<= bt y) (< y bb)) 0 k)))))
		    canvas (if (or inner (= blur 0)) m (make-mark :left (- l blur) :top (- tp blur) :right (+ r blur) :bottom (+ b blur) :clip (mark-clip m))))))
	(:shade (destructuring-bind (image x0 y0 w h sx sy &optional (k 1)) data (let ((f (let ((f (shade-function image (/ w k) (/ h k)))) (if (= k 1) f #'(lambda (u q) (funcall f (/ u k) (/ q k))))))) (map-dots #'(lambda (v i x y) (let ((u (- (+ x 0.5) x0)) (q (- (+ y 0.5) y0))) (if sx (setq u (mod u sx))) (if sy (setq q (mod q sy))) (if (and (<= 0 u w) (<= 0 q h)) (put-color v i (funcall f u q) (if radii (box-cover x y l tp r b radii) 1))))) canvas m))))
	(:picture (destructuring-bind (p x0 y0 w h sx sy) data
	  (let* ((pw (picture-wide p)) (ph (picture-high p)) (d (picture-data p))) (if (and (functionp d) (>= w 1) (>= h 1)) (setq pw (max 1 (min 3000 (round w))) ph (max 1 (min 3000 (round h))) d (funcall d pw ph))) (if (arrayp d) (map-dots #'(lambda (v i x y) (let ((u (- (+ x 0.5) x0)) (q (- (+ y 0.5) y0))) (if sx (setq u (mod u sx))) (if sy (setq q (mod q sy))) (if (and (<= 0 u) (< u w) (<= 0 q) (< q h)) (put-color v i (aref d (+ (min (1- pw) (floor (* u pw) w)) (* pw (min (1- ph) (floor (* q ph) h))))) (if radii (box-cover x y l tp r b radii) 1))))) canvas m)))))
	(:text (draw-letters m canvas color alpha data))))))
(defun mark-real (m i) (ecase i (0 (mark-left m)) (1 (mark-top m)) (2 (mark-right m)) (3 (mark-bottom m))))
(defun soft-step (x s) (let* ((z (/ x (* s 1.4142))) (a (abs z)) (k (/ 1 (+ 1 (* 0.47047 a)))) (e (- 1 (* k (+ 0.3480242 (* k (+ -0.0958798 (* k 0.7478556)))) (exp (- (* a a))))))) (* 0.5 (+ 1 (if (< z 0) (- e) e)))))	;Hastings' approximation of the normal distribution
(defun soft-cover (x y l tp r b blur) (let ((s (max 0.1 (/ blur 2.0))) (x (+ x 0.5)) (y (+ y 0.5))) (* (- (soft-step (- x l) s) (soft-step (- x r) s)) (- (soft-step (- y tp) s) (soft-step (- y b) s)))))
(defun draw-letters (m canvas color alpha data)
  (destructuring-bind (font text start end places px base extra &optional hyphen back broad words) data
    (declare (ignore words))
    (let ((clip (mark-clip m)) (add 0) (wide (canvas-wide canvas)) (v (canvas-dots canvas)) (from (svref places start)))
      (flet ((letter (code at)
	       (multiple-value-bind (w h left top shape) (if *letter-shape* (funcall *letter-shape* font code) nil)
		 (if (and w (> w 0)) (let ((x0 (+ (whole at) left)) (y0 (+ base top)))
		   (dotimes (j h) (let ((y (+ y0 j))) (if (and (<= 0 y) (< y (canvas-high canvas)) (or (null clip) (and (<= (second clip) y) (< y (fourth clip)))))
		     (dotimes (i w) (let ((x (+ x0 i)) (k (aref shape (+ i (* j w))))) (if (and (> k 0) (<= 0 x) (< x wide) (or (null clip) (and (<= (first clip) x) (< x (third clip))))) (let ((at (+ x (* y wide)))) (setf (aref v at) (mixed (aref v at) color (floor (* k alpha) 255)))))))))))))))
	(loop for i from start below end do (let ((c (char-code (char text i)))) (if (= c 32) (incf add extra) (if back (letter (unicode:mirrored c) (+ px (- broad (- (svref places (1+ i)) from) add))) (letter c (+ px (- (svref places i) from) add))))))
	(if (eq hyphen t) (letter 45 (if back px (+ px (- (svref places end) from) add))))))))

;;;; Gradients: a function of a place in the box, giving a color as #xRRGGBBAA
(defun stops-of (l long)			;((place . color) ...), all with places: CSS Images 3, 3.4.3
  (let* ((l (mapcar #'(lambda (s) (cons (if (cdr s) (/ (resolve (cdr s) long) (if (= long 0) 1 long)) nil) (car s))) (remove nil l :key #'car))) (most nil))
    (if (null (car (first l))) (setf (car (first l)) 0)) (if (null (car (car (last l)))) (setf (car (car (last l))) 1))
    (dolist (s l) (if (car s) (progn (if (and most (< (car s) most)) (setf (car s) most)) (setq most (car s)))))
    (loop for q on l do (if (null (car (cadr q))) (let* ((n (position-if #'car (cdr q))) (z (if n (car (nth (1+ n) q)) nil)) (a (car (car q)))) (if n (loop for i from 1 to n do (setf (car (nth i q)) (+ a (/ (* i (- z a)) (1+ n)))))))))
    l))
(defun color-at (l k again)
  (let* ((a (car (first l))) (z (car (car (last l)))))
    (if again (if (> z a) (setq k (+ a (mod (- k a) (- z a)))) (setq k z)))
    (cond ((<= k a) (cdr (first l))) ((>= k z) (cdr (car (last l))))
	  (t (loop for (p q) on l while q do (if (< k (car q)) (return (let* ((d (- (car q) (car p))) (u (if (= d 0) 1 (/ (- k (car p)) d))) (c (cdr p)) (e (cdr q)) (a0 (logand c 255)) (a1 (logand e 255)) (al (+ a0 (* u (- a1 a0)))))
		(flet ((part (shift) (let ((x (logand 255 (ash c shift))) (y (logand 255 (ash e shift)))) (if (<= al 0) 0 (max 0 (min 255 (round (/ (+ (* x a0 (- 1 u)) (* y a1 u)) al)))))))) (+ (ash (part -24) 24) (ash (part -16) 16) (ash (part -8) 8) (max 0 (min 255 (round al)))))))) finally (return (cdr (car (last l)))))))))
(defun shade-function (image w h) (multiple-value-bind (f l again) (shade-places image w h) #'(lambda (x y) (color-at l (funcall f x y) again))))
(defun shade-places (image w h)			;a function from a place to how far along the stops it is; the stops, and whether they come again. For a :LINEAR one it's the same step from dot to dot everywhere
  (ecase (car image)
    (:linear (destructuring-bind (again way stops) (cdr image)
      (let* ((angle (if (consp way) (let ((x (cond ((member :left way) -1) ((member :right way) 1) (t 0))) (y (cond ((member :top way) 1) ((member :bottom way) -1) (t 0)))) (if (or (= x 0) (= y 0)) (atan x y) (atan (* x (float h 1.0)) (* y (float w 1.0))))) (* way (/ 3.14159265 180)))) (dx (sin angle)) (dy (- (cos angle))) (long (+ (abs (* w dx)) (abs (* h dy)))) (l (stops-of stops long)))
	(values #'(lambda (x y) (+ 0.5 (/ (+ (* dx (- x (/ w 2))) (* dy (- y (/ h 2)))) (if (= long 0) 1 long)))) l again))))
    (:radial (destructuring-bind (again shape size place stops) (cdr image)
      (let* ((cx (resolve (first place) w)) (cy (resolve (second place) h)) (l cx) (r (- w cx)) (u cy) (d (- h cy)) (circle (eq shape :circle)) (rx 0) (ry 0))
	(flet ((far (a b) (sqrt (float (+ (* a a) (* b b)) 1.0))))
	  (if (consp size) (setq rx (resolve (first size) w) ry (if (second size) (resolve (second size) h) rx))
	    (let ((near (member size '(:closest-side :closest-corner)))) (setq rx (if near (min (abs l) (abs r)) (max (abs l) (abs r))) ry (if near (min (abs u) (abs d)) (max (abs u) (abs d))))
	      (case size ((:closest-side :farthest-side) (if circle (setq rx (if near (min rx ry) (max rx ry)) ry rx))) (t (if circle (let ((c (if near (min (far l u) (far r u) (far l d) (far r d)) (max (far l u) (far r u) (far l d) (far r d))))) (setq rx c ry c)) (setq rx (* rx 1.41421) ry (* ry 1.41421))))))))
	(let ((l (stops-of stops rx)) (rx (max rx 0.0001)) (ry (max ry 0.0001))) (values #'(lambda (x y) (let ((a (/ (- x cx) rx)) (b (/ (- y cy) ry))) (sqrt (float (+ (* a a) (* b b)) 1.0)))) l again)))))
    (:conic (destructuring-bind (again from place stops) (cdr image)
      (let* ((cx (resolve (first place) w)) (cy (resolve (second place) h)) (l (stops-of stops 1))) (values #'(lambda (x y) (mod (- (/ (atan (float (- x cx) 1.0) (float (- cy y) 1.0)) 6.2831853) (/ from 360)) 1)) l again))))))

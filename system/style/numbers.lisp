;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; Numbers with their units, and calc() and what goes with it. Written from CSS Values, level 4 (W3C's draft). Ours.
;;; A number is a real. One with a unit is (UNIT . X), as (:EM . 2) or (:PERCENT . 50). A calculation is (:CALC OPERATION A ...), its leaves such numbers.
;;; What a unit is worth isn't known until an element's font is; COMPUTED-LENGTH makes pixels of all but percentages, which wait for layout: RESOLVE.
(in-package "WEB-STYLE")

(know :px :cm :mm :q :in :pt :pc :em :rem :ex :rex :ch :rch :cap :ic :lh :rlh :vw :vh :vi :vb :vmin :vmax :svw :svh :lvw :lvh :dvw :dvh :svi :svb :lvi :lvb :dvi :dvb :svmin :svmax :lvmin :lvmax :dvmin :dvmax :cqw :cqh :cqi :cqb :cqmin :cqmax
      :deg :grad :rad :turn :s :ms :hz :khz :dpi :dpcm :dppx :x :fr :calc :min :max :clamp :round :mod :rem :abs :sign :sin :cos :tan :asin :acos :atan :atan2 :pow :sqrt :hypot :log :exp :e :pi :infinity :nan :nearest :up :down :to-zero :none :auto)
(defun unit-type (u)
  (case u ((:px :cm :mm :q :in :pt :pc :em :rem :ex :rex :ch :rch :cap :ic :lh :rlh :vw :vh :vi :vb :vmin :vmax :svw :svh :lvw :lvh :dvw :dvh :svi :svb :lvi :lvb :dvi :dvb :svmin :svmax :lvmin :lvmax :dvmin :dvmax :cqw :cqh :cqi :cqb :cqmin :cqmax) :length)
    ((:deg :grad :rad :turn) :angle) ((:s :ms) :time) ((:hz :khz) :frequency) ((:dpi :dpcm :dppx :x) :resolution) (:fr :flex) (:percent :percentage) (t nil)))
(defun plain (u x)				;units that are always worth the same, in one unit of their kind: pixels, degrees, seconds, hertz, dots in a pixel
  (case u ((:px :deg :s :hz :dppx) (cons u x)) (:in (cons :px (* x 96.0))) (:cm (cons :px (* x 37.795277))) (:mm (cons :px (* x 3.7795277))) (:q (cons :px (* x 0.9448819))) (:pt (cons :px (* x 1.3333334))) (:pc (cons :px (* x 16.0)))
    (:grad (cons :deg (* x 0.9))) (:rad (cons :deg (* x 57.29578))) (:turn (cons :deg (* x 360.0))) (:ms (cons :s (/ x 1000.0))) (:khz (cons :hz (* x 1000.0))) (:dpi (cons :dppx (/ x 96.0))) (:dpcm (cons :dppx (/ x 37.795277))) (:x (cons :dppx x)) (t (cons u x))))
(defun amount-p (v) (and (consp v) (realp (cdr v))))

(defconstant +huge+ 1.0e30)
(defun held (x) (cond ((integerp x) (max (min x 1000000000000) -1000000000000)) ((< x -1.0e30) (- +huge+)) ((> x 1.0e30) +huge+) (t x)))
(defun divided (a b) (cond ((zerop b) (cond ((zerop a) 0) ((plusp a) +huge+) (t (- +huge+)))) (t (held (/ (float a 1.0f0) b)))))

;;; A calculation's read into a tree and its kind: :NUMBER, :LENGTH, :ANGLE .... :PERCENTAGE goes together with whatever PERCENT says it's a part of.
(defvar *percent* nil)				;:LENGTH, say, where 50% is a length
(defun kinds-together (a b) (cond ((eq a b) a) ((and *percent* (eq a :percentage) (eq b *percent*)) b) ((and *percent* (eq b :percentage) (eq a *percent*)) a) (t nil)))
(defun fold (op args)				;done now if it can be
  (cond ((every #'realp args) (operate op args))
	((and (member op '(:+ :min :max :round :mod :rem :hypot :abs)) (every #'amount-p args) (every #'(lambda (a) (eq (car a) (car (car args)))) args)) (cons (car (car args)) (operate op (mapcar #'cdr args))))
	((and (eq op :*) (realp (first args)) (amount-p (second args))) (cons (car (second args)) (held (* (first args) (cdr (second args))))))
	((and (eq op :*) (realp (second args))) (fold :* (list (second args) (first args))))
	(t (list* :calc op args))))
(defun whole-part (x) (if (integerp x) x (if (< (abs x) 1.0e9) (floor x) x)))
(defun operate (op args)
  (let ((a (first args)) (b (second args)))
    (flet ((near (a b f) (if (zerop b) 0 (let ((q (divided a b))) (if (>= (abs q) 1.0e9) a (held (* (funcall f q) b))))))) 
      (held (case op (:+ (reduce #'+ args)) (:* (* a b)) (:min (reduce #'min args)) (:max (reduce #'max args)) (:abs (abs a)) (:sign (cond ((plusp a) 1) ((minusp a) -1) (t 0)))
	      (:round (near a b #'(lambda (q) (floor (+ q 0.5))))) (:up (near a b #'ceiling)) (:down (near a b #'floor)) (:to-zero (near a b #'truncate))
	      (:mod (if (zerop b) 0 (- a (near a b #'floor)))) (:rem (if (zerop b) 0 (- a (near a b #'truncate))))
	      (:hypot (sqrt (float (reduce #'+ (mapcar #'(lambda (x) (* x x)) args)) 1.0f0))) (:sqrt (if (minusp a) 0 (sqrt (float a 1.0f0)))) (:pow (power-of a b)) (:exp (if (> a 69) +huge+ (exp (float a 1.0f0)))) (:log (if (plusp a) (if b (/ (log (float a 1.0f0)) (log (float b 1.0f0))) (log (float a 1.0f0))) (- +huge+)))
	      (:sin (sin (float a 1.0f0))) (:cos (cos (float a 1.0f0))) (:tan (tan (float a 1.0f0))) (t 0))))))
(defun power-of (a b) (cond ((and (integerp b) (<= 0 b 20)) (expt a b)) ((zerop a) 0) ((minusp a) 0) (t (let ((l (* b (log (float a 1.0f0))))) (if (> l 69) +huge+ (exp l))))))

(defun no-spaces (l) (remove :space l :key #'part-kind))
(defun read-sum (l)				;the values L -> tree and kind; NIL if it's wrong
  (let ((l (trimmed l)) (sum nil) (kind nil) (sign 1) (term nil) (first t))
    (labels ((end () (multiple-value-bind (tree k) (read-product (nreverse term)) (if (null k) (return-from read-sum (values nil nil))) (let ((tree (if (= sign 1) tree (fold :* (list -1 tree))))) (if first (setq sum tree kind k first nil) (progn (setq kind (kinds-together kind k)) (if (null kind) (return-from read-sum (values nil nil))) (setq sum (fold :+ (list sum tree))))))) (setq term nil)))
      (loop
	(if (null l) (return))
	(let ((p (car l)))
	  (if (and (eq (part-kind p) :mark) (member (part-word p) '(#\+ #\-)))
	    (progn (if (not (and term (eq (part-kind (car term)) :space) (cdr l) (eq (part-kind (cadr l)) :space))) (return-from read-sum (values nil nil))) (end) (setq sign (if (eql (part-word p) #\+) 1 -1)))
	    (push p term)) (pop l)))
      (end) (values sum kind))))
(defun trimmed (l) (loop (if (and l (eq (part-kind (car l)) :space)) (pop l) (return))) (if (and l (eq (part-kind (car (last l))) :space)) (reverse (trimmed (reverse l))) l))
(defun read-product (l)
  (let ((l (no-spaces l)) (tree nil) (kind nil))
    (if (null l) (return-from read-product (values nil nil)))
    (multiple-value-setq (tree kind) (read-one (pop l)))
    (loop
      (if (or (null kind) (null l)) (return))
      (let ((op (pop l)))
	(if (or (null l) (not (eq (part-kind op) :mark)) (not (member (part-word op) '(#\* #\/)))) (return-from read-product (values nil nil)))
	(multiple-value-bind (b k) (read-one (pop l))
	  (cond ((null k) (return-from read-product (values nil nil)))
		((eql (part-word op) #\*) (cond ((eq k :number)) ((eq kind :number) (setq kind k)) (t (return-from read-product (values nil nil)))) (setq tree (fold :* (list tree b))))
		((eq k :number) (setq tree (if (realp b) (fold :* (list tree (divided 1 b))) (list :calc :/ tree b))))
		((and (eq k kind) (amount-p tree) (amount-p b) (eq (car tree) (car b))) (setq kind :number tree (divided (cdr tree) (cdr b))))
		((eq k kind) (setq kind :number tree (list :calc :/ tree b)))
		(t (return-from read-product (values nil nil)))))))
    (values tree kind)))
(defun read-one (p)				;one value -> tree and kind
  (case (part-kind p)
    (:number (values (part-number p) :number)) (:percentage (values (cons :percent (part-number p)) :percentage))
    (:dimension (let ((k (unit-type (part-word p)))) (if k (values (plain (part-word p) (part-number p)) k) (values nil nil))))
    (:paren (read-sum (part-content p)))
    (:ident (case (part-word p) (:e (values 2.7182817 :number)) (:pi (values 3.1415927 :number)) (:infinity (values +huge+ :number)) (:nan (values 0 :number)) (t (if (string-equal (part-text p) "-infinity") (values (- +huge+) :number) (values nil nil)))))
    (:function (read-function p)) (t (values nil nil))))
(defun math-p (p) (and (eq (part-kind p) :function) (member (part-word p) '(:calc :min :max :clamp :round :mod :rem :abs :sign :sin :cos :tan :asin :acos :atan :atan2 :pow :sqrt :hypot :log :exp)) t))
(defun read-function (p)
  (let* ((op (part-word p)) (way :round) (args (commas (part-content p))) (n 0) (trees nil) (kind nil))
    (if (not (math-p p)) (return-from read-function (values nil nil)))
    (if (and (eq op :round) (car args) (member (part-word (car (car args))) '(:nearest :up :down :to-zero))) (let ((w (part-word (car (pop args))))) (setq way (if (eq w :nearest) :round w))))
    (if (and (eq op :clamp) (= (length args) 3))
      (let ((low (and (null (cdr (trimmed (first args)))) (first args) (eq (part-word (car (first args))) :none))) (high (and (third args) (null (cdr (trimmed (third args)))) (eq (part-word (car (third args))) :none))))
	(if (or low high) (return-from read-function (multiple-value-bind (v k) (read-sum (second args)) (if (null k) (values nil nil) (multiple-value-bind (e ek) (if (and low high) (values nil k) (read-sum (if low (third args) (first args)))) (let ((k (if ek (kinds-together k ek) nil))) (cond ((null k) (values nil nil)) ((null e) (values v k)) (t (values (fold (if low :min :max) (list v e)) k)))))))))))
    (dolist (a args) (multiple-value-bind (tree k) (read-sum a) (setq kind (if (null k) nil (if (= n 0) k (if (or (eq op :atan2) (null kind)) (and kind (kinds-together kind k)) (kinds-together kind k))))) (if (null kind) (return-from read-function (values nil nil))) (push tree trees) (incf n)))
    (setq trees (nreverse trees))
    (flet ((many (a &optional (b a)) (if (not (<= a n b)) (return-from read-function (values nil nil)))) (numbers () (if (not (and (eq kind :number) (every #'realp trees))) (return-from read-function (values nil nil)))))
      (ecase op
	(:calc (many 1) (values (first trees) kind)) ((:min :max) (many 1 4000) (values (if (= n 1) (first trees) (fold op trees)) kind)) (:hypot (many 1 4000) (values (fold op trees) kind))
	(:clamp (many 3) (values (fold :max (list (first trees) (fold :min (list (second trees) (third trees))))) kind))
	(:round (many 1 2) (if (and (= n 1) (not (eq kind :number))) (return-from read-function (values nil nil))) (values (let ((l (if (= n 1) (list (first trees) 1) trees))) (if (and (every #'amount-p l) (eq (car (first l)) (car (second l)))) (cons (car (first l)) (operate way (mapcar #'cdr l))) (fold way l))) kind))
	((:mod :rem) (many 2) (values (fold op trees) kind)) (:abs (many 1) (values (fold op trees) kind)) (:sign (many 1) (if (amount-p (first trees)) (values (operate :sign (list (cdr (first trees)))) :number) (values (fold op trees) :number)))
	((:sin :cos :tan) (many 1) (let ((x (first trees))) (cond ((and (eq kind :angle) (amount-p x)) (values (operate op (list (/ (cdr x) 57.29578))) :number)) ((realp x) (values (operate op (list x)) :number)) (t (values nil nil)))))
	((:asin :acos :atan) (many 1) (numbers) (let ((x (first trees))) (values (cons :deg (* 57.29578 (ecase op (:asin (asin (float (max -1 (min 1 x)) 1.0f0))) (:acos (acos (float (max -1 (min 1 x)) 1.0f0))) (:atan (atan (float x 1.0f0)))))) :angle)))
	(:atan2 (many 2) (let ((a (first trees)) (b (second trees))) (if (and (amount-p a) (amount-p b) (eq (car a) (car b))) (setq a (cdr a) b (cdr b))) (if (and (realp a) (realp b)) (values (cons :deg (* 57.29578 (atan (float a 1.0f0) (float b 1.0f0)))) :angle) (values nil nil))))
	((:pow) (many 2) (numbers) (values (operate op trees) :number)) ((:sqrt :exp) (many 1) (numbers) (values (operate op trees) :number)) (:log (many 1 2) (numbers) (values (operate op trees) :number))))))

;;;; What a property asks for: one value as a number, a length .... NIL if it isn't
(defun a-number (p) (case (part-kind p) (:number (part-number p)) (:function (multiple-value-bind (x k) (read-function p) (if (and (eq k :number) (realp x)) x nil))) (t nil)))
(defun a-whole (p) (let ((x (a-number p))) (cond ((null x) nil) ((integerp x) x) ((eq (part-kind p) :function) (floor (+ x 0.5))) (t nil))))
(defun a-size (p kind percent)			;of KIND; percentages too if PERCENT
  (let ((kinded (part-kind p)))
    (cond ((eq kinded :dimension) (let ((u (part-word p))) (if (eq (unit-type u) kind) (plain u (part-number p)) nil)))
	  ((eq kinded :percentage) (if percent (cons :percent (part-number p)) nil))
	  ((eq kinded :number) (if (and (eql (part-number p) 0) (eq kind :length)) (cons :px 0) nil))
	  ((eq kinded :function) (let ((*percent* (if percent kind nil))) (multiple-value-bind (x k) (read-function p) (if (or (eq k kind) (and percent (eq k :percentage))) x nil))))
	  (t nil))))
(defun a-length (p) (a-size p :length nil)) (defun a-length-or-percent (p) (a-size p :length t))
(defun an-angle (p) (let ((x (a-size p :angle nil))) (if (amount-p x) (cdr x) nil)))
(defun a-time (p) (let ((x (a-size p :time nil))) (if (amount-p x) (cdr x) nil)))
(defun below-zero-p (v) (and (amount-p v) (minusp (cdr v))))	;a calculation is held to its range later

;;;; Pixels. What's known when an element's style is made:
(defvar *em* 16.0) (defvar *root-em* 16.0) (defvar *line* 19.2) (defvar *root-line* 19.2) (defvar *view-wide* 1000.0) (defvar *view-high* 800.0)
(defvar *letters* nil)				;a function: what's asked, :EX :CH :CAP :IC, and gives a part of the font's size, or NIL; the page layer puts it here
(defun letter-part (what other) (or (and *letters* (funcall *letters* what)) other))
(defun pixels-of (u x)
  (* x (case u (:px 1) (:em *em*) (:rem *root-em*) (:ex (* *em* (letter-part :ex 0.5))) (:ch (* *em* (letter-part :ch 0.5))) (:cap (* *em* (letter-part :cap 0.7))) (:ic *em*) (:rex (* *root-em* 0.5)) (:rch (* *root-em* 0.5)) (:lh *line*) (:rlh *root-line*)
	 ((:vw :vi :svw :lvw :dvw :svi :lvi :dvi :cqw :cqi) (* 0.01 *view-wide*)) ((:vh :vb :svh :lvh :dvh :svb :lvb :dvb :cqh :cqb) (* 0.01 *view-high*)) ((:vmin :svmin :lvmin :dvmin :cqmin) (* 0.01 (min *view-wide* *view-high*))) ((:vmax :svmax :lvmax :dvmax :cqmax) (* 0.01 (max *view-wide* *view-high*))) (t 1))))
(defun computed-length (v)
  "V with pixels for all its units: a number of pixels, (:PERCENT . X), or a calculation of such."
  (cond ((realp v) v) ((amount-p v) (if (eq (car v) :percent) v (pixels-of (car v) (cdr v))))
	((and (consp v) (eq (car v) :calc)) (let ((args (mapcar #'computed-length (cddr v)))) (if (every #'realp args) (if (eq (second v) :/) (divided (first args) (second args)) (operate (second v) args)) (list* :calc (second v) args))))
	(t v)))
(defun resolve (v whole)
  "The pixels of a computed length V, where percentages are of WHOLE."
  (cond ((realp v) v) ((amount-p v) (* (cdr v) whole 0.01)) (t (let ((args (mapcar #'(lambda (a) (resolve a whole)) (cddr v)))) (if (eq (second v) :/) (divided (first args) (second args)) (operate (second v) args))))))
(defun percent-in-p (v) (and (consp v) (or (eq (car v) :percent) (and (eq (car v) :calc) (some #'percent-in-p (cddr v))))))

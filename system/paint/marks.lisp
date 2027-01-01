;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; From boxes to marks, in the order they're drawn. Written from CSS 2.2, chapters 8.5, 11, 14, 16.3 and appendix E, CSS Backgrounds and Borders 3, CSS Images 3 and CSS Text Decoration 3 (W3C). Ours.
(in-package "WEB-PAINT")

(defstruct (mark (:copier nil)) kind (left 0) (top 0) (right 0) (bottom 0) (color 0) data clip fixed radii)
;;; In pixels of the page. KIND is
;;;   :FILL     a box of COLOR, its corners rounded by RADII: four of (across . down), from the left top one on, or NIL
;;;   :RING     what's between the box and one within it. DATA: (left top right bottom radii) of the inner one
;;;   :SHAPE    DATA: the corners x y x y ... of a shape without dents
;;;   :TEXT     DATA: (font text start end places x baseline space letter): PLACES in 64ths of a pixel, of which the one at START is X; SPACE is what each blank gets more
;;;   :SHADE    DATA: a gradient, as WEB-STYLE has it, over (x y wide high), which is repeated every (x-step y-step)
;;;   :PICTURE  DATA: (picture x y wide high x-step y-step): repeated from there, unless the steps are NIL
;;;   :SHADOW   DATA: (blur left top right bottom): a box of COLOR with soft edges, seen only outside the box in DATA, or inside it if INNER is there as a sixth
;;; COLOR is #xRRGGBBAA. CLIP: (left top right bottom) or NIL. FIXED: it stays where it is when the page is scrolled
(defstruct (picture (:copier nil)) (wide 0) (high 0) data drawing again source tree)	;SOURCE: what a drawing was read from. TREE: see DRAWING-TREE. AGAIN: a function of a width and a height, that gives the picture as it is when it fills them: a drawing isn't always stretched. DATA: its dots, #xRRGGBBAA each, or a function of a width and a height that gives so many of them. DRAWING: one of outlines, as sharp in any size, if it's that
(defun picture-told (p)				;as *PICTURE-SIZE* has it: a width, a height and a proportion, which a drawing needn't all have
  (let ((l (if (picture-drawing p) (funcall (picture-again p) nil nil) nil))) (if l (destructuring-bind (w h r &rest more) l (declare (ignore more)) (if (or w h r) (values w h (or r :none)) (values nil nil :none))) (values (picture-wide p) (picture-high p)))))
(defun picture-filling (p w h) (if (and (picture-drawing p) (> w 0) (> h 0)) (funcall (picture-again p) w h) p))
(defvar *picture-room* nil)			;(width high) of the box that a picture's asked for: one that's in the page itself is made to fit
(defvar *picture-of* nil)			;an element, or an address -> PICTURE, or NIL if there's none, or not yet
(defvar *marks* nil) (defvar *clip* nil) (defvar *fixed* nil) (defvar *part* 1) (defvar *order* 0)
(declaim (inline whole))
(defun whole (u) (ash (+ (the fixnum u) 32) -6))	;64ths -> the nearest pixel
(defun fainter (color) (if (eql *part* 1) color (logior (logand color #xffffff00) (round (* (logand color 255) *part*)))))
(defun add (kind left top right bottom color &optional data radii)
  (if (or (and *clip* (or (>= left (third *clip*)) (>= top (fourth *clip*)) (<= right (first *clip*)) (<= bottom (second *clip*))))) nil
    (push (make-mark :kind kind :left left :top top :right right :bottom bottom :color (fainter color) :data data :radii radii :clip *clip* :fixed *fixed*) *marks*)))
(defun narrower (clip l tp r b) (if clip (list (max l (first clip)) (max tp (second clip)) (min r (third clip)) (min b (fourth clip))) (list l tp r b)))
(defun seen-p (color) (/= 0 (logand color 255)))
(defmacro value (box name) `(style-value (box-style ,box) ,name))

;;;; Backgrounds and borders
(defun corners-of (s w h)			;in pixels, made smaller if they don't fit: 5.5
  (let ((l nil) (some nil))
    (macrolet ((one (name) `(let ((v (style-value s ,name))) (if (or (eql v 0) (null v)) (push (cons 0 0) l) (let* ((two (if (and (consp v) (not (keywordp (car v)))) v (list v v))) (a (max 0 (resolve (first two) w))) (b (max 0 (resolve (second two) h)))) (if (and (> a 0) (> b 0)) (setq some t)) (push (cons a b) l))))))
      (one "border-top-left-radius") (one "border-top-right-radius") (one "border-bottom-right-radius") (one "border-bottom-left-radius"))
    (if (not some) nil
      (destructuring-bind (a b c d) (nreverse l)
	(let ((k 1)) (flet ((fit (sum room) (if (> sum room) (setq k (min k (/ room sum)))))) (fit (+ (car a) (car b)) w) (fit (+ (car d) (car c)) w) (fit (+ (cdr a) (cdr d)) h) (fit (+ (cdr b) (cdr c)) h))
	  (if (= k 1) (list a b c d) (mapcar #'(lambda (p) (cons (* k (car p)) (* k (cdr p)))) (list a b c d))))))))
(defun inner-corners (radii l tp r b) (if (null radii) nil (flet ((less (p x y) (let ((u (- (car p) x)) (v (- (cdr p) y))) (if (and (> u 0) (> v 0)) (cons u v) (cons 0 0))))) (destructuring-bind (a c d e) radii (list (less a l tp) (less c r tp) (less d r b) (less e l b))))))
(defun shade (color how)			;the lighter and darker sides of a border that seems to stand out
  (let ((r (logand 255 (ash color -24))) (g (logand 255 (ash color -16))) (b (logand 255 (ash color -8))) (a (logand color 255))) (flet ((to (x) (if (eq how :dark) (if (< (max r g b) 24) (+ x 0) (floor (* x 2) 3)) (if (< (max r g b) 24) (+ x 84) x)))) (+ (ash (to r) 24) (ash (to g) 16) (ash (to b) 8) a))))
(defun paint-edge (side style color l tp r b il itp ir ib)	;one side of a border: between the outer box and the inner one
  (let ((wide (case side (0 (- itp tp)) (1 (- r ir)) (2 (- b ib)) (t (- il l)))))
    (if (or (<= wide 0) (not (seen-p color)) (member style '(:none :hidden))) nil
      (flet ((band (from to color)		;a part of its width, from 0 on the outside to 1
	       (flet ((at (a z k) (+ a (* (- z a) k))))
		 (let ((l0 (at l il from)) (l1 (at l il to)) (t0 (at tp itp from)) (t1 (at tp itp to)) (r0 (at r ir from)) (r1 (at r ir to)) (b0 (at b ib from)) (b1 (at b ib to)))
		   (let ((p (case side (0 (list l0 t0 r0 t0 r1 t1 l1 t1)) (1 (list r0 t0 r0 b0 r1 b1 r1 t1)) (2 (list r0 b0 l0 b0 l1 b1 r1 b1)) (t (list l0 b0 l0 t0 l1 t1 l1 b1)))))
		     (if (case side (0 (and (= l0 l1) (= r0 r1))) (2 (and (= l0 l1) (= r0 r1))) (t (and (= t0 t1) (= b0 b1))))
		       (case side (0 (add :fill l0 t0 r0 t1 color)) (1 (add :fill r1 t0 r0 b0 color)) (2 (add :fill l0 b1 r0 b0 color)) (t (add :fill l0 t0 l1 b0 color)))
		       (add :shape (min l0 l1) (min t0 t1) (max r0 r1) (max b0 b1) color p)))))))
	(case style
	  ((:dashed :dotted)
	   (let* ((dot (eq style :dotted)) (across (or (= side 0) (= side 2))) (a (if across l tp)) (z (if across r b)) (long (- z a)) (one (if dot wide (* wide (if (> wide 2) 2 3)))) (many (max 1 (floor (+ long one) (* 2 one)))) (step (if (> many 1) (/ (- long one) (1- many)) 0)))
	     (dotimes (i (min many 2000)) (let* ((p (+ a (* i step))) (q (+ p one))) (if (= many 1) (setq p a q z)) (let ((x0 (if across p (if (= side 3) l ir))) (x1 (if across q (if (= side 3) il r))) (y0 (if across (if (= side 0) tp ib) p)) (y1 (if across (if (= side 0) itp b) q))) (add :fill x0 y0 x1 y1 color nil (if (and dot (> wide 2)) (let ((h (/ wide 2))) (make-list 4 :initial-element (cons h h))) nil)))))))
	  (:double (if (< wide 3) (band 0 1 color) (let ((k (/ (floor (+ wide 1) 3) wide))) (band 0 k color) (band (- 1 k) 1 color))))
	  ((:groove :ridge) (let ((out (if (eq (eq style :groove) (or (= side 0) (= side 3))) (shade color :dark) (shade color :light))) (in (if (eq (eq style :groove) (or (= side 0) (= side 3))) (shade color :light) (shade color :dark)))) (band 0 1/2 out) (band 1/2 1 in)))
	  ((:inset :outset) (band 0 1 (if (eq (eq style :inset) (or (= side 0) (= side 3))) (shade color :dark) (shade color :light))))
	  (t (band 0 1 color)))))))
(defun paint-borders (s l tp r b)		;the box's outer corners, in pixels
  (macrolet ((w (n) `(let ((v (style-value s ,n))) (if (and (> v 0) (< v 1)) 1 (floor v)))))
    (let ((tw (w "border-top-width")) (rw (w "border-right-width")) (bw (w "border-bottom-width")) (lw (w "border-left-width")))
      (if (and (= tw 0) (= rw 0) (= bw 0) (= lw 0)) nil
	(let* ((styles (list (style-value s "border-top-style") (style-value s "border-right-style") (style-value s "border-bottom-style") (style-value s "border-left-style"))) (colors (list (style-value s "border-top-color") (style-value s "border-right-color") (style-value s "border-bottom-color") (style-value s "border-left-color"))) (radii (corners-of s (- r l) (- b tp))) (il (+ l lw)) (itp (+ tp tw)) (ir (- r rw)) (ib (- b bw)))
	  (cond ((and (every #'(lambda (x) (eql x (car colors))) colors) (or radii (= tw rw bw lw)) (loop for x in styles for w in (list tw rw bw lw) always (or (= w 0) (eq x :solid)))) (if (seen-p (car colors)) (add :ring l tp r b (car colors) (list il itp (max il ir) (max itp ib) (inner-corners radii lw tw rw bw)) radii)))
		(radii (let ((*clip* *clip*))	;sides that differ: each keeps to its own part of the ring
		   (loop for side from 0 for style in styles for color in colors for wide in (list tw rw bw lw) do
		     (if (and (> wide 0) (seen-p color) (not (member style '(:none :hidden))))
		       (let ((*clip* (let ((mid-x (/ (+ l r) 2)) (mid-y (/ (+ tp b) 2))) (declare (ignorable mid-x mid-y)) (case side (0 (narrower *clip* l tp r (max itp (+ tp (max (cdr (first radii)) (cdr (second radii))) 0)))) (1 (narrower *clip* (min ir (- r (max (car (second radii)) (car (third radii))))) tp r b)) (2 (narrower *clip* l (min ib (- b (max (cdr (third radii)) (cdr (fourth radii))))) r b)) (t (narrower *clip* l tp (max il (+ l (max (car (first radii)) (car (fourth radii))))) b)))))) (add :ring l tp r b color (list (if (= side 3) il l) (if (= side 0) itp tp) (if (= side 1) ir r) (if (= side 2) ib b) (inner-corners radii (if (= side 3) lw 0) (if (= side 0) tw 0) (if (= side 1) rw 0) (if (= side 2) bw 0))) radii))))))
		(t (loop for side from 0 for style in styles for color in colors do (paint-edge side style color l tp r b il itp ir ib)))))))))
(defun paint-shadows (s l tp r b inner)
  (let ((v (style-value s "box-shadow")))
    (if (consp v)
      (dolist (x (reverse v))
	(destructuring-bind (dx dy blur spread color in) x
	  (if (and (eq (and in t) inner) (seen-p color))
	    (let* ((radii (corners-of s (- r l) (- b tp))) (bl (floor (style-value s "border-left-width"))) (bt (floor (style-value s "border-top-width"))) (br (floor (style-value s "border-right-width"))) (bb (floor (style-value s "border-bottom-width"))))
	      (if inner (let ((l (+ l bl)) (tp (+ tp bt)) (r (- r br)) (b (- b bb))) (let ((*clip* (narrower *clip* l tp r b))) (add :shadow l tp r b color (list blur (+ l dx spread) (+ tp dy spread) (- (+ r dx) spread) (- (+ b dy) spread) t) (inner-corners radii bl bt br bb))))
		(add :shadow (- (+ l dx) spread) (- (+ tp dy) spread) (+ r dx spread) (+ b dy spread) color (list blur l tp r b) (if radii (mapcar #'(lambda (p) (if (or (= 0 (car p)) (= 0 (cdr p))) p (cons (max 0 (+ (car p) spread)) (max 0 (+ (cdr p) spread))))) radii) nil))))))))))
(defun nth-of (l i) (nth (mod i (length l)) l))
(defun paint-background (s l tp r b &optional (pl nil) (pt nil) (pr nil) (pb nil) (canvas nil))	;paddings PL PT PR PB in pixels. CANVAS: the box it's painted on, if that isn't its own
  (let* ((color (style-value s "background-color")) (images (style-value s "background-image")) (clips (style-value s "background-clip")) (bl (floor (style-value s "border-left-width"))) (bt (floor (style-value s "border-top-width"))) (br (floor (style-value s "border-right-width"))) (bb (floor (style-value s "border-bottom-width"))) (radii (if canvas nil (corners-of s (- r l) (- b tp)))))
    (flet ((area (what) (case what (:border-box (list l tp r b)) (:content-box (list (+ l bl (or pl 0)) (+ tp bt (or pt 0)) (- r br (or pr 0)) (- b bb (or pb 0)))) (t (list (+ l bl) (+ tp bt) (- r br) (- b bb))))))
      (flet ((clip-area (what) (or canvas (area what))) (clip-radii (what) (if radii (let ((a (area what))) (inner-corners radii (- (first a) l) (- (second a) tp) (- r (third a)) (- b (fourth a)))) nil)))
	(if (seen-p color) (let* ((c (nth-of clips (1- (length images))))) (if (not (eq c :text)) (destructuring-bind (l tp r b) (clip-area c) (add :fill l tp r b color nil (clip-radii c))))))
	(loop for i from (1- (length images)) downto 0 do
	  (let ((image (nth i images)) (c (nth-of clips i)))
	    (if (and (consp image) (not (eq c :text)))
	      (let* ((picture (if (eq (car image) :url) (if *picture-of* (funcall *picture-of* (second image)) nil) nil)))
		(if (or picture (not (eq (car image) :url)))
		  (destructuring-bind (ol ot or ob) (area (nth-of (style-value s "background-origin") i))
		    (let* ((w (- or ol)) (h (- ob ot)) (size (nth-of (style-value s "background-size") i)) (told (if picture (multiple-value-list (picture-told picture)) nil)) (iw (first told)) (ih (second told)) (iw (if (eql iw 0) nil iw)) (ih (if (eql ih 0) nil ih)) (ratio (cond ((realp (third told)) (third told)) ((and iw ih (not (eq (third told) :none))) (/ iw ih)) (t nil))) (tw nil) (th nil) (repeat (nth-of (style-value s "background-repeat") i)))
		      (cond ((member size '(:cover :contain)) (if ratio (progn (setq tw (if (eq size :cover) (max w (* h ratio)) (min w (* h ratio))) th (/ tw ratio))) (setq tw w th h)))
			    (t (if (consp size) (progn (if (not (eq (first size) :auto)) (setq tw (max 0 (resolve (first size) w)))) (if (not (eq (second size) :auto)) (setq th (max 0 (resolve (second size) h))))))
			       (cond ((and tw th)) (tw (setq th (if ratio (/ tw ratio) (or ih h)))) (th (setq tw (if ratio (* th ratio) (or iw w)))) ((and iw ih) (setq tw iw th ih)) ((and ratio (or iw ih)) (setq tw (or iw (* ih ratio)) th (or ih (/ iw ratio)))) (ratio (setq tw (min w (* h ratio)) th (/ tw ratio))) (t (setq tw (or iw w) th (or ih h))))))
		      (if (and (> tw 0) (> th 0))
			(flet ((round-to (how room size) (if (eq how :round) (/ room (max 1 (round room size))) size)))
			  (setq tw (round-to (first repeat) w tw) th (round-to (second repeat) h th))
			  (let* ((px (resolve (nth-of (style-value s "background-position-x") i) (- w tw))) (py (resolve (nth-of (style-value s "background-position-y") i) (- h th))) (sx (if (eq (first repeat) :no-repeat) nil tw)) (sy (if (eq (second repeat) :no-repeat) nil th)))
			    (flet ((space (room size) (let ((n (floor room size))) (if (> n 1) (/ (- room (* n size)) (1- n)) nil)))) (if (eq (first repeat) :space) (let ((g (space w tw))) (if g (setq px 0 sx (+ tw g)) (setq sx nil)))) (if (eq (second repeat) :space) (let ((g (space h th))) (if g (setq py 0 sy (+ th g)) (setq sy nil)))))
			    (destructuring-bind (l tp r b) (clip-area c)
			      (let ((x (+ ol px)) (y (+ ot py)))
				(let ((l (if sx l (max l x))) (r (if sx r (min r (+ x tw)))) (tp (if sy tp (max tp y))) (b (if sy b (min b (+ y th)))))
				  (if (and (< l r) (< tp b)) (add (if picture :picture :shade) l tp r b 255 (if picture (list (picture-filling picture tw th) x y tw th sx sy) (list image x y tw th sx sy)) (if (equal (list l tp r b) (clip-area c)) (clip-radii c) nil))))))))))))))))))))
(defvar *want-hits* nil)
(defvar *hits* :no)				;every element that's seen, for a living page: what's painted last comes first. (element left top right bottom fixed). :NO, nobody asks
(defun note-hit (e l tp r b)
  (if (or (eq *hits* :no) (null e)) nil (let ((l (if *clip* (max l (first *clip*)) l)) (tp (if *clip* (max tp (second *clip*)) tp)) (r (if *clip* (min r (third *clip*)) r)) (b (if *clip* (min b (fourth *clip*)) b))) (if (and (< l r) (< tp b)) (push (list e l tp r b *fixed*) *hits*)))))
(defvar *spots* nil)				;links and named places met while painting
(defstruct (spot (:copier nil)) (left 0) (top 0) (right 0) (bottom 0) element name fixed)	;in pixels. ELEMENT: the A with an HREF that it's a part of; or NAME: a place that an address can name with #
(defun link-of (e) (do ((e e (web-document:shown-parent e))) ((null e) nil) (if (and (member (element-tag e) '(:a :area)) (attribute e "href")) (return e))))
(defun note-link (e l tp r b)
  (let ((a (if e (link-of e) nil)))
    (if a (let ((l (if *clip* (max l (first *clip*)) l)) (tp (if *clip* (max tp (second *clip*)) tp)) (r (if *clip* (min r (third *clip*)) r)) (b (if *clip* (min b (fourth *clip*)) b))) (if (and (< l r) (< tp b)) (push (make-spot :left l :top tp :right r :bottom b :element a :fixed *fixed*) *spots*))))))
(defun note-name (e l tp)
  (if e (let ((n (or (attribute e "id") (and (eq (element-tag e) :a) (attribute e "name"))))) (if n (push (make-spot :left l :top tp :name n) *spots*)))))
(defun paint-behind (b x y)			;all that's behind what's in the box. X Y: its corner, in 64ths
  (let* ((s (box-style b)) (table (box-table b)) (y (if table (+ y (car table)) y)) (l (whole x)) (tp (whole y)) (r (whole (+ x (box-wide b)))) (bt (whole (+ y (if table (cdr table) (box-high b))))) (edges (if (and (eq (box-kind b) :cell) (box-edges b)) (box-edges b) nil)))
    (if (and (null (box-part b)) (eq (style-value s "visibility") :visible)) (note-hit (box-element b) l tp r bt))
    (if (null (box-part b)) (progn (note-name (box-element b) l tp) (if (and (box-element b) (eq (element-tag (box-element b)) :a)) (note-link (box-element b) l tp r bt))))
    (if (and (eq (style-value s "visibility") :visible) (not (some #'consp (style-value s "mask-image"))))	;what's cut out by a mask isn't known yet: rather nothing than all of it
      (if edges
	(progn (paint-cell-back b s l tp r bt) (add-joined edges x y (+ x (box-wide b)) (+ y (box-high b))))
	(if (and (eq (box-kind b) :cell) (eq (style-value s "empty-cells") :hide) (null (box-inside b)) (null (box-children b))) nil
	  (progn
	    (paint-shadows s l tp r bt nil)
	    (if (not (box-canvas-p b)) (macrolet ((p (n) `(let ((v (style-value s ,n))) (if (eql v 0) 0 (resolve v (dots (box-wide b))))))) (paint-background s l tp r bt (p "padding-left") (p "padding-top") (p "padding-right") (p "padding-bottom"))))
	    (paint-shadows s l tp r bt t)
	    (if (not (or (and (eq (box-kind b) :table) (eq (style-value s "border-collapse") :collapse)) (member (box-kind b) '(:row :row-group :column :column-group)))) (paint-borders s l tp r bt))))))))
(defun paint-cell-back (b s l tp r bt) (declare (ignore b)) (paint-background s l tp r bt))
(defun add-joined (edges x0 y0 x1 y1)
  (flet ((line (e a b c d side before after)	;BEFORE, AFTER: those that cross its ends, which it goes as far as
	   (if (and (> (first e) 0) (seen-p (edge-color e))) (let* ((w (whole (first e))) (h (floor w 2)) (p (floor (whole (first before)) 2)) (q (ceiling (whole (first after)) 2)) (style (case (second e) (:inset :ridge) (:outset :groove) (t (second e))))) (if (= 0 (mod side 2)) (paint-edge 0 style (edge-color e) (- (whole a) p) (- (whole b) h) (+ (whole c) q) 0 (- (whole a) p) (+ (- (whole b) h) w) (+ (whole c) q) 0) (paint-edge 3 style (edge-color e) (- (whole a) h) (- (whole b) p) 0 (+ (whole d) q) (+ (- (whole a) h) w) (- (whole b) p) 0 (+ (whole d) q)))))))
    (destructuring-bind (tp r b l) edges (line tp x0 y0 x1 y0 0 l r) (line b x0 y1 x1 y1 2 l r) (line l x0 y0 x0 y1 3 tp b) (line r x1 y0 x1 y1 1 tp b))))
(defun edge-color (e) (if (third e) (let ((s (box-style (third e)))) (ecase (fourth e) (0 (style-value s "border-top-color")) (1 (style-value s "border-right-color")) (2 (style-value s "border-bottom-color")) (3 (style-value s "border-left-color")))) 0))
(defvar *canvas-box* nil)			;the one whose background is the page's
(defun box-canvas-p (b) (eq b *canvas-box*))

;;;; Text
(defun decorations (s)				;(line style color thickness size), or NIL
  (let ((l (style-value s "text-decoration-line"))) (if (consp l) (mapcar #'(lambda (x) (list x (style-value s "text-decoration-style") (style-value s "text-decoration-color") (style-value s "text-decoration-thickness") s)) l) nil)))
(defun item-decorations (i above) (let ((l nil)) (loop (if (null i) (return)) (setq l (append (decorations (item-style i)) l) i (item-parent i))) (append above l)))
(defun paint-decoration (d x0 x1 baseline font over)	;OVER: lines through, which are drawn after the text
  (destructuring-bind (line style color thick s) d
    (if (and (eq over (eq line :line-through)) (seen-p color))
      (let* ((size (font-size font)) (w (max 1 (round (cond ((member thick '(:auto :from-font)) (/ size 16)) (t (resolve thick size)))))) (y (ecase line (:underline (let ((o (style-value s "text-underline-offset"))) (+ baseline (if (eq o :auto) (max 1 (round size 9)) (round (resolve o size)))))) (:overline (- baseline (round (dots (font-ascent font))))) (:line-through (- baseline (round (* size 0.3)))) (:blink (return-from paint-decoration nil)))) (l (whole x0)) (r (whole x1)))
	(case style (:double (add :fill l y r (+ y w) color) (add :fill l (+ y w w) r (+ y w w w) color)) ((:dotted :dashed) (paint-edge 0 style color l y r 0 l (+ y w) r 0))
	  (:wavy (let ((k (max 2 (* 2 w))) (x l) (up nil)) (loop (if (>= x r) (return)) (add :shape x (- y k) (+ x k) (+ y k w) color (let ((a (if up (+ y k) y)) (b (if up y (+ y k)))) (list x a (min r (+ x k)) b (min r (+ x k)) (+ b w) x (+ a w)))) (setq x (+ x k) up (not up)))))
	  (t (add :fill l y r (+ y w) color)))))))
(defun paint-piece (p x y above)		;X Y: the corner of the box whose line it's in. ABOVE: the lines under the text that come from around that box
  (let ((s (piece-style p)))
    (ecase (piece-kind p)
      (:text
	(if (and (eq (style-value s "visibility") :visible))
	  (let* ((font (piece-font p)) (color (style-value s "color")) (px (+ x (piece-x p))) (base (whole (+ y (piece-baseline p)))) (l (item-decorations (item-parent (piece-item p)) above)) (end (+ px (piece-wide p))) (data (list font (piece-text p) (piece-start p) (piece-end p) (piece-places p) px base (piece-extra p) (piece-last p) (oddp (piece-level p)) (piece-wide p) (piece-words p))) (shadows (style-value s "text-shadow")) (top (- base (ceiling (font-ascent font) 64) 2)) (bottom (+ base (ceiling (font-descent font) 64) 4)))
	    (if (consp shadows) (dolist (w (reverse shadows)) (destructuring-bind (dx dy blur spread c inset) w (declare (ignore spread inset blur)) (if (seen-p c) (let ((d (copy-list data))) (setf (sixth d) (+ px (floor (* 64 dx))) (seventh d) (+ base (round dy))) (add :text (+ dx (floor px 64)) (+ top dy) (+ dx (ceiling end 64)) (+ bottom dy) c d))))))
	    (dolist (d l) (paint-decoration d px end base font nil))
	    (if (piece-element p) (progn (note-hit (piece-element p) (floor px 64) top (ceiling end 64) bottom) (note-link (piece-element p) (floor px 64) top (ceiling end 64) bottom)))
	    (if (seen-p color) (add :text (floor px 64) top (ceiling end 64) bottom color data))
	    (dolist (d l) (paint-decoration d px end base font t)))))
      (:span
	(if (piece-first p) (note-name (piece-element p) (whole (+ x (piece-x p))) (whole (+ y (piece-y p)))))
	(if (eq (style-value s "visibility") :visible)
	  (let ((l (whole (+ x (piece-x p)))) (tp (whole (+ y (piece-y p)))) (r (whole (+ x (piece-x p) (piece-wide p)))) (b (whole (+ y (piece-y p) (piece-high p)))))
	    (note-hit (piece-element p) l tp r b)
	    (paint-shadows s l tp r b nil) (paint-background s l tp r b)
	    (if (and (piece-first p) (piece-last p)) (paint-borders s l tp r b)
	      (let ((*clip* (narrower *clip* l tp r b))) (paint-borders s (if (piece-first p) l (- l 1 (ceiling (style-value s "border-left-width")))) tp (if (piece-last p) r (+ r 1 (ceiling (style-value s "border-right-width")))) b)))))))))
(defun add-line (f text rtl px base color)	;a few words that aren't in any line of the page, from PX on
  (dolist (r (line-alone f text rtl)) (destructuring-bind (a b places back wide words x) r (let ((px (+ px x))) (add :text (floor px 64) (- base (ceiling (font-ascent f) 64)) (ceiling (+ px wide) 64) (+ base (ceiling (font-descent f) 64)) color (list f (coerce text 'simple-string) a b places px base 0 nil back wide words))))))
(defun paint-marker (m x y)
  (let* ((s (marker-style m)) (f (marker-font m)) (color (style-value s "color")) (base (whole (+ y (marker-y m)))) (mx (+ x (marker-x m))) (k (marker-kind m)) (size (font-size f)))
    (if (and (eq (style-value s "visibility") :visible) (seen-p color))
      (cond ((eq k :text) (add-line f (marker-text m) (eq (style-value s "direction") :rtl) mx base color))
	    ((consp k) (let ((p (if *picture-of* (funcall *picture-of* (second k)) nil))) (if p (add :picture (- (whole mx) 0) (- base (picture-high p)) (+ (whole mx) (picture-wide p)) base 255 (list p (whole mx) (- base (picture-high p)) (picture-wide p) (picture-high p) nil nil)))))
	    (t (let* ((d (max 3 (* 2 (round size 6)))) (mid (- base (round (* size 0.33)))) (l (+ (whole mx) (round (* size 0.35)))) (tp (- mid (floor d 2))) (h (/ d 2)) (round (make-list 4 :initial-element (cons h h))))
		 (case k (:disc (add :fill l tp (+ l d) (+ tp d) color nil round)) (:circle (add :ring l tp (+ l d) (+ tp d) color (list (1+ l) (1+ tp) (+ l d -1) (+ tp d -1) (make-list 4 :initial-element (cons (- h 1) (- h 1)))) round)) (:square (add :fill l tp (+ l d) (+ tp d) color))
		   (:open (add :shape l tp (+ l d 2) (+ tp d) color (list l tp (+ l d 2) tp (+ l h 1) (+ tp d)))) (:closed (add :shape l tp (+ l d) (+ tp d 2) color (list l tp (+ l d) (+ tp h 1) l (+ tp d 2)))) (t nil))))))))

;;;; The order: appendix E
(defstruct (layer (:copier nil)) z order box x y clip above fixed)	;one that's painted by itself, over or under the rest
(defun own-layer-p (s) (or (not (eq (style-value s "position") :static)) (makes-context-p s)))
(defun makes-context-p (s) (or (not (eql 1 (style-value s "opacity"))) (not (eq (style-value s "transform") :none)) (member (style-value s "position") '(:fixed :sticky)) (not (eq (style-value s "filter") :none))))
(defun layer-of-p (b) (let ((s (box-style b))) (or (own-layer-p s) (and (not (eq (style-value s "z-index") :auto)) (box-parent b) (member (box-kind (box-parent b)) '(:flex :grid))))))
(defun clips-p (s) (not (eq (style-value s "overflow-x") :visible)))
(defun inside-clip (b x y clip)			;for what's in B
  (let* ((s (box-style b)) (clip (cut-by-clip s b x y clip)))
    (if (or (not (clips-p s)) (eq (box-part b) :page) (box-clip-free-p b)) clip (let ((l (+ (whole x) (floor (style-value s "border-left-width")))) (tp (+ (whole y) (floor (style-value s "border-top-width")))) (r (- (whole (+ x (box-wide b))) (floor (style-value s "border-right-width")))) (bt (- (whole (+ y (box-high b))) (floor (style-value s "border-bottom-width"))))) (narrower clip l tp r bt)))))
(defvar *page-scrollers* nil)			;BODY and HTML, whose OVERFLOW is the window's
(defun box-clip-free-p (b) (or (member b *page-scrollers*) (member (box-kind b) '(:row :row-group :table))))
(defun map-inside (f b)				;F of every box in B's lines and among its children, and of the item it's in
  (dolist (c (box-children b)) (funcall f c nil)) (if (box-inside b) (loop for i across (web-layout::inside-items (box-inside b)) do (if (web-layout::item-box i) (funcall f (web-layout::item-box i) i)))))
(defun gather-layers (b x y clip placed-clip above)	;those in B whose place in the order is up to the context B is in. X Y: B's own corner. CLIP is for what's in B, PLACED-CLIP for what's absolute in it
  (let ((out nil))
    (labels ((go-into (b x y clip placed above)
	       (map-inside #'(lambda (c i) (declare (ignorable i))
			       (let* ((s (box-style c)) (cx (+ x (box-x c) (box-shift-x c))) (cy (+ y (box-y c) (box-shift-y c))) (out-of-flow (member (style-value s "position") '(:absolute :fixed))) (fixed (eq (style-value s "position") :fixed)) (cl (cond (fixed nil) (out-of-flow placed) (t clip))) (ab (if (or out-of-flow (floats-or-inline-p c)) nil (append above (decorations (box-style b))))))
				 (if (layer-of-p c) (progn (push (make-layer :z (let ((z (style-value s "z-index"))) (if (eq z :auto) 0 z)) :order (incf *order*) :box c :x cx :y cy :clip cl :above ab :fixed fixed) out)
							   (if (not (context-p c)) (let ((in (inside-clip c cx cy cl))) (go-into c (- cx (box-scroll-x c)) (- cy (box-scroll-y c)) in in ab))))
				   (go-into c (- cx (box-scroll-x c)) (- cy (box-scroll-y c)) (inside-clip c cx cy cl) (if (web-layout::holds-placed-p s) (inside-clip c cx cy cl) placed) ab))))
			   b)))
      (go-into b x y clip placed-clip above))
    (stable-sort (nreverse out) #'< :key #'layer-z)))
(defun floats-or-inline-p (c) (or (not (eq (value c "float") :none)) (eq (web-layout::box-level c) :inline)))
(defun context-p (b) (let ((s (box-style b))) (or (makes-context-p s) (not (eq (style-value s "z-index") :auto)))))
(defun moved-by (b)				;what a TRANSFORM moves it by, in 64ths: only moves are known here so far
  (let ((v (value b "transform")) (x 0) (y 0)) (if (consp v) (dolist (f v) (if (eq (car f) :translate) (progn (incf x (web-layout::units-of (second f) (box-wide b))) (incf y (web-layout::units-of (or (third f) 0) (box-high b))))))) (values x y)))
(defun cut-by-clip (s b x y clip)		;the old property CLIP: rect() of an absolute box
  (let ((v (style-value s "clip")))
    (if (and (consp v) (web-layout::placed-p s)) (let ((l (whole x)) (tp (whole y))) (flet ((at (n from end) (let ((q (nth n v))) (if (eq q :auto) end (+ from (floor (+ q 0.5))))))) (narrower clip (at 3 l (whole x)) (at 0 tp (whole y)) (at 1 l (whole (+ x (box-wide b)))) (at 2 tp (whole (+ y (box-high b))))))) clip)))
(defun paint-context (b x y clip above fixed)	;B and all in it, as one picture; and with it what's placed, if it's a context of its own
  (let* ((s (box-style b)) (clip (cut-by-clip s b x y clip)) (*part* (* *part* (style-value s "opacity"))) (*fixed* (or *fixed* fixed)))
    (if (= 0 *part*) nil
      (multiple-value-bind (dx dy) (moved-by b)
	(let* ((x (+ x dx)) (y (+ y dy)) (in (inside-clip b x y clip)) (ox x) (oy y) (x (- x (box-scroll-x b))) (y (- y (box-scroll-y b))) (layers (if (context-p b) (gather-layers b x y in in above) nil)))
	  (let ((*clip* clip)) (paint-behind b ox oy))
	  (flet ((paint-layers (test) (dolist (l layers) (if (funcall test (layer-z l)) (let ((*clip* (layer-clip l))) (paint-context (layer-box l) (layer-x l) (layer-y l) (layer-clip l) (layer-above l) (layer-fixed l)))))))
	    (paint-layers #'minusp)
	    (let ((above (append above (decorations s)))) (paint-flow b x y in :behind above) (paint-flow b x y in :floats above) (paint-flow b x y in :text above))
	    (paint-layers #'zerop) (paint-layers #'plusp))
	  (let ((*clip* clip)) (paint-outline s (whole ox) (whole oy) (whole (+ ox (box-wide b))) (whole (+ oy (box-high b))))))))))
(defun paint-alone (b x y clip)			;a float, or a box in a line: as a context, but what's placed in it isn't its business
  (let ((in (inside-clip b x y clip)) (above (decorations (box-style b)))) (let ((*clip* clip)) (paint-behind b x y)) (let ((x (- x (box-scroll-x b))) (y (- y (box-scroll-y b)))) (paint-flow b x y in :behind above) (paint-flow b x y in :floats above) (paint-flow b x y in :text above)) (let ((*clip* clip)) (paint-outline (box-style b) (whole x) (whole y) (whole (+ x (box-wide b))) (whole (+ y (box-high b)))))))
(defun paint-outline (s l tp r b)
  (let ((style (style-value s "outline-style")) (w (style-value s "outline-width")) (c (style-value s "outline-color")))
    (if (and (not (member style '(:none :hidden))) (> w 0) (seen-p c) (eq (style-value s "visibility") :visible)) (let* ((o (floor (style-value s "outline-offset"))) (w (floor w)) (l (- l o)) (tp (- tp o)) (r (+ r o)) (b (+ b o))) (dotimes (i 4) (paint-edge i (if (eq style :auto) :solid style) c (- l w) (- tp w) (+ r w) (+ b w) l tp r b))))))
(defun paint-flow (b x y clip phase above)	;what's in the flow of B, whose own background is painted already
  (let ((*clip* clip))
    (cond
      ((member (box-kind b) '(:picture :control)) (if (eq phase :text) (progn (if (eq (box-kind b) :picture) (paint-picture b x y) (paint-control b x y)) (if (box-lines b) (let ((*clip* (if (eq (box-kind b) :control) (narrower *clip* (whole x) (whole y) (whole (+ x (box-wide b))) (whole (+ y (box-high b)))) *clip*)) (x (- x (box-scroll-x b)))) (dolist (l (box-lines b)) (dolist (p (line-pieces l)) (paint-piece p x y above))))))))
      (t
	(if (and (eq phase :text) (box-marker b)) (paint-marker (box-marker b) x y))
	(dolist (c (box-children b))
	  (let ((cx (+ x (box-x c) (box-shift-x c))) (cy (+ y (box-y c) (box-shift-y c))))
	    (cond ((layer-of-p c)) ((not (eq (value c "float") :none)) (if (eq phase :floats) (paint-alone c cx cy clip)))
		  ((and (member (box-kind b) '(:flex :grid))) (if (eq phase :text) (paint-alone-with c cx cy clip above)))
		  (t (if (eq phase :behind) (paint-behind c cx cy)) (paint-flow c (- cx (box-scroll-x c)) (- cy (box-scroll-y c)) (inside-clip c cx cy clip) phase (if (consp (value c "text-decoration-line")) (append above (decorations (box-style c))) above))
		     (if (eq phase :text) (paint-outline (box-style c) (whole cx) (whole cy) (whole (+ cx (box-wide c))) (whole (+ cy (box-high c)))))))))
	(if (box-inside b)
	  (case phase
	    (:floats (loop for i across (web-layout::inside-items (box-inside b)) do (let ((c (web-layout::item-box i))) (if (and c (eq (web-layout::item-kind i) :float) (not (layer-of-p c))) (paint-alone c (+ x (box-x c)) (+ y (box-y c)) clip)))))
	    (:text (dolist (l (box-lines b))
		(dolist (p (line-pieces l)) (if (eq (piece-kind p) :span) nil nil))
		;; backgrounds of inline elements before what's in them: the outer ones come later in the list
		(dolist (p (reverse (line-pieces l))) (if (eq (piece-kind p) :span) (paint-piece p x y above)))
		(dolist (p (line-pieces l))
		  (case (piece-kind p) (:text (paint-piece p x y above)) (:box (let ((c (piece-box p))) (if (not (layer-of-p c)) (paint-alone c (+ x (box-x c)) (+ y (box-y c)) clip)))))))))))))) 
(defun paint-alone-with (c x y clip above) (declare (ignore above)) (paint-alone c x y clip))
(defun paint-picture (b x y)
  (note-link (box-element b) (whole x) (whole y) (whole (+ x (box-wide b))) (whole (+ y (box-high b))))
  (let* ((l (dots (+ x (box-left* b)))) (tp (dots (+ y (box-top* b)))) (w (dots (- (box-wide b) (box-left* b) (box-right* b)))) (h (dots (- (box-high b) (box-top* b) (box-bottom* b)))) (*picture-room* (list w h)) (p (if *picture-of* (funcall *picture-of* (or (web-layout::box-address b) (box-element b))) nil)))
    (if (eq (value b "visibility") :visible)
      (if p
	(let* ((fit (value b "object-fit")) (iw (picture-wide p)) (ih (picture-high p)) (k (if (or (= 0 iw) (= 0 ih)) 1 (case fit (:contain (min (/ w iw) (/ h ih))) (:cover (max (/ w iw) (/ h ih))) (:none 1) (:scale-down (min 1 (/ w iw) (/ h ih))) (t 1)))) (pw (if (eq fit :fill) w (* k iw))) (ph (if (eq fit :fill) h (* k ih))) (at (value b "object-position")) (px (+ l (resolve (first at) (- w pw)))) (py (+ tp (resolve (second at) (- h ph)))))
	  (if (and (> w 0) (> h 0)) (let ((radii (corners-of (box-style b) (dots (box-wide b)) (dots (box-high b))))) (add :picture (max (floor (+ l 0.5)) (floor (+ px 0.5))) (max (floor (+ tp 0.5)) (floor (+ py 0.5))) (min (floor (+ l w 0.5)) (floor (+ px pw 0.5))) (min (floor (+ tp h 0.5)) (floor (+ py ph 0.5))) 255 (list (picture-filling p pw ph) px py pw ph nil nil) (inner-corners radii (dots (box-left* b)) (dots (box-top* b)) (dots (box-right* b)) (dots (box-bottom* b)))))))
	(let ((alt (and (box-element b) (attribute (box-element b) "alt"))))
	  (if (and alt (string/= alt "") (> w 8) (> h 8)) (let* ((f (web-layout::font-of-now (box-style b))) (rtl (eq (value b "direction") :rtl)) (left (floor (* 64 l))) (left (if rtl (+ left (- (floor (* 64 w)) (nth-value 1 (line-alone f alt t)))) left)))
	    (let ((*clip* (narrower *clip* (floor l) (floor tp) (ceiling (+ l w)) (ceiling (+ tp h))))) (add-line f alt rtl left (+ (floor tp) (ceiling (font-ascent f) 64)) (value b "color"))))))))))
(defun box-left* (b) (web-layout::box-left b)) (defun box-top* (b) (web-layout::box-top b)) (defun box-right* (b) (web-layout::box-right b)) (defun box-bottom* (b) (web-layout::box-bottom b))
(defun paint-control (b x y)			;what's drawn of a field besides its text and its border
  (let* ((e (box-element b)) (type (string-downcase (or (attribute e "type") ""))) (l (whole x)) (tp (whole y)) (r (whole (+ x (box-wide b)))) (bt (whole (+ y (box-high b)))) (color (value b "color")))
    (if (eq (value b "visibility") :visible)
      (cond ((and (eq (element-tag e) :input) (member type '("checkbox" "radio") :test #'string=) (not (eq (value b "appearance") :none)))
	     (let* ((radio (string= type "radio")) (h (/ (- r l) 2)) (round (let ((k (if radio h 2))) (make-list 4 :initial-element (cons k k)))) (on (state-of e :checked)))
	       (if (and on (not radio)) (progn (add :fill l tp r bt #x0075FFFF nil round) (let ((w (- r l))) (flet ((p (a b) (list (+ l (* w a)) (+ tp (* w b))))) (add :shape l tp r bt #xFFFFFFFF (append (p 0.2 0.5) (p 0.3 0.4) (p 0.45 0.55) (p 0.42 0.78))) (add :shape l tp r bt #xFFFFFFFF (append (p 0.42 0.78) (p 0.4 0.58) (p 0.72 0.22) (p 0.82 0.32))))))
		 (progn (add :fill l tp r bt #xFFFFFFFF nil round) (add :ring l tp r bt (if on #x0075FFFF #x767676FF) (list (1+ l) (1+ tp) (1- r) (1- bt) (make-list 4 :initial-element (let ((k (if radio (- h 1) 1))) (cons k k)))) round) (if on (let ((k (/ (- r l) 4))) (add :fill (+ l k) (+ tp k) (- r k) (- bt k) #x0075FFFF nil (make-list 4 :initial-element (cons k k)))))))))
	    ((and (eq (element-tag e) :select) (not (attribute e "multiple")) (not (eq (value b "appearance") :none))) (let ((x (- r 14)) (y (floor (+ tp bt -4) 2))) (add :shape x y (+ x 8) (+ y 5) color (list x y (+ x 8) y (+ x 4) (+ y 5)))))
	    ((member (element-tag e) '(:progress :meter)) (let* ((v (or (number-in (attribute e "value")) 0)) (m (or (number-in (attribute e "max")) 1)) (k (max 0 (min 1 (/ v (if (= m 0) 1 m)))))) (add :fill l tp r bt #xE0E0E0FF) (add :fill l tp (+ l (floor (* k (- r l)))) bt (if (eq (element-tag e) :meter) #x107C10FF #x0075FFFF))))
	    ((string= type "range") (let ((mid (floor (+ tp bt) 2))) (add :fill l (- mid 2) r (+ mid 2) #xB0B0B0FF) (let ((c (floor (+ l r) 2))) (add :fill (- c 8) (- mid 8) (+ c 8) (+ mid 8) #x0075FFFF nil (make-list 4 :initial-element '(8 . 8))))))))))
(defun number-in (s) (let ((l (if s (parse-values s) nil))) (if l (web-style::a-number (car l)) nil)))

(defun paint-page (page)
  "All marks of a page that's been laid out, in the order they're to be drawn: a vector. The second value: a list of SPOTs, the uppermost first."
  (let* ((*marks* nil) (*spots* nil) (*hits* (if *want-hits* nil :no)) (*clip* nil) (*fixed* nil) (*part* 1) (*order* 0) (root (page-root page)) (*canvas-box* nil) (*page-scrollers* nil))
    (if (null root) (vector)
      (let* ((html (car (box-children root))) (body (if html (find-if #'(lambda (c) (and (box-element c) (eq (element-tag (box-element c)) :body))) (box-children html)) nil)))
	(if html
	  (let* ((own (or (seen-p (value html "background-color")) (some #'consp (value html "background-image")))) (from (if (or own (null body)) html body)))
	    (setq *canvas-box* from)
	    (setq *page-scrollers* (if (clips-p (box-style html)) (list html) (list html body)))
	    (let ((x (whole (box-x html))) (y (whole (box-y html)))) (paint-background (box-style from) x y (whole (+ (box-x html) (box-wide html))) (whole (+ (box-y html) (box-high html))) 0 0 0 0 (list 0 0 (ceiling (page-wide page) 64) (ceiling (page-high page) 64))))))
	(web-layout::with-page-fonts page #'(lambda () (let ((layers (gather-layers root 0 0 nil nil nil)))
	    (dolist (l layers) (if (minusp (layer-z l)) (paint-context (layer-box l) (layer-x l) (layer-y l) (layer-clip l) (layer-above l) (layer-fixed l))))
	    (paint-flow root 0 0 nil :behind nil) (paint-flow root 0 0 nil :floats nil) (paint-flow root 0 0 nil :text nil)
	    (dolist (l layers) (if (not (minusp (layer-z l))) (paint-context (layer-box l) (layer-x l) (layer-y l) (layer-clip l) (layer-above l) (layer-fixed l)))))))
	(values (coerce (nreverse *marks*) 'simple-vector) *spots* (if (listp *hits*) *hits* nil))))))

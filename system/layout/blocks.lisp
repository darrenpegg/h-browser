;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; Sizes of boxes, and blocks one below the other. Written from CSS 2.2, chapters 8.3, 9.4, 10 and 13, CSS Sizing 3, CSS Positioned Layout 3 and CSS Multi-column Layout 1 (W3C). Ours.
;;; LAY-INSIDE lays out one box that's been given its width, and all that's in it; it's the same function for every kind of box. The places of boxes are from their parents' corners, so a box that moves takes everything with it
(in-package "WEB-LAYOUT")

;;;; Sizes. All are of the border's edge
(defvar *view-w* 0) (defvar *view-h* 0)
(declaim (type fixnum *view-w* *view-h*))
(defun across-edges (b) (+ (box-left b) (box-right b)))
(defun down-edges (b) (+ (box-top b) (box-bottom b)))
(defun margins-across (b) (+ (box-margin-left b) (box-margin-right b)))
(defun margins-down (b) (+ (box-margin-top b) (box-margin-bottom b)))
(defun joined-cell-p (b) (and (eq (box-kind b) :cell) (box-edges b)))
(defun joined-table-p (b) (and (eq (box-kind b) :table) (eq (prop b "border-collapse") :collapse)))
(defun set-edges (b cw)				;margins (0 for AUTO), and borders with paddings
  (declare (fixnum cw))
  (let ((s (box-style b)))
    (macrolet ((m (name) `(let ((v (style-value s ,name))) (cond ((eq v :auto) 0) ((eql v 0) 0) (t (units-of v cw))))) (e (border padding) `(let ((p (style-value s ,padding)) (w (style-value s ,border))) (+ (if (eql w 0) 0 (units w)) (if (eql p 0) 0 (units-of p cw))))))
      (if (member (box-kind b) '(:row :row-group :column :column-group)) nil
	(progn
	  (if (eq (box-kind b) :cell) nil (setf (box-margin-top b) (m "margin-top") (box-margin-right b) (m "margin-right") (box-margin-bottom b) (m "margin-bottom") (box-margin-left b) (m "margin-left")))
	  (cond ((joined-cell-p b) (destructuring-bind (tp r bt l) (mapcar #'car (box-edges b)) (flet ((p (name) (units-of (style-value s name) cw))) (setf (box-top b) (+ (ceiling tp 2) (p "padding-top")) (box-right b) (+ (floor r 2) (p "padding-right")) (box-bottom b) (+ (floor bt 2) (p "padding-bottom")) (box-left b) (+ (ceiling l 2) (p "padding-left"))))))
		((joined-table-p b) (if (null (box-rows b)) (plan-of b)) (if (box-edges b) (destructuring-bind (tp r bt l) (box-edges b) (setf (box-top b) (floor tp 2) (box-right b) (ceiling r 2) (box-bottom b) (ceiling bt 2) (box-left b) (floor l 2)))))
		(t (setf (box-top b) (e "border-top-width" "padding-top") (box-right b) (e "border-right-width" "padding-right") (box-bottom b) (e "border-bottom-width" "padding-bottom") (box-left b) (e "border-left-width" "padding-left")))))))))
(defun to-border (b size across)		;a size that was given, of what BOX-SIZING says
  (let ((e (if across (across-edges b) (down-edges b)))) (if (eq (prop b "box-sizing") :border-box) (max size e) (+ (max size 0) e))))
(defun table-sizing (b size across) (if (and (eq (box-kind b) :table) (box-element b) (eq (element-tag (box-element b)) :table)) (max size (if across (across-edges b) (down-edges b))) (to-border b size across)))	;an HTML table's width counts its borders
(defvar *wants-high* nil)			;set when a height was asked for that's part of one that isn't known
(defvar *content-only* nil)			;a box whose own height isn't counted
(defvar *inner-only* nil)			;a picture or field whose size is asked for as if it had no width of its own: MIN-CONTENT of it is that, and would ask for itself for ever
(defun a-size (b name whole across cw ch)	;what WIDTH, MIN-HEIGHT and so on come to, or NIL for AUTO and NONE
  (let ((v (prop b name)))
    (cond ((and across (eq b *inner-only*)) nil)
	  ((length-p v) (if (and (null whole) (partly-p v)) (progn (setq *wants-high* t) nil) (table-sizing b (units-of v (or whole 0)) across)))
	  ((or (null across) (member v '(:auto :none))) nil)
	  ((and (member (box-kind b) '(:picture :control)) (or (consp v) (member v '(:min-content :max-content :fit-content)))) (let ((*inner-only* b)) (own-wide b cw ch)))
	  ((eq v :min-content) (values (widths b cw ch))) ((eq v :max-content) (nth-value 1 (widths b cw ch))) ((member v '(:stretch :-webkit-fill-available :-moz-available)) (- cw (margins-across b)))
	  ((or (eq v :fit-content) (consp v)) (multiple-value-bind (n m) (widths b cw ch) (max n (min m (if (and (consp v) (length-p (second v))) (to-border b (units-of (second v) cw) t) (- cw (margins-across b))))))) (t nil))))
(defun clamp-wide (b w cw ch) (let ((low (a-size b "min-width" cw t cw ch)) (high (a-size b "max-width" cw t cw ch))) (if high (setq w (min w high))) (if low (setq w (max w low))) (max w (if (and (eq (box-kind b) :table) (not (fixed-table-p b))) (progn (content-known b ch) (+ (box-narrow b) (across-edges b))) (across-edges b)))))
(defun clamp-high (b h ch) (let ((low (a-size b "min-height" ch nil 0 ch)) (high (a-size b "max-height" ch nil 0 ch))) (if high (setq h (min h high))) (if low (setq h (max h low))) (max h (down-edges b))))
(defun given-high (b ch) (let ((h (if (eq b *content-only*) nil (a-size b "height" ch nil 0 ch)))) (if h (clamp-high b h ch) nil)))
(defun ratio-of (b) (let ((v (prop b "aspect-ratio"))) (if (consp v) (let ((own (and (first v) (eq (box-kind b) :picture)))) (if own nil (second v))) nil)))
(defun by-ratio-wide (b high) (let ((r (ratio-of b))) (if r (let ((e (if (eq (prop b "box-sizing") :border-box) nil t))) (if e (+ (across-edges b) (floor (* (- high (down-edges b)) r))) (floor (* high r)))) nil)))
(defun by-ratio-high (b wide) (let ((r (ratio-of b))) (if r (let ((e (if (eq (prop b "box-sizing") :border-box) nil t))) (if e (+ (down-edges b) (floor (/ (- wide (across-edges b)) r))) (floor (/ wide r)))) nil)))
(defun given-wide (b cw ch) (let ((w (a-size b "width" cw t cw ch))) (cond (w (clamp-wide b w cw ch)) ((ratio-of b) (let ((h (given-high b ch))) (if h (clamp-wide b (by-ratio-wide b h) cw ch) nil))) (t nil))))

(defun fixed-table-p (b) (and (eq (prop b "table-layout") :fixed) (not (eq (prop b "width") :auto))))
(defun content-known (b ch) (if (null (box-narrow b)) (multiple-value-bind (n m) (content-widths b ch) (setf (box-narrow b) n (box-broad b) (max n m)))))
(defun widths (b cw ch)				;the least and the most width that it would like, with its edges. SET-EDGES comes first
  (declare (ignorable cw))		;a largest width that's a part of what isn't known yet is none
  (if (member (box-kind b) '(:picture :control)) (let ((w (own-wide b (if (and (partly-p (prop b "max-width")) (not (partly-p (prop b "width"))) (not (partly-p (prop b "min-width")))) +most+ cw) ch))) (values (if (or (partly-p (prop b "width")) (partly-p (prop b "max-width"))) (across-edges b) w) w))
    (let* ((v (prop b "width")) (given (if (and (length-p v) (not (partly-p v))) (table-sizing b (units v) t) (if (and (not (length-p v)) (ratio-of b)) (let ((h (given-high b ch))) (if h (by-ratio-wide b h) nil)) nil))))
      (multiple-value-bind (n m)
	  (if (and given (not (eq (box-kind b) :table))) (values given given)
	    (progn
	      (content-known b ch)
	      (let ((n (+ (box-narrow b) (across-edges b))) (m (+ (box-broad b) (across-edges b)))) (if given (values (max n given) (max n given)) (values n m)))))
	(flet ((limit (name) (let ((v (prop b name))) (cond ((and (length-p v) (not (partly-p v))) (to-border b (units v) t)) ((eq v :min-content) (if (box-narrow b) (+ (box-narrow b) (across-edges b)) nil)) ((and (eq v :max-content) (box-broad b)) (+ (box-broad b) (across-edges b))) (t nil)))))
	  (let ((low (limit "min-width")) (high (limit "max-width"))) (if high (setq n (min n high) m (min m high))) (if low (setq n (max n low) m (max m low)))))
	(if (and (eq (box-kind b) :table) (box-narrow b) (not (fixed-table-p b))) (setq n (max n (+ (box-narrow b) (across-edges b))) m (max m n)))
	(values n m)))))
(defun content-widths (b ch)
  (if (box-inside b) (if (columns-p (box-style b)) (column-widths b ch) (line-widths (levelled b) 0 ch))
    (ecase (box-kind b)
      ((:block :cell :caption) (if (columns-p (box-style b)) (column-widths b ch) (block-widths b ch)))
      (:flex (flex-widths b ch)) (:grid (grid-widths b ch)) (:table (table-widths b ch)) ((:row :row-group :column :column-group) (block-widths b ch)))))
(defun column-widths (b ch)
  (multiple-value-bind (n m) (if (box-inside b) (line-widths (levelled b) 0 ch) (block-widths b ch))
    (let ((w (prop b "column-width")) (c (prop b "column-count"))) (if (integerp c) (let ((gap (* (1- c) (gap-of b "column-gap" 0 t)))) (values (+ (* c n) gap) (+ (* c m) gap))) (values (min n (if (eq w :auto) n (units w))) m)))))
(defun block-widths (b ch)
  (let ((n 0) (m 0) (row 0) (left 0) (right 0))	;floats side by side: ROW
    (dolist (c (box-children b))
      (if (placed-p (box-style c)) nil
	(progn
	  (set-edges c 0)
	  (multiple-value-bind (a z) (widths c 0 ch)
	    (let ((e (margins-across c)))
	      (setq n (max n (+ a e)))
	      (cond ((floats-p c) (let ((clear (prop c "clear"))) (if (member clear '(:left :both)) (setq m (max m row) row (- row left) left 0)) (if (member clear '(:right :both)) (setq m (max m row) row (- row right) right 0))) (incf row (+ z e)) (if (eq (prop c "float") :left) (incf left (+ z e)) (incf right (+ z e))))
		    ((and (box-apart c) (> row 0) (eq (prop c "clear") :none)) (setq m (max m (+ row z e)) row 0 left 0 right 0))
		    (t (setq m (max m row (+ z e)) row 0 left 0 right 0))))))))
    (values n (max m row))))
(defun fit-wide (b room cw ch)			;the width of a box that's as wide as what's in it, up to ROOM with its margins
  (if (member (box-kind b) '(:picture :control)) (own-wide b cw ch)
    (or (given-wide b cw ch) (multiple-value-bind (n m) (widths b cw ch) (clamp-wide b (min (max n (- room (margins-across b))) m) cw ch)))))
(defun block-wide (b room cw ch)		;the width of a block among blocks
  (cond ((member (box-kind b) '(:picture :control :table)) (fit-wide b room cw ch)) (t (or (given-wide b cw ch) (clamp-wide b (- room (margins-across b)) cw ch)))))

;;; Pictures and fields have sizes of their own
(defun own-size (b)				;in units, of what's inside the edges: width, height and proportion; any may be NIL
  (let ((e (or (box-address b) (box-element b))))
    (if (eq (box-kind b) :control) (multiple-value-bind (w h) (control-size b e) (values w h nil))
      (multiple-value-bind (w h r) (if *picture-size* (funcall *picture-size* e) nil)
	(cond ((eq r :none) (values (units (or w 300)) (units (or h 150)) nil)) (w (values (units w) (if h (units h) nil) (or r (if (and h (> h 0)) (/ w h) nil))))
	      ((or h r) (values nil (if h (units h) nil) r))
	      ((stringp e) (values 0 0 nil))
	      ((member (element-tag e) '(:video :canvas :iframe :embed :object :svg)) (values (units 300) (units 150) (if (member (element-tag e) '(:canvas :video)) 2 nil)))
	      ((eq (element-tag e) :audio) (values (units 300) (units 32) nil))
	      ((and (eq (element-tag e) :img) (attribute e "alt") (string/= (attribute e "alt") "") (eq (prop b "width") :auto)) (let* ((f (font-of (box-style b))) (w (nth-value 1 (line-alone f (attribute e "alt") (eq (prop b "direction") :rtl))))) (values (min w (units 300)) (font-line f) nil)))
	      (t (values 0 0 nil)))))))
(defun control-size (b e)
  (let* ((s (box-style b)) (f (font-of s)) (one (advance f 48)) (line (line-height-of s)) (type (string-downcase (or (attribute e "type") "text"))))
    (case (element-tag e)
      (:textarea (values (* one (or (text-number (attribute e "cols")) 20)) (* line (or (text-number (attribute e "rows")) 2))))
      (:select (let ((w 0) (rows (if (attribute e "multiple") (or (text-number (attribute e "size")) 4) 1))) (dolist (o (options-of e)) (let ((n 0)) (loop for c across (or (attribute o "label") (node-text o :tidy t)) do (incf n (advance f (char-code c)))) (setq w (max w n)))) (values (+ w (units 20)) (* rows line))))
      ((:meter :progress) (values (units 160) (units 16)))
      (t (cond ((member type '("checkbox" "radio") :test #'string=) (values (units 13) (units 13))) ((string= type "hidden") (values 0 0)) ((string= type "range") (values (units 129) (units 16))) ((string= type "color") (values (units 44) (units 23)))
	       ((member type '("submit" "reset" "button") :test #'string=) (if (box-inside b) (let ((m (nth-value 1 (line-widths (levelled b) 0 nil)))) (values m line)) (values 0 line)))
	       (t (values (* one (or (text-number (attribute e "size")) 20)) line)))))))
(defun own-ratio (b) (let ((v (prop b "aspect-ratio")) (r (nth-value 2 (own-size b)))) (if (and (consp v) (not (and (first v) r))) (second v) r)))	;a picture's, or what its style says instead
(defun own-both (b cw ch)			;the size of a picture, with its edges: chapters 10.3.2, 10.4 and 10.6.2
  (multiple-value-bind (iw ih) (own-size b)
    (let* ((r (own-ratio b)) (ea (across-edges b)) (ed (down-edges b)) (w (a-size b "width" cw t cw ch)) (h (a-size b "height" ch nil 0 ch)) (w (if w (- w ea) nil)) (h (if h (- h ed) nil)) (loose (and (null w) (null h))))
      (flet ((limits (v low high) (let ((v (if high (min v high) v))) (max 0 (if low (max v low) v)))) (size (name whole across e) (let ((s (a-size b name whole across cw ch))) (if s (- s e) nil))))
	(let ((lw (size "min-width" cw t ea)) (hw (size "max-width" cw t ea)) (lh (size "min-height" ch nil ed)) (hh (size "max-height" ch nil ed)))
	  (cond ((and w h)) (w (setq w (limits w lw hw) h (if r (floor (/ w r)) (or ih 0)))) (h (setq h (limits h lh hh) w (if r (floor (* h r)) (or iw 0))))
		(t (setq w (or iw (if (and ih r) (floor (* ih r)) nil) (if r (max 0 (- cw ea)) 0)) h (if r (floor (/ w r)) (or ih 0)))))
	  (if (and loose r (> w 0) (> h 0))
	    (let* ((k (min (if hw (/ hw w) 1) (if hh (/ hh h) 1) 1)) (up (max (if lw (/ lw w) 0) (if lh (/ lh h) 0))) (k (if (> up k) up k))) (if (/= k 1) (setq w (floor (* w k)) h (floor (* h k))))))
	  (values (+ ea (limits w lw hw)) (+ ed (limits h lh hh))))))))
(defun own-wide (b cw ch) (values (own-both b cw ch)))

;;;; Margins that join
(declaim (inline joined)) (defun joined (up down) (declare (fixnum up down)) (- up down))	;of those above nothing the largest, less the largest below
(defun side-through-p (b) (and (eq (box-kind b) :block) (not (box-apart b)) (= 0 (box-top b)) (null (box-inside b)) (null (box-marker b))))
(defun hollow-p (b)				;whether margins join right through it
  (and (side-through-p b) (= 0 (box-bottom b)) (member (prop b "height") '(:auto 0)) (member (prop b "min-height") '(:auto 0)) (every #'(lambda (c) (or (out-p c) (progn (set-edges c 0) (hollow-p c)))) (box-children b))))
(defun top-margins (b cw floats)		;what joins above it: two numbers. Its edges are set
  (declare (fixnum cw))
  (let* ((m (box-margin-top b)) (up (max m 0)) (down (max (- m) 0)) (through nil))
    (declare (fixnum m up down))
    (if (side-through-p b)
      (let ((inner (let ((v (prop b "width"))) (if (and (length-p v) (not (partly-p v))) (units v) (- cw (margins-across b) (across-edges b))))))
	(setq through (= 0 (box-bottom b)))
	(dolist (c (box-children b))
	  (if (out-p c) (if (floats-p c) (setq floats t))
	    (progn (set-edges c inner)
	      (if (and floats (not (eq (prop c "clear") :none))) (progn (setq through nil) (return)))
	      (multiple-value-bind (u d thr) (top-margins c inner floats) (setq up (max up u) down (max down d)) (if (not thr) (progn (setq through nil) (return)))))))
	(if through (if (and (member (prop b "height") '(:auto 0)) (member (prop b "min-height") '(:auto 0))) (let ((m (box-margin-bottom b))) (setq up (max up m) down (max down (- m)))) (setq through nil)))))
    (values up down through)))

;;;; One below the other
(defun put-across (b cw)			;where it stands across, from its container's content: margins that are AUTO take what's left
  (let* ((l (prop b "margin-left")) (r (prop b "margin-right")) (left (- cw (box-wide b) (margins-across b))) (parent (box-parent b)) (align (if parent (prop parent "text-align") nil)))
    (cond ((and (eq l :auto) (eq r :auto)) (max 0 (floor left 2))) ((eq l :auto) (max 0 left)) ((eq r :auto) (box-margin-left b))
	  ((and (> left 0) (member align '(:-webkit-center :-webkit-right))) (+ (box-margin-left b) (if (eq align :-webkit-center) (floor left 2) left)))
	  ((and parent (eq (prop parent "direction") :rtl)) (+ (box-margin-left b) left)) (t (box-margin-left b)))))
(defun lay-blocks (b cw ch flow bx by)		;its children. BX BY: where its content is in FLOW. The height of its content; the margins that go on below are in its TAIL
  (declare (fixnum cw bx by))
  (let* ((y 0) (up 0) (down 0) (at-top (side-through-p b)) (ox (box-left b)) (oy (box-top b)))
    (declare (fixnum y up down ox oy))
    (dolist (c (box-children b))
      (cond
	((placed-p (box-style c)) (setf (box-static-x c) ox (box-static-y c) (+ oy (if at-top 0 (+ y (joined up down))))))
	((floats-p c) (multiple-value-bind (x fy) (put-float c flow bx (+ bx cw) (+ by (if at-top 0 (+ y (joined up down)))) cw ch) (setf (box-x c) (+ ox (- x bx)) (box-y c) (+ oy (- fy by)))))
	(t
	  (set-edges c cw)
	  (multiple-value-bind (u d through) (if (box-apart c) (values (max 0 (box-margin-top c)) (max 0 (- (box-margin-top c))) nil) (top-margins c cw (some-floats-p flow)))
	    (declare (fixnum u d))
	    (let* ((nu (max up u)) (nd (max down d)) (cy (if at-top 0 (+ y (joined nu nd)))) (clear (prop c "clear")) (moved nil))
	      (declare (fixnum nu nd cy))
	      (if (not (eq clear :none)) (let ((low (- (below-floats flow clear (+ by cy)) by))) (if (> low cy) (setq cy low moved t at-top nil))))
	      (if (and (box-apart c) (some-floats-p flow))
		(let ((x0 bx) (x1 (+ bx cw)) (tries 0))	;beside the floats, or below them if there's no room
		  (loop
		    (multiple-value-setq (x0 x1) (band flow (+ by cy) (if (> tries 0) (box-high c) 1) bx (+ bx cw)))
		    (let* ((all (and (= x0 bx) (= x1 (+ bx cw)))) (w (if all (block-wide c cw cw ch) (block-wide c (- (min (- x1 (box-margin-left c)) (+ bx (- cw (box-margin-right c)))) (max x0 (+ bx (box-margin-left c))) (- (margins-across c))) cw ch))) (left (if all 0 (max x0 (+ bx (box-margin-left c))))) (next (if all nil (next-lower flow (+ by cy)))))
		      (if (and (not all) next (or (< (- (min x1 (+ bx (- cw (box-margin-right c)))) left) 0) (> (+ left w) (max x1 left)) (and (not (member (box-kind c) '(:picture :control :table))) (null (given-wide c cw ch)) (> (values (widths c cw ch)) (- x1 x0))))) (setq cy (- next by) at-top nil)
			(progn (lay-inside c w ch nil 0 0 nil nil) (setf (box-x c) (+ ox (if all (put-across c cw) (- left bx))))
			  (if (and (not all) (= tries 0) (multiple-value-bind (a z) (band flow (+ by cy) (box-high c) bx (+ bx cw)) (or (> a x0) (< z x1)))) (setq tries 1) (return)))))))
		(progn (setf (box-wide c) (block-wide c cw cw ch)) (let ((x (put-across c cw))) (setf (box-x c) (+ ox x)) (lay-inside c (box-wide c) ch flow (+ bx x) (+ by cy) nil nil))))
	      (setf (box-y c) (+ oy cy))
	      (cond ((and through (box-through c) (not moved)) (setq up nu down nd))
		    ((and through (box-through c)) (setq y cy at-top nil up (max 0 (box-margin-bottom c)) down (max 0 (- (box-margin-bottom c)))))
		    (t (setq y (+ cy (box-high c)) at-top nil)
		       (let ((m (box-margin-bottom c))) (setq up (max m 0 (box-tail-up c)) down (max (- m) 0 (box-tail-down c)))))))))))
    (setf (box-tail-up b) 0 (box-tail-down b) 0 (box-through b) at-top)
    (setf (box-baseline b) (first-baseline b) (box-last-baseline b) nil)
    (cond (at-top 0)
	  ((or (box-apart b) (/= 0 (box-bottom b)) (not (eq (prop b "height") :auto))) (+ y (joined up down)))	;they end in it
	  (t (setf (box-tail-up b) up (box-tail-down b) down) y))))
(defun first-baseline (b) (dolist (c (box-children b) nil) (if (and (not (out-p c)) (box-baseline c)) (return (+ (box-y c) (box-baseline c))))))
(defun end-baseline (b)				;the last line's
  (or (box-last-baseline b) (let ((best nil)) (dolist (c (box-children b) best) (if (not (out-p c)) (let ((l (end-baseline c))) (if l (setq best (+ (box-y c) l)))))))))
(defun empty-baseline (b)			;of a field with nothing in it: where its text would stand; NIL for what never has any
  (let* ((e (box-element b)) (type (string-downcase (or (and e (attribute e "type")) "text"))))
    (if (and e (or (eq (element-tag e) :select) (and (eq (element-tag e) :input) (not (member type '("range" "color" "image" "hidden") :test #'string=)))))
      (let* ((s (box-style b)) (h (line-height-of s))) (+ (floor (- (box-high b) h) 2) (values (reach (font-of s) h)))) nil)))
(defun box-line-baseline (b)			;for one that stands in a line: NIL if its lower edge is what stands on it
  (case (box-kind b)
    (:picture nil) (:control (or (box-baseline b) (if (and (box-element b) (attribute (box-element b) "type") (member (string-downcase (attribute (box-element b) "type")) '("checkbox" "radio") :test #'string=)) (- (box-high b) (units 2)) (empty-baseline b))))
    ((:table :flex :grid) (box-baseline b)) (t (if (member (prop b "overflow-x") '(:hidden :scroll :auto)) nil (end-baseline b)))))

(defun gap-of (b name whole &optional many) (let ((v (prop b name))) (cond ((eq v :normal) (if many (units (prop b "font-size")) 0)) ((and (null whole) (partly-p v)) 0) (t (units-of v (or whole 0))))))

(defun lay-inside (b wide ch flow bx by high definite)
  "Lays out B, WIDE with its edges. CH: how high its container is, or NIL if that isn't known yet. FLOW: the floats around it, BX BY where it is among them, if it isn't apart. HIGH: its height, if that's been decided. DEFINITE: percentages in it may be of that."
  (declare (fixnum wide bx by))
  (let ((key (cond ((or (box-apart b) (null flow)) (list wide ch high definite)) ((flow-met flow) nil) (t (list wide ch high definite :among)))))	;among others, but no floats: where it is doesn't matter
    (if (and key (equal key (box-done b))) (progn (if (box-wants-high b) (setq *wants-high* t)) b)
      (let* ((outer-flow flow) (outer (prog1 *wants-high* (setq *wants-high* nil))) (apart (or (box-apart b) (null flow))) (flow (if apart (make-flow) flow)) (bx (if apart 0 (+ bx (box-left b)))) (by (if apart 0 (+ by (box-top b)))) (cw (max 0 (- wide (across-edges b)))) (given (or high (given-high b ch) (if (and (ratio-of b) (or (eq b *content-only*) (eq (prop b "height") :auto))) (clamp-high b (by-ratio-high b wide) ch) nil))) (inner (if (and given (or (null high) definite)) (max 0 (- given (down-edges b))) nil)))
	(setf (box-wide b) wide (box-tail-up b) 0 (box-tail-down b) 0 (box-through b) nil (box-baseline b) nil (box-last-baseline b) nil)
	(case (box-kind b)
	  (:picture (setf (box-high b) (or high (nth-value 1 (own-both b (- wide (across-edges b)) ch))))
	   (if (and (null high) (length-p (prop b "width"))) (setf (box-high b) (let ((r (own-ratio b))) (or (given-high b ch) (if r (clamp-high b (+ (down-edges b) (floor (/ cw r))) ch) nil) (box-high b))))))
	  (:control (let ((h (or high (nth-value 1 (own-both b (- wide (across-edges b)) ch))))) (setf (box-high b) h) (if (box-inside b) (let ((lh (lay-lines b cw nil (make-flow) 0 0))) (if (not (eq (element-tag (box-element b)) :textarea)) (move-inside b (floor (- h (down-edges b) lh) 2)))))))
	  (t
	    (let ((h (cond ((and (member (box-kind b) '(:block :cell :caption)) (columns-p (box-style b))) (lay-columns b cw inner))
			   ((box-inside b) (setf (box-lines b) nil) (lay-lines b cw inner flow bx by))
			   (t (ecase (box-kind b) ((:block :cell :caption) (lay-blocks b cw inner flow bx by)) (:flex (lay-flex b cw inner given)) (:grid (lay-grid b cw inner)) (:table (lay-table b cw inner)) ((:row :row-group :column :column-group) 0))))))
	      (declare (fixnum h))
	      (if apart (setq h (max h (flow-lowest-left flow) (flow-lowest-right flow))))
	      (setf (box-high b) (case (box-kind b) (:table (+ h (down-edges b))) (:cell (or high (max (or given 0) (clamp-high b (+ h (down-edges b)) ch)))) (t (or given (clamp-high b (+ h (down-edges b)) ch)))))
	      (if (and (box-through b) (/= 0 (box-high b))) (setf (box-through b) nil)))))
	(if (box-marker b) (lay-marker b))
	(setf (box-wants-high b) *wants-high*) (if outer (setq *wants-high* t))
	(setf (box-done b) (if (or *cut* (and (not (box-apart b)) outer-flow (flow-met outer-flow))) nil key)) b))))
(defun move-inside (b dy)			;what's in it goes down by DY
  (if (/= dy 0)
    (progn
      (dolist (l (box-lines b)) (incf (line-y l) dy) (incf (line-baseline l) dy) (dolist (p (line-pieces l)) (incf (piece-y p) dy) (incf (piece-baseline p) dy) (if (piece-box p) (setf (box-y (piece-box p)) (piece-y p)))))
      (if (box-inside b) (loop for i across (inside-items (box-inside b)) do (case (item-kind i) (:float (incf (box-y (item-box i)) dy)) (:placed (if (box-static-y (item-box i)) (incf (box-static-y (item-box i)) dy))))))
      (dolist (c (box-children b)) (incf (box-y c) dy) (if (box-static-y c) (incf (box-static-y c) dy)))
      (if (box-baseline b) (incf (box-baseline b) dy)) (if (box-last-baseline b) (incf (box-last-baseline b) dy)))))
(defun lay-marker (b)
  (let* ((m (box-marker b)) (s (marker-style m)) (f (font-of s)) (base (or (box-baseline b) (+ (box-top b) (floor (- (line-height-of s) (font-ascent f) (font-descent f)) 2) (font-ascent f)))) (w (case (marker-kind m) (:text (let ((w (nth-value 1 (line-alone f (marker-text m) (eq (style-value s "direction") :rtl))))) (if (eq (style-value s "content") :normal) (+ w (advance f 32)) w))) (t (floor (* 5 (units (style-value s "font-size"))) 4)))))
    (setf (marker-font m) f (marker-y m) base (marker-x m) (if (eq (prop b "direction") :rtl) (- (box-wide b) (box-right b)) (- (box-left b) w)))
    (if (null (box-baseline b)) (setf (box-baseline b) base))))

;;;; Columns of text
(defun lay-columns (b cw ch)			;laid out in one long column, whose lines are then shared out
  (let* ((gap (gap-of b "column-gap" cw t)) (w (prop b "column-width")) (c (prop b "column-count")) (many (cond ((eq w :auto) c) (t (let ((n (max 1 (floor (+ cw gap) (max 64 (+ (units w) gap)))))) (if (integerp c) (min n c) n))))) (one (max 0 (floor (- cw (* gap (1- many))) many))) (flow (make-flow)) (*cut* t) (h (if (box-inside b) (progn (setf (box-lines b) nil) (lay-lines b one nil flow 0 0)) (lay-blocks b one nil flow 0 0))) (h (max h (flow-lowest-left flow) (flow-lowest-right flow))))
    (if (<= many 1) h
      (let ((parts nil))			;what isn't cut: (top bottom moves), in order
	(labels ((gather (x top)
		   (cond ((and (eq x b) (null (box-lines b)) (null (box-children b))) nil)	;nothing in it
			 ((and (box-lines x) (not (member (prop x "break-inside") '(:avoid :avoid-column)))) (dolist (l (box-lines x)) (let ((l l)) (push (list (+ top (line-y l)) (+ top (line-y l) (line-high l)) #'(lambda (dx dy) (move-line l dx dy)) (eq l (car (box-lines x))) x) parts))))
			 ((or (box-lines x) (null (box-children x)) (and (not (eq x b)) (or (not (eq (box-kind x) :block)) (member (prop x "break-inside") '(:avoid :avoid-column))))) (push (list top (+ top (box-high x)) #'(lambda (dx dy) (incf (box-x x) dx) (incf (box-y x) dy)) nil x) parts))
			 (t (dolist (c (box-children x)) (if (not (placed-p (box-style c))) (gather c (+ top (box-y c)))))))))
	  (gather b (- (box-top b))))
	(setq parts (nreverse parts))
	(let ((places nil) (low 0) (high h))
	  (flet ((try (limit) (let ((k 0) (start 0) (out nil) (ok t) (tall 0)) (dolist (p parts) (if (and (> (- (second p) start) limit) (> (first p) start)) (progn (incf k) (setq start (first p)))) (if (> (- (second p) start) limit) (setq ok nil)) (setq tall (max tall (- (second p) start))) (push (cons k start) out)) (values (and ok (< k many)) (nreverse out) tall))))
	    (if (and ch (eq (prop b "column-fill") :auto)) (setq places (nth-value 1 (try ch)) h ch)
	      (progn (setq low (floor h many)) (loop (if (<= (- high low) 32) (return)) (let ((mid (floor (+ low high) 2))) (if (try mid) (setq high mid) (setq low mid)))) (multiple-value-bind (ok pl tall) (try high) (declare (ignore ok)) (setq places pl h tall))))
	    ;; a box whose first line moves goes with it, and its other lines from there
	    (let ((moved nil))
	      (dolist (p parts) (let* ((pl (pop places)) (dx (* (car pl) (+ one gap))) (dy (- (cdr pl))) (x (fifth p)))
		(cond ((null (fourth p)) (let ((m (cdr (assoc x moved)))) (funcall (third p) (- dx (if m (car m) 0)) (- dy (if m (cdr m) 0)))))
		      (t (if (not (eq x b)) (progn (incf (box-x x) dx) (incf (box-y x) dy) (push (list* x dx dy) moved)))))))))
	  h)))))
(defun move-line (l dx dy) (incf (line-x l) dx) (incf (line-y l) dy) (incf (line-baseline l) dy) (dolist (p (line-pieces l)) (incf (piece-x p) dx) (incf (piece-y p) dy) (incf (piece-baseline p) dy) (if (piece-box p) (setf (box-x (piece-box p)) (piece-x p) (box-y (piece-box p)) (piece-y p)))))

;;;; Boxes that are placed, and what's moved
(defstruct (frame (:copier nil)) (x 0) (y 0) (wide 0) (high 0))	;a container of placed boxes: its padding's edge, on the page
(defun holds-placed-p (s) (or (not (eq (style-value s "position") :static)) (holds-fixed-p s)))
(defun holds-fixed-p (s) (or (not (eq (style-value s "transform") :none)) (let ((c (style-value s "contain"))) (and (consp c) (intersection c '(:layout :paint :strict :content))))))
(defun frame-of (b x y) (let ((s (box-style b))) (flet ((w (n) (units (style-value s n)))) (make-frame :x (+ x (w "border-left-width")) :y (+ y (w "border-top-width")) :wide (- (box-wide b) (w "border-left-width") (w "border-right-width")) :high (- (box-high b) (w "border-top-width") (w "border-bottom-width"))))))
(defun place-all (b x y frame fixed cw ch)	;B's border's corner is at X Y on the page, before it's moved. Places all in it that's placed by FRAME or FIXED, and moves what's relative
  (let ((s (box-style b)))
    (if (eq (style-value s "position") :relative) (multiple-value-bind (dx dy) (relative-offset s cw ch) (setf (box-shift-x b) dx (box-shift-y b) dy) (incf x dx) (incf y dy)))
    (if (holds-placed-p s) (setq frame (frame-of b x y))) (if (holds-fixed-p s) (setq fixed frame))
    (let ((cw (- (box-wide b) (across-edges b))) (ch (if (eq (prop b "height") :auto) nil (- (box-high b) (down-edges b)))))
      (flet ((go-on (c f) (if (placed-p (box-style c)) (let ((f (if (eq (prop c "position") :fixed) fixed f))) (place-one c x y f) (place-all c (+ x (box-x c)) (+ y (box-y c)) f fixed cw ch)) (place-all c (+ x (box-x c)) (+ y (box-y c)) f fixed cw ch))))
	(dolist (c (box-children b)) (go-on c frame))
	(if (box-inside b)
	  (loop for i across (inside-items (box-inside b)) do
	    (if (item-box i) (go-on (item-box i) (or (if (eq (item-kind i) :placed) (inline-frame i b x y) nil) frame)))))))))
(defun inline-frame (i b x y)			;an inline element that's relative around I, as a container
  (let ((o (item-parent i)))
    (loop (if (null o) (return nil))
	  (if (holds-placed-p (item-style o))
	    (let ((l nil) (r nil) (tp nil) (bt nil)) (dolist (n (box-lines b)) (dolist (p (line-pieces n)) (if (and (eq (piece-kind p) :span) (eq (item-element (piece-item p)) (item-element o))) (setq l (if l (min l (piece-x p)) (piece-x p)) r (max (or r 0) (+ (piece-x p) (piece-wide p))) tp (if tp (min tp (piece-y p)) (piece-y p)) bt (max (or bt 0) (+ (piece-y p) (piece-high p)))))))
	      (return (if l (make-frame :x (+ x l) :y (+ y tp) :wide (- r l) :high (- bt tp)) nil))))
	  (setq o (item-parent o)))))
(defun aligned-in (how left) (case how ((:end :flex-end :self-end :right) left) (:center (floor left 2)) (t 0)))
(defun place-one (b px py f)			;PX PY: its parent's corner. Chapters 10.3.7 and 10.6.4
  (if (box-area b) (destructuring-bind (x y w h) (box-area b) (setq f (make-frame :x (+ x (frame-x f)) :y (+ y (frame-y f)) :wide w :high h))))
  (let* ((cw (frame-wide f)) (ch (frame-high f)) (sx (+ px (or (box-static-x b) 0) (- (frame-x f)))) (sy (+ py (or (box-static-y b) 0) (- (frame-y f)))))
    (set-edges b cw)
    (flet ((side (name whole) (let ((v (prop b name))) (if (eq v :auto) nil (units-of v whole)))) (auto-p (n) (eq (prop b n) :auto)))
      (let* ((l (side "left" cw)) (r (side "right" cw)) (tp (side "top" ch)) (bt (side "bottom" ch)) (own (eq (box-kind b) :picture)) (control (eq (box-kind b) :control))
	     (w (cond ((or own (and control (not (and l r)))) (own-wide b cw ch)) ((given-wide b cw ch)) ((and l r (not (eq (box-kind b) :table))) (clamp-wide b (- cw l r (margins-across b)) cw ch)) (t (fit-wide b (- cw (or l (if r 0 (max 0 sx))) (or r 0)) cw ch)))) (left (if (and l r) (- cw l r w) 0)))
	(if (and l r) (cond ((and (auto-p "margin-left") (auto-p "margin-right")) (if (>= left 0) (setf (box-margin-left b) (floor left 2) (box-margin-right b) (ceiling left 2)) (setf (box-margin-left b) 0))) ((auto-p "margin-left") (setf (box-margin-left b) (- left (box-margin-right b))))))
	(let ((h (cond (own nil) ((given-high b ch)) ((and tp bt (null (ratio-of b)) (not (eq (box-kind b) :table))) (clamp-high b (- ch tp bt (margins-down b)) ch)) (t nil))))
	  (lay-inside b w ch nil 0 0 h t)
	  (if (box-room b) (destructuring-bind (rw rh across down) (box-room b) (setq sx (+ sx (aligned-in across (- rw w (margins-across b)))) sy (+ sy (aligned-in down (- rh (box-high b) (margins-down b)))))))
	  (let ((left (if (and tp bt) (- ch tp bt (box-high b)) 0))) (if (and tp bt) (cond ((and (auto-p "margin-top") (auto-p "margin-bottom")) (setf (box-margin-top b) (floor left 2))) ((auto-p "margin-top") (setf (box-margin-top b) (- left (box-margin-bottom b)))))))
	  (let ((rtl (and (box-parent b) (eq (prop (box-parent b) "direction") :rtl))))
	    (setf (box-x b) (- (+ (frame-x f) (cond ((and l (not (and r rtl))) (+ l (box-margin-left b))) (r (- cw r (box-margin-right b) w)) (t (+ sx (box-margin-left b))))) px)
		  (box-y b) (- (+ (frame-y f) (cond (tp (+ tp (box-margin-top b))) (bt (- ch bt (box-margin-bottom b) (box-high b))) (t (+ sy (box-margin-top b))))) py))))))))

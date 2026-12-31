;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; Floats, and text in lines beside them. Written from CSS 2.2, chapters 9.4.2, 9.5, 10.8 and 16, CSS Text 3 and CSS Inline 3 (W3C). Ours.
(in-package "WEB-LAYOUT")

;;;; Floats. A FLOW is one space that they share: what's in it goes round them all. Its places are counted from the flow's own corner
(defstruct (flow (:copier nil)) (lefts nil) (rights nil) (top 0 :type fixnum) (lowest-left 0 :type fixnum) (lowest-right 0 :type fixnum) (met nil))	;MET: was there any float, even one of no size. LEFTS, RIGHTS: (edge top . bottom). TOP: no float goes above the one before it
(declaim (inline beside-p))
(defun beside-p (f y end) (declare (fixnum y end)) (let ((a (cadr f)) (b (cddr f))) (declare (fixnum a b)) (and (< a end) (or (> b y) (and (= a b) (> a y))))))	;one without any height counts too, within a line
(defun band (flow y high x0 x1)			;what's free from X0 to X1 for something HIGH at Y
  (declare (fixnum y high x0 x1))
  (let ((end (+ y (max high 1)))) (declare (fixnum end))
    (dolist (f (flow-lefts flow)) (if (and (beside-p f y end) (> (the fixnum (car f)) x0)) (setq x0 (car f))))
    (dolist (f (flow-rights flow)) (if (and (beside-p f y end) (< (the fixnum (car f)) x1)) (setq x1 (car f))))
    (values x0 x1)))
(defun next-lower (flow y)			;where a float ends next, below Y; NIL if none does
  (let ((best nil)) (flet ((look (l) (dolist (f l) (if (and (> (cddr f) y) (or (null best) (< (cddr f) best))) (setq best (cddr f)))))) (look (flow-lefts flow)) (look (flow-rights flow))) best))
(defun some-floats-p (flow) (or (flow-lefts flow) (flow-rights flow)))
(defun place-float (flow left wide high y x0 x1)	;a float's outer size -> where it goes: x and y
  (let ((y (max y (flow-top flow))))
    (loop (multiple-value-bind (a b) (band flow y high x0 x1)
	    (if (or (<= wide (- b a)) (and (= a x0) (= b x1) (notany #'(lambda (f) (beside-p f y (+ y (max 1 high)))) (if left (flow-lefts flow) (flow-rights flow)))))
	      (let ((x (if left a (- b wide))))
		(setf (flow-top flow) y)
		(if (> wide 0) (if left (push (list* (+ x wide) y (+ y high)) (flow-lefts flow)) (push (list* x y (+ y high)) (flow-rights flow))))
		(setf (flow-met flow) t) (if left (setf (flow-lowest-left flow) (max (flow-lowest-left flow) (+ y high))) (setf (flow-lowest-right flow) (max (flow-lowest-right flow) (+ y high))))
		(return (values x y))))
	    (setq y (or (next-lower flow y) (return (values x0 y))))))))
(defun below-floats (flow clear y) (case clear (:left (max y (flow-lowest-left flow))) (:right (max y (flow-lowest-right flow))) (:both (max y (flow-lowest-left flow) (flow-lowest-right flow))) (t y)))
(defun put-float (b flow x0 x1 y cw ch)		;lays the float B out and finds its place. In the flow's places
  (set-edges b cw) (lay-inside b (fit-wide b (- x1 x0) cw ch) ch nil 0 0 nil nil)
  (multiple-value-bind (x y) (place-float flow (eq (prop b "float") :left) (+ (box-wide b) (box-margin-left b) (box-margin-right b)) (+ (box-high b) (box-margin-top b) (box-margin-bottom b)) (below-floats flow (prop b "clear") y) x0 x1)
    (values (+ x (box-margin-left b)) (+ y (box-margin-top b)))))

;;;; Widths of the letters
(defun edge-of (style side whole)		;margin, border and padding of an inline element at one side
  (flet ((len (v) (if (eq v :auto) 0 (units-of v whole))))
    (if (eq side :left) (+ (len (style-value style "margin-left")) (units (style-value style "border-left-width")) (len (style-value style "padding-left"))) (+ (len (style-value style "margin-right")) (units (style-value style "border-right-width")) (len (style-value style "padding-right"))))))
(defun item-edge (i whole) (if (item-going i) 0 (edge-of (item-style i) (if (eq (item-kind i) :open) (if (rtl-p i) :right :left) (if (rtl-p i) :left :right)) whole)))
(defun rtl-p (i) (eq (style-value (item-style i) "direction") :rtl))
;;;; Texts that run both ways: Unicode's Annex 9, and what CSS Writing Modes 3 (2.4) makes of its marks
(defun ways-of (style rtl)			;the marks that stand for an element's edges, or NIL
  (flet ((marks (&rest l) (mapcar #'code-char l)))
    (case (style-value style "unicode-bidi")
      (:embed (list (marks (if rtl #x202B #x202A)) (marks #x202C))) (:bidi-override (list (marks (if rtl #x202E #x202D)) (marks #x202C))) (:isolate (list (marks (if rtl #x2067 #x2066)) (marks #x2069)))
      (:isolate-override (list (marks (if rtl #x2067 #x2066) (if rtl #x202E #x202D)) (marks #x202C #x2069))) (:plaintext (list (marks #x2068) (marks #x2069))) (t nil))))
(defun levels-of (inside style)			;as INSIDE has them. STYLE: the block's
  (if (not (eq (inside-levels inside) :unknown)) (inside-levels inside)
    (setf (inside-levels inside)
	  (let* ((text (inside-text inside)) (n (length text)) (items (inside-items inside)) (rtl (eq (style-value style "direction") :rtl)) (own (style-value style "unicode-bidi")) (over (member own '(:bidi-override :isolate-override))))
	    (if (and (not rtl) (not over) (not (unicode:two-ways-p text)) (not (some #'(lambda (i) (and (eq (item-kind i) :open) (or (rtl-p i) (member (style-value (item-style i) "unicode-bidi") '(:bidi-override :isolate-override))))) items))) nil
	      (let ((levels (make-array (1+ n) :initial-element (if rtl 1 0))) (out nil) (from nil) (open (if over (list (list (list (code-char (if rtl #x202E #x202D))) (list (code-char #x202C)))) nil)) (next 0) (all (length items)))
		(labels ((put (c p) (push c out) (push p from))
			 (begin () (dolist (w (reverse open)) (dolist (c (first w)) (put c nil))))
			 (settle ()			;a paragraph's over
			   (let ((s (coerce (reverse out) 'string)) (places (coerce (reverse from) 'simple-vector)))
			     (multiple-value-bind (l) (unicode:text-levels s :base (if (eq own :plaintext) nil (if rtl 1 0))) (dotimes (k (length s)) (let ((q (svref places k))) (cond ((null q)) ((integerp q) (setf (svref levels q) (aref l k))) (t (push (cons q (aref l k)) (inside-apart inside)))))))
			     (setq out nil from nil))))
		  (begin)
		  (dotimes (p (1+ n))
		    (loop (if (or (>= next all) (> (item-from (svref items next)) p)) (return))
			  (let ((i (svref items next)))
			    (case (item-kind i) (:open (let ((w (ways-of (item-style i) (rtl-p i)))) (push w open) (let ((own (if (member (style-value (item-style i) "unicode-bidi") '(:isolate :isolate-override :plaintext)) i nil))) (dolist (c (first w)) (put c own) (setq own nil))))) (:close (let ((w (pop open))) (dolist (c (second w)) (put c nil)))) (t nil)) (incf next)))
		    (if (< p n) (let ((c (schar text p))) (if (eql c #\Newline) (progn (settle) (setf (svref levels p) (if rtl 1 0)) (begin)) (put c p)))))
		  (settle)
		  (setf (svref levels n) (if (eq own :plaintext) nil (if rtl 1 0)))	;the last: the paragraph's own, NIL if each has another
		  levels)))))))
(defun levelled (box) (let ((i (box-inside box))) (levels-of i (box-style box)) i))	;its text, with its levels known: before anything of it is measured
(defun plain-letter-p (code)			;one that's drawn by itself, whatever's beside it: spaces, and Chinese, Japanese and Korean characters
  (declare (fixnum code)) (or (<= code 32) (= code 160) (<= #x2E80 code #xA4CF) (<= #xAC00 code #xD7A3) (<= #xF900 code #xFAFF) (<= #xFE30 code #xFE4F) (<= #xFF00 code #xFFEF) (= code #xFFFC) (<= #x20000 code #x3FFFF)))
(defun word-end (text p to levels)		;where the word ends that begins at P. Very long ones are cut
  (declare (type simple-string text) (fixnum p to))
  (let ((e (1+ p)) (level (if levels (svref levels p) 0)) (to (min to (+ p 200))))
    (declare (fixnum e to))
    (loop (if (or (>= e to) (plain-letter-p (char-code (schar text e))) (and levels (not (eql level (svref levels e))))) (return e)) (incf e))))
(defun measure (inside whole ch &optional least)	;how far each character is from the start, in SUMS. LEAST: :NARROW or :BROAD, when only the size it would like is asked for
  (let* ((text (inside-text inside)) (n (length text)) (sums (make-array (1+ n) :initial-element 0)) (pure (make-array (1+ n) :initial-element 0)) (edges 0) (x 0) (line-start 0) (pending 0) (levels (let ((l (inside-levels inside))) (if (eq l :unknown) nil l))) (words (or (inside-words inside) (setf (inside-words inside) (make-array (1+ n) :initial-element nil)))))
    (declare (fixnum x n pending line-start edges) (type simple-string text) (type simple-vector words))
    (loop for i across (inside-items inside) do
      (case (item-kind i)
	(:open (incf pending (item-edge i whole)))
	(:close (let ((e (item-edge i whole)) (o (item-mate i))) (if (and o (= (item-from o) (item-from i))) (incf pending e) (progn (incf x e) (incf edges e)))))
	(:box (setf (svref sums (item-from i)) x) (incf x pending) (incf edges pending) (setq pending 0) (setf (svref pure (item-from i)) (- x edges))
	 (let ((b (item-box i))) (set-edges b whole)
	   (incf x (+ (box-margin-left b) (box-margin-right b) (if least (multiple-value-bind (a c) (widths b whole ch) (if (eq least :narrow) a c)) (progn (lay-inside b (fit-wide b whole whole ch) ch nil 0 0 nil nil) (box-wide b)))))))
	(:text
	 (let* ((style (item-style i)) (font (font-of style)) (letter (units (style-value style "letter-spacing"))) (word (units (style-value style "word-spacing"))) (shape (font-shape font)) (wides nil) (word-from 0) (word-to -1))
	   (declare (fixnum letter word word-from word-to))
	   (loop for p from (item-from i) below (item-to i) do
	     (let* ((c (schar text p)) (code (char-code c)))
	       (declare (fixnum code))
	       (setf (svref sums p) x) (incf x pending) (incf edges pending) (setq pending 0) (setf (svref pure p) (- x edges))
	       (if (and shape (>= p word-to) (not (plain-letter-p code)))
		 (let* ((e (word-end text p (item-to i) levels)) (w (or (svref words p) (setf (svref words p) (funcall shape text p e (and levels (oddp (svref levels p))) letter))))) (setq word-from p word-to e wides (word-wides w))))
	       (cond ((< p word-to) (incf x (the fixnum (svref wides (- p word-from))))) ((eql c #\Newline) (setq line-start x)) ((eql c #\Tab) (let* ((v (style-value style "tab-size")) (step (if (consp v) (units (second v)) (floor (* v (+ (advance font 32) letter word)))))) (if (> step 0) (setq x (+ line-start (* step (1+ (floor (- x line-start) step))))))))
		     ((or (= code #xAD) (= code #x200B) (= code #x200C) (= code #x200D) (<= #xFE00 code #xFE0F) (= code #x2060) (= code #xFEFF)))
		     (t (incf x (the fixnum (advance font code))) (if (not (= 0 letter)) (incf x letter)) (if (and (not (= 0 word)) (or (= code 32) (= code 160))) (incf x word))))))))
	(t nil)))
    (incf x pending) (incf edges pending) (setf (svref sums n) x) (setf (svref pure n) (- x edges))
    (values sums pure)))
(defun sums-for (inside whole ch)		;kept until the width that percentages are of changes
  (let ((key (list whole ch)) (boxes (find :box (inside-items inside) :key #'item-kind)))
    (if (and (inside-sums inside) (or (equal key (inside-sum-key inside)) (not (or boxes (inside-partly inside))))) (inside-sums inside)
      (progn (setf (inside-sum-key inside) key) (multiple-value-bind (sums pure) (measure inside whole ch) (setf (inside-pure inside) pure (inside-sums inside) sums))))))

(defun goes-away-p (inside p)			;whether the space at P goes away at a line's end
  (let ((c (schar (inside-text inside) p))) (and (or (eql c #\Space) (eql c #\Tab) (= (char-code c) #x3000)) (let ((i (item-at inside p))) (and i (eq (item-kind i) :text) (not (eq (style-value (item-style i) "white-space-collapse") :break-spaces)) (or (not (= (char-code c) #x3000)) (eq (style-value (item-style i) "white-space-collapse") :collapse)))))))
(defun item-at (inside p) (let ((v (inside-items inside))) (loop for i across v do (if (and (<= (item-from i) p) (< p (item-to i)) (member (item-kind i) '(:text :box))) (return i)))))
;;; A few words by themselves, such as a list's marker or what stands for a picture
(defun line-alone (font text rtl)		;its parts from left to right, each (START END PLACES back wide WORDS x), and how wide all is
  (let* ((n (length text)) (text (coerce text 'simple-string)) (levels (if (or rtl (unicode:two-ways-p text)) (values (unicode:text-levels text :base (if rtl 1 0))) nil)) (words (make-array (1+ n) :initial-element nil)) (places (make-array (1+ n) :initial-element 0)) (x 0) (p 0) (out nil))
    (loop
      (if (>= p n) (return))
      (if (and (font-shape font) (not (plain-letter-p (char-code (schar text p)))))
	(let* ((e (word-end text p n levels)) (w (funcall (font-shape font) text p e (and levels (oddp (aref levels p))) 0))) (setf (svref words p) w) (loop for q from p below e do (setf (svref places q) x) (incf x (svref (word-wides w) (- q p)))) (setq p e))
	(progn (setf (svref places p) x) (incf x (advance font (char-code (schar text p)))) (incf p))))
    (setf (svref places n) x x 0)
    (dolist (r (if levels (unicode:visual-runs text levels (if rtl 1 0)) (list (list 0 n 0))) (values (nreverse out) x))
      (destructuring-bind (a b level) r (let ((w (- (svref places b) (svref places a)))) (push (list a b places (oddp level) w words x) out) (incf x w))))))
(defun line-widths (inside whole ch)		;the least and the most that the text would like
  (let* ((text (inside-text inside)) (n (length text)) (breaks (inside-breaks inside)) (boxes (find :box (inside-items inside) :key #'item-kind)) (a (measure inside whole ch :narrow)) (b (if boxes (measure inside whole ch :broad) a)) (narrow 0) (broad 0) (from 0) (word 0) (floats 0) (indent 0))
    (declare (fixnum n narrow broad from word))
    (let ((anywhere (and (> n 0) (some #'(lambda (i) (and (eq (item-kind i) :text) (eq (style-value (item-style i) "overflow-wrap") :anywhere))) (inside-items inside)))))
      (loop for p from 1 to n do
	(let ((forced (or (= p n) (eql (schar text (1- p)) #\Newline))))
	  (if (or forced (svref breaks p) anywhere)
	    (let ((e p)) (loop (if (and (> e word) (or (eql (schar text (1- e)) #\Newline) (and (eql (schar text (1- e)) #\Space) (goes-away-p inside (1- e))))) (decf e) (return)))
	      (setq narrow (max narrow (- (svref a e) (svref a word)))) (setq word p)
	      (if forced (progn (setq broad (max broad (- (svref b e) (svref b from)))) (setq from p))))))))
    (if (= n 0) (setq narrow (svref a 0) broad (svref a 0)))
    (loop for i across (inside-items inside) do (if (eq (item-kind i) :float) (let ((b (item-box i))) (set-edges b 0) (multiple-value-bind (c d) (widths b 0 ch) (let ((m (+ (box-margin-left b) (box-margin-right b)))) (setq narrow (max narrow (+ c m))) (incf floats (+ d m)))))))
    (values (+ narrow indent) (+ broad floats))))

;;;; Lines
(defstruct (line (:copier nil)) (x 0 :type fixnum) (y 0 :type fixnum) (wide 0 :type fixnum) (high 0 :type fixnum) (baseline 0 :type fixnum) pieces)	;from the box's border's corner. BASELINE: from there too
(defstruct piece kind style element item font text (start 0 :type fixnum) (end 0 :type fixnum) places (level 0) words box (x 0 :type fixnum) (y 0 :type fixnum) (wide 0 :type fixnum) (high 0 :type fixnum) (baseline 0 :type fixnum) (extra 0) first last group)	;KIND: :TEXT, :SPAN (an inline element's background and border), :BOX. PLACES: how far each character is. EXTRA: what justifying adds to each space. LEVEL: odd if it runs from right to left. WORDS: as INSIDE has them
(defstruct (span (:copier nil)) item (shift 0 :type fixnum) font style group (x 0 :type fixnum) first some)	;an inline element that's open. SHIFT: how far below the line's baseline its own is
(defstruct (group (:copier nil)) kind (up 0 :type fixnum) (down 0 :type fixnum) pieces)	;what's lined up with the line's top or bottom, together
(defvar *mode* :standard)

(defun reach (font height) (declare (fixnum height)) (let* ((a (font-ascent font)) (d (font-descent font)) (up (+ a (floor (- height a d) 2)))) (values up (- height up))))	;how far a line of HEIGHT goes above and below the baseline
(defun shifted (align outer-shift outer-font outer-style up down)	;where the baseline goes of something that goes UP and DOWN from it
  (let ((size (units (style-value outer-style "font-size"))))
    (+ outer-shift (cond ((realp align) (- (units align))) (t (case align (:sub (floor size 5)) (:super (- (floor size 3))) (:text-top (- up (font-ascent outer-font))) (:text-bottom (- (font-descent outer-font) down)) (:middle (- (floor (- up down) 2) (floor (font-x-height outer-font) 2))) (t 0)))))))

(defun lay-lines (box cw ch flow bx by)		;the text in BOX, CW wide. BX BY: where its content is in the flow. The height
  (let* ((inside (levelled box)) (text (inside-text inside)) (n (length text)) (breaks (inside-breaks inside)) (sums (sums-for inside cw ch)) (items (inside-items inside)) (many (length items)) (at 0) (style (box-style box)) (root-font (font-of style)) (y 0) (start 0) (lines nil) (open nil) (next-item 0)
	 (indent (units-of (style-value style "text-indent") cw)) (first t) (rtl (eq (style-value style "direction") :rtl)) (strut (line-height-of style)) (late nil) (clamp (style-value style "-webkit-line-clamp")) (float-item 0))
    (declare (fixnum n at y start next-item indent) (type simple-string text) (type simple-vector breaks sums items) (ignorable at late rtl))
    (labels
      ((put-now (i y used)			;a float met in the text. USED: how much of the line is taken before it, or NIL if it's below
	 (let ((b (item-box i)))
	   (multiple-value-bind (x fy) (put-float b flow bx (+ bx cw) (+ by y) cw ch) (declare (ignorable used)) (setf (box-x b) (+ (box-left box) (- x bx)) (box-y b) (+ (box-top box) (- fy by))))))
       (end-of (p) (let ((e p)) (loop (if (and (> e start) (or (eql (schar text (1- e)) #\Newline) (goes-away-p inside (1- e)))) (decf e) (return))) e))
       (floats-to (p y used left)		;floats that stand before P; those with no room beside what's USED wait. T if any was put
	 (let ((some nil))
	   (loop (if (>= float-item many) (return some))
		 (let ((i (svref items float-item)))
		   (cond ((not (eq (item-kind i) :float)) (if (> (item-from i) p) (return some)) (incf float-item))
			 ((> (item-from i) p) (return some))
			 (t (incf float-item) (let ((b (item-box i))) (set-edges b cw) (let ((w (+ (fit-wide b cw cw ch) (box-margin-left b) (box-margin-right b)))) (if (or (null used) (and (null late) (<= w (- left used)))) (progn (put-now i y used) (setq some t)) (setq late (append late (list i)))))))))))))
      (loop
	(if (and (>= start n) (>= next-item many)) (return))
	(dolist (i late) (put-now i y nil)) (setq late nil)
	(floats-to start y nil 0)
	(let ((guess strut) (tries 0) left right end forced)
	  (loop				;again if the line turns out higher than it was thought, and there's less room so
	    (let ((indent (if first indent 0)) (good nil) (saved float-item))
	      (declare (ignorable saved))
	      (setq end nil forced nil)
	      (loop
		(multiple-value-setq (left right) (band flow (+ by y) guess bx (+ bx cw)))
		(let ((room (- right left indent)) (p (1+ start)))
		  (declare (fixnum room p))
		  (setq good nil end nil)
		  (loop
		    (if (> p n) (progn (setq end n) (return)))
		    (if (or (svref breaks p) (= p n))
		      (let* ((e (end-of p)) (w (- (svref sums e) (svref sums start))) (w (if (and (> e 0) (= (char-code (schar text (1- e))) #xAD)) (+ w (hyphen-wide inside (1- e))) w)))
			(declare (fixnum e w))
			(if (and (> w room) (> e start))
			  (progn (setq end (or good (cut-word inside sums start p room) (if (or (> left bx) (< right (+ bx cw))) :lower p))) (return)))
			(setq good p)
			(if (and (< float-item many) (<= (item-from (svref items float-item)) (1- p))) (if (floats-to (1- p) y w room) (progn (multiple-value-setq (left right) (band flow (+ by y) guess bx (+ bx cw))) (setq room (- right left indent)))))
			(if (eql (schar text (1- p)) #\Newline) (progn (setq end p forced t) (return)))))
		    (incf p)))
		(if (eq end :lower) (setq y (- (or (next-lower flow (+ by y)) (+ by y 64)) by)) (return)))
	      (if (>= start n) (setq end n))
	      ;; the line's pieces
	      (multiple-value-bind (line new-open new-next) (make-line-of box inside start end (end-of end) open next-item (- left bx) (+ y 0) (- right left) indent (or forced (>= end n)) root-font strut)
		(if (and (> (line-high line) guess) (some-floats-p flow) (< (incf tries) 3) (multiple-value-bind (a b) (band flow (+ by y) (line-high line) bx (+ bx cw)) (or (> a left) (< b right)))) (setq guess (line-high line))
		  (progn (setq open new-open next-item new-next) (push line lines) (incf y (line-high line)) (return))))))
	  (setq first nil start end)
	  (if (and (integerp clamp) (= (length lines) clamp) (< start n)) (return))))
      (dolist (i late) (put-now i y nil)) (setq late nil) (floats-to n y nil 0)
      (setf (box-lines box) (delete-if #'(lambda (l) (and (null (line-pieces l)) (= 0 (line-high l)))) (nreverse lines)))
      (let ((l (box-lines box))) (setf (box-baseline box) (if l (line-baseline (car l)) nil) (box-last-baseline box) (if l (line-baseline (car (last l))) nil)))
      y)))
(defun hyphen-wide (inside p) (let ((i (item-at inside p))) (if i (advance (font-of (item-style i)) 45) 0)))
(defun cut-word (inside sums start p room)	;where a word that's too long for any line may be cut, if it may; NIL if not
  (let ((i (item-at inside start)))
    (if (and i (or (member (style-value (item-style i) "overflow-wrap") '(:anywhere :break-word)) (eq (style-value (item-style i) "word-break") :break-word)) (eq (style-value (item-style i) "text-wrap-mode") :wrap))
      (let ((k (1+ start)) (text (inside-text inside))) (loop (if (or (>= (1+ k) p) (> (- (svref sums (1+ k)) (svref sums start)) room)) (return)) (incf k)) (loop (if (and (< k p) (follows-p (schar text k))) (incf k) (return))) (if (< k p) k nil)) nil)))

(defun make-line-of (box inside start end seen open next left y room indent last root-font strut)
  "One line, of the characters from START to END; those up to SEEN are seen. OPEN: the inline elements that go on into it, NEXT: the first thing that hasn't been in a line."
  (declare (fixnum start end seen next left y room indent strut))
  (let* ((items (inside-items inside)) (many (length items)) (text (inside-text inside)) (pure (inside-pure inside)) (style (box-style box)) (pieces nil) (x 0) (up 0) (down 0) (some nil) (groups nil) (spaces 0) (extra 0) (levels (inside-levels inside)) (base-level (if levels (or (svref levels (length text)) (if (< start end) (reduce #'min (loop for p from start below end collect (svref levels p))) 0)) 0)) (blank (let ((p seen)) (if levels (loop (if (and (> p start) (space-p (schar text (1- p)))) (decf p) (return)))) p)) (rtl (oddp base-level)) (root (make-span :font root-font :style style)) (open (mapcar #'(lambda (s) (make-span :item (span-item s) :shift (span-shift s) :font (span-font s) :style (span-style s) :group (if (span-group s) (let ((g (make-group :kind (group-kind (span-group s))))) g) nil) :x 0)) open)))
    (declare (fixnum x up down spaces many))
    (labels
      ((level-at (p) (if (>= p blank) base-level (svref levels p)))	;spaces at the end run as the paragraph does
       (higher (span u d) (let ((s (span-shift span)) (g (span-group span))) (if g (setf (group-up g) (max (group-up g) (- u s)) (group-down g) (max (group-down g) (+ d s))) (setq up (max up (- u s)) down (max down (+ d s))))))
       (add (p span) (push p pieces) (let ((g (span-group span))) (if g (progn (setf (piece-group p) g) (pushnew g groups)))))
       (inmost () (or (car open) root))
       (strut-of (span) (multiple-value-bind (u d) (reach (span-font span) (line-height-of (span-style span))) (higher span u d)))
       (close-span (span whole)			;the part of it that's in this line
	 (let* ((s (span-style span)) (f (span-font span)) (whole-edge (dots-of box)) (pt (+ (units (style-value s "border-top-width")) (units-of (style-value s "padding-top") whole-edge))) (pb (+ (units (style-value s "border-bottom-width")) (units-of (style-value s "padding-bottom") whole-edge)))
		(ml (if (span-first span) (let ((m (style-value s (if rtl "margin-right" "margin-left")))) (if (eq m :auto) 0 (units-of m whole-edge))) 0)) (mr (if whole (let ((m (style-value s (if rtl "margin-left" "margin-right")))) (if (eq m :auto) 0 (units-of m whole-edge))) 0)))
	   (if (or (span-some span) (> (- x (span-x span)) 0))
	     (add (make-piece :kind :span :style s :element (item-element (span-item span)) :item (span-item span) :x (+ (span-x span) ml) :wide (- x (span-x span) ml mr) :y (- (span-shift span) (font-ascent f) pt) :high (+ (font-ascent f) (font-descent f) pt pb) :baseline (span-shift span) :first (span-first span) :last whole) span)))))
      (dolist (s open) (if (or (not (eq *mode* :quirks))) (strut-of s)))
      (loop
	(if (>= next many) (return))
	(let* ((i (svref items next)) (kind (item-kind i)))
	  (if (or (> (item-from i) end) (and (= (item-from i) end) (< end (length text)) (not (eq kind :close)))) (return))
	  (case kind
	    (:text
	      (let* ((a (max start (item-from i))) (b (min (item-to i) seen)) (span (inmost)))
		(if (> (min (item-to i) end) a) (progn (setq some t) (setf (span-some span) t) (if (or (eq *mode* :quirks) t) (strut-of span))))
		(if (> b a)
		  (let ((w (- (svref pure b) (svref pure a))) (hyphen (and (= b end) (< end (length text)) (= (char-code (schar text (1- b))) #xAD))) (font (span-font span)))
		    (loop for p from a below b do (if (eql (schar text p) #\Space) (incf spaces)))
		    (if hyphen (incf w (advance font 45)))
		    (loop			;one for each part that runs one way
		      (let* ((level (if levels (level-at a) 0)) (e (if levels (let ((e (1+ a))) (loop (if (or (>= e b) (not (eql level (level-at e)))) (return e)) (incf e))) b)) (part (if (= e b) w (- (svref pure e) (svref pure a)))))
			(add (make-piece :kind :text :style (span-style span) :element (item-element i) :item i :font font :text text :start a :end e :places pure :level level :words (inside-words inside) :x x :wide part :y (- (span-shift span) (font-ascent font)) :high (+ (font-ascent font) (font-descent font)) :baseline (span-shift span) :last (and hyphen (= e b))) span)
			(incf x part) (decf w part) (setq a e) (if (>= a b) (return))))))
		(if (> (item-to i) end) (return))))
	    (:box
	      (let* ((b (item-box i)) (span (inmost)) (outer (+ (box-high b) (box-margin-top b) (box-margin-bottom b))) (base (box-line-baseline b)) (u (if base (+ (box-margin-top b) base) outer)) (d (- outer u)) (align (prop b "vertical-align")) (g (if (member align '(:top :bottom)) (let ((g (make-group :kind align))) (push g groups) g) nil)) (s (make-span :shift (if g 0 (shifted align (span-shift span) (span-font span) (span-style span) u d)) :group (or g (span-group span)))))
		(setq some t) (dolist (o open) (setf (span-some o) t))
		(higher s u d)
		(add (make-piece :kind :box :box b :style (box-style b) :element (box-element b) :item i :x (+ x (box-margin-left b)) :y (+ (- (span-shift s) u) (box-margin-top b)) :wide (box-wide b) :high (box-high b) :baseline (span-shift s)) s)
		(incf x (+ (box-wide b) (box-margin-left b) (box-margin-right b)))))
	    (:open
	      (let* ((span (inmost)) (s (item-style i)) (f (font-of s)) (align (style-value s "vertical-align")) (g (if (member align '(:top :bottom)) (let ((g (make-group :kind align))) (push g groups) g) (span-group span))))
		(multiple-value-bind (u d) (reach f (line-height-of s))
		  (let ((new (make-span :item i :font f :style s :x x :first (not (item-going i)) :group g :shift (if (member align '(:top :bottom)) 0 (shifted align (span-shift span) (span-font span) (span-style span) u d)))) (e (item-edge i (dots-of box))))
		    (if (/= e 0) (setq some t)) (incf x e) (push new open)
		    (if (or (has-edges-p s) (eq *mode* :standard)) (higher new u d)) (if (has-edges-p s) (setf (span-some new) t some t))))))
	    (:close
	      (let ((span (pop open)) (e (item-edge i (dots-of box)))) (if span (progn (if (/= e 0) (setq some t)) (incf x e) (close-span span (not (item-going i))) (if (and (span-some span) open) (setf (span-some (car open)) t))))))
	    (:placed (let ((b (item-box i))) (setf (box-parent b) box) (push (make-piece :kind :placed :box b :item i :x x :baseline (if some 1 0)) pieces)))
	    (t nil))
	  (incf next)))
      (dolist (s open) (close-span s nil))
      (if levels (setq pieces (in-order-seen pieces #'level-at base-level (dots-of box) (inside-apart inside))))
      (let ((all pieces) (high 0) (base 0))
	(declare (fixnum high base))
	(if some
	  (progn
	    (if (or (not (eq *mode* :quirks)) (some #'(lambda (p) (and (eq (piece-kind p) :text) (null (item-parent (piece-item p))))) pieces) (null (cdr pieces))) (multiple-value-bind (u d) (reach root-font strut) (setq up (max up u) down (max down d))))
	    (dolist (g groups) (let ((h (+ (group-up g) (group-down g)))) (if (> h (+ up down)) (if (eq (group-kind g) :top) (setq down (- h up)) (setq up (- h down))))))
	    (setq high (+ up down) base up)))
	;; across
	(let* ((align (style-value style "text-align")) (over (- room indent x)) (final (style-value style "text-align-last")) (align (if last (if (eq final :auto) (if (eq align :justify) :start align) final) align))
	       (dx (+ left (if (> over 0) (case align ((:right :-webkit-right) (if rtl over (+ indent over))) ((:center :-webkit-center) (+ (if rtl 0 indent) (floor over 2))) (:end (if rtl 0 (+ indent over))) ((:start :justify :justify-all) (if rtl over indent)) (t (if rtl 0 indent))) (if rtl over indent)))))
	  (if (and (member align '(:justify :justify-all)) (> over 0) (> spaces 0)) (progn (setq extra (floor over spaces)) (if rtl (decf dx (- over (- over (* extra spaces)))))))	;it grows to the right, so it begins that much further left
	  (dolist (p all)
	    (let* ((g (piece-group p)) (gb (if g (case (group-kind g) (:top (group-up g)) (t (- high (group-down g)))) base)))
	      (incf (piece-x p) dx)
	      (if (eq (piece-kind p) :placed) (let* ((b (piece-box p)) (in (inline-first-p b))) (setf (box-static-x b) (+ (box-left box) (if in (piece-x p) left)) (box-static-y b) (+ (box-top box) y (if (and (not in) (= 1 (piece-baseline p))) high 0))))
		(progn (incf (piece-x p) (box-left box)) (incf (piece-y p) (+ (box-top box) y gb)) (incf (piece-baseline p) (+ (box-top box) y gb))))
	      (if (eq (piece-kind p) :box) (setf (box-x (piece-box p)) (piece-x p) (box-y (piece-box p)) (piece-y p)))))
	  (let ((seen-pieces (nreverse (delete :placed all :key #'piece-kind))))
	    (if (> extra 0) (spread seen-pieces extra text))
	    (move-relative seen-pieces box)
	    (values (make-line :x (+ (box-left box) dx) :y (+ (box-top box) y) :wide (if (> extra 0) (- room indent) x) :high high :baseline (+ (box-top box) y base) :pieces seen-pieces) open next)))))))
;;; A line that runs both ways: its pieces, made one after another as they're read, are put as they're seen. An inline element may come apart so; its left and right edges are where its first and last parts are
(defun in-order-seen (pieces level-at base whole apart)	;PIECES: the last first, each element after what's in it. The same way back. APART: (item . level) for each element that's isolated: at its edges there's something of that level, though nothing's seen of it
  (let* ((spans nil) (within nil) (atoms nil) (levels nil) (level base))	;SPANS: (item piece . the numbers of its atoms, as they're seen)
    (dolist (p pieces) (if (eq (piece-kind p) :span) (push (list (piece-item p) p) spans)))
    (labels ((around (p) (let ((l nil) (i (item-parent (piece-item p)))) (loop (if (null i) (return l)) (let ((s (assoc i spans :test #'eq))) (if s (push s l))) (setq i (item-parent i)))))	;the elements it's in, the outermost first
	     (edges (p) (if apart (let ((now (remove-if-not #'(lambda (i) (assoc i apart :test #'eq)) (around-items p)))) (dolist (i (set-exclusive-or now within :test #'eq)) (push nil atoms) (push (cdr (assoc i apart :test #'eq)) levels)) (setq within now)))))
      (dolist (p (reverse pieces))
	(case (piece-kind p)
	  (:span (if (some #'(lambda (a) (and a (member (piece-item p) (around-items a) :test #'eq))) atoms) nil (progn (edges p) (push p atoms) (push level levels))))	;one with nothing in it stands by itself
	  (t (case (piece-kind p) (:text (setq level (piece-level p))) (:box (setq level (funcall level-at (item-from (piece-item p))))) (t nil)) (edges p) (push p atoms) (push level levels))))
      (let* ((v (coerce (nreverse atoms) 'simple-vector)) (l (coerce (nreverse levels) 'simple-vector)) (n (length v)) (x 0) (open nil) (out nil))
	(loop for deep from (reduce #'max l :initial-value 0) downto 1 do	;rule L2
	  (let ((i 0)) (loop (if (>= i n) (return)) (if (>= (svref l i) deep) (let ((j i)) (loop (if (and (< j n) (>= (svref l j) deep)) (incf j) (return))) (setf (subseq v i j) (reverse (subseq v i j)) (subseq l i j) (reverse (subseq l i j))) (setq i j)) (incf i)))))
	(if (some #'null v) (setq v (remove nil v) n (length v)))
	(dotimes (k n) (dolist (s (around (svref v k))) (setf (cddr s) (cons k (cddr s)))))
	(flet ((edge (s side k)			;what the element's edge takes there: whole, and its margin. 0 if it isn't there
		 (let* ((p (second s)) (style (piece-style p)) (rtl (eq (style-value style "direction") :rtl)) (there (if (eq side :left) (and (= k (reduce #'min (cddr s))) (if rtl (piece-last p) (piece-first p))) (and (= k (reduce #'max (cddr s))) (if rtl (piece-first p) (piece-last p))))))
		   (if there (values (edge-of style side whole) (let ((m (style-value style (if (eq side :left) "margin-left" "margin-right")))) (if (eq m :auto) 0 (units-of m whole))) t) (values 0 0 nil)))))
	  (flet ((shut (k)			;the inmost one that's open ends here; K: the last atom in it
		   (destructuring-bind (s new) (pop open) (multiple-value-bind (e m there) (edge s :right k) (incf x e) (setf (piece-wide new) (- x m (piece-x new)) (piece-last new) there)) (push new out))))
	    (dotimes (k n)
	      (let* ((p (svref v k)) (in (around p)) (now (reverse (mapcar #'first open))) (same (or (mismatch now in :test #'eq) (length in))))
		(loop (if (> (length open) same) (shut (1- k)) (return)))
		(dolist (s (nthcdr same in)) (let ((new (copy-piece (second s)))) (multiple-value-bind (e m there) (edge s :left k) (setf (piece-x new) (+ x m) (piece-first new) there) (incf x e)) (push (list s new) open)))
		(let ((margin (case (piece-kind p) (:box (box-margin-left (piece-box p))) (t 0)))) (setf (piece-x p) (+ x margin)) (incf x (if (eq (piece-kind p) :placed) 0 (+ margin (piece-wide p) (if (eq (piece-kind p) :box) (box-margin-right (piece-box p)) 0)))))
		(push p out)))
	    (loop (if open (shut (1- n)) (return)))))
	out))))
(defun around-items (p) (let ((l nil) (i (item-parent (piece-item p)))) (loop (if (null i) (return l)) (push i l) (setq i (item-parent i)))))
(defun inline-first-p (b) (style-inline (box-style b)))	;whether it would have stood in the line if it weren't placed
(defun dots-of (box) (- (box-wide box) (box-left box) (box-right box)))	;the width of its content
(defun has-edges-p (s) (or (not (eql 0 (style-value s "border-left-width"))) (not (eql 0 (style-value s "border-right-width"))) (not (eql 0 (style-value s "padding-left"))) (not (eql 0 (style-value s "padding-right"))) (not (member (style-value s "margin-left") '(0 :auto))) (not (member (style-value s "margin-right") '(0 :auto)))))
(defun spread (pieces extra text)		;each space gets EXTRA, and what comes after it moves
  (let ((moved nil) (add 0))			;by place across: pieces in the order they're drawn may lie in one another
    (dolist (p (sort (copy-list (remove :text pieces :key #'piece-kind :test-not #'eq)) #'< :key #'piece-x))
      (let ((k (count #\Space text :start (piece-start p) :end (piece-end p)))) (push (list (piece-x p) (+ (piece-x p) (piece-wide p)) add (* k extra)) moved) (setf (piece-extra p) extra) (incf add (* k extra))))
    (flet ((moved-by (x) (let ((d 0)) (dolist (m moved d) (if (>= x (second m)) (setq d (max d (+ (third m) (fourth m)))) (if (>= x (first m)) (setq d (max d (third m)))))))))
      (dolist (p pieces) (let* ((a (moved-by (piece-x p))) (b (moved-by (+ (piece-x p) (piece-wide p))))) (incf (piece-x p) a) (incf (piece-wide p) (- b a)) (if (eq (piece-kind p) :box) (setf (box-x (piece-box p)) (piece-x p))))))))

(defun relative-offset (style cw ch)		;how far position: relative moves it
  (flet ((side (name whole) (let ((v (style-value style name))) (if (or (eq v :auto) (and (null whole) (partly-p v))) nil (units-of v (or whole 0))))))
    (let ((l (side "left" cw)) (r (side "right" cw)) (tp (side "top" ch)) (b (side "bottom" ch))) (values (cond ((and l r (eq (style-value style "direction") :rtl)) (- r)) (l l) (r (- r)) (t 0)) (cond (tp tp) (b (- b)) (t 0))))))
(defun move-relative (pieces box)
  (dolist (p pieces)
    (let ((i (if (eq (piece-kind p) :span) (piece-item p) (item-parent (piece-item p)))) (x 0) (y 0))
      (loop (if (null i) (return)) (if (eq (style-value (item-style i) "position") :relative) (multiple-value-bind (dx dy) (relative-offset (item-style i) (dots-of box) nil) (incf x dx) (incf y dy))) (setq i (item-parent i)))
      (if (or (/= x 0) (/= y 0)) (progn (incf (piece-x p) x) (incf (piece-y p) y) (incf (piece-baseline p) y) (if (eq (piece-kind p) :box) (setf (box-x (piece-box p)) (piece-x p) (box-y (piece-box p)) (piece-y p))))))))

;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; From elements to boxes: what's shown of a document, in the shape that it's laid out in. Written from CSS 2.2 (chapters 9, 12 and 17), CSS Display 3, CSS Lists 3 and CSS Text 3 (W3C). Ours.
;;; A box that holds text has INSIDE: all its text in one string, with what else is in the lines standing in it as one character each. So where lines may break, and how wide each letter is, is found out once, however often it's laid out.
(in-package "WEB-LAYOUT")

;;;; Lengths are whole numbers of 64ths of a pixel, so that sums come out the same whichever way they're added up
(declaim (inline units dots))
(defun units (x) (if (integerp x) (* 64 x) (floor (* x 64))))
(defun dots (u) (/ u 64.0))
(defconstant +most+ 2147483648)			;as good as endless
(defun units-of (v whole)			;a computed length, where percentages are of WHOLE units
  (cond ((integerp v) (* 64 v)) ((realp v) (max (- +most+) (min +most+ (floor (* v 64))))) ((eq (car v) :percent) (let ((p (cdr v))) (if (integerp p) (floor (* whole p) 100) (floor (* whole (/ p 100.0)))))) (t (max (- +most+) (min +most+ (floor (* 64 (resolve v (/ whole 64.0)))))))))
(defun text-number (s) (if s (let ((p (position-if-not #'(lambda (c) (find c '(#\Space #\Newline #\Tab))) s))) (if p (multiple-value-bind (n) (parse-integer s :start p :junk-allowed t) n) nil)) nil))	;as attributes have them
(defun length-p (v) (or (realp v) (and (consp v) (or (eq (car v) :percent) (eq (car v) :calc)))))
(defun partly-p (v) (and (consp v) (web-style::percent-in-p v)))	;whether it needs a whole

;;;; Fonts
(defstruct (font (:copier nil)) handle (size 16.0) (ascent 0 :type fixnum) (descent 0 :type fixnum) (line 0 :type fixnum) (x-height 0 :type fixnum) (known (make-array 1024 :initial-element nil)) (more (make-hash-table)) width shape)	;in units. SHAPE: a function that shapes a whole word (see WORD), or NIL: then letters stand one after another. LINE: how high a line is with line-height: normal. WIDTH: a function, a character's code -> units
(defvar *find-font* nil)			;(families size weight slanted small-caps stretch axes) -> FONT. STRETCH in percent; AXES as font-variation-settings has them
(defvar *picture-size* nil)			;element or address -> its width and height in pixels, or NIL if they aren't known
(defun advance (font code)
  (declare (fixnum code))
  (if (< code 1024) (or (svref (font-known font) code) (setf (svref (font-known font) code) (funcall (font-width font) code)))
    (or (gethash code (font-more font)) (setf (gethash code (font-more font)) (funcall (font-width font) code)))))
(defvar *fonts* nil)				;a table for one layout: style -> FONT
(defun font-of (style) (or (gethash style *fonts*) (setf (gethash style *fonts*) (funcall *find-font* (style-value style "font-family") (style-value style "font-size") (style-value style "font-weight") (not (eq (style-value style "font-style") :normal)) (not (eq (style-value style "font-variant-caps") :normal)) (style-value style "font-stretch") (style-value style "font-variation-settings")))))
(defun line-height-of (style) (let ((v (style-value style "line-height"))) (cond ((eq v :normal) (font-line (font-of style))) ((consp v) (units (* (cdr v) (style-value style "font-size")))) (t (units v)))))

;;;; Boxes
(defstruct (box (:copier nil))
  element style kind part parent children	;KIND: :BLOCK :FLEX :GRID :TABLE :ROW-GROUP :ROW :CELL :CAPTION :COLUMN :COLUMN-GROUP :PICTURE :CONTROL. PART: :BEFORE and so on, or :ANONYMOUS
  inside lines					;for one with text: INSIDE as below, and the LINEs it came to
  marker placed table (level nil) (apart nil)	;MARKER: a list item's. PLACED: boxes whose place is by this one: absolute ones. LEVEL: :INLINE if it stands in a line. APART: what's in it doesn't mix with what's outside: floats, margins
  (x 0 :type fixnum) (y 0 :type fixnum) (wide 0 :type fixnum) (high 0 :type fixnum)	;of its border's edge, from its parent's
  (margin-top 0 :type fixnum) (margin-right 0 :type fixnum) (margin-bottom 0 :type fixnum) (margin-left 0 :type fixnum)
  (top 0 :type fixnum) (right 0 :type fixnum) (bottom 0 :type fixnum) (left 0 :type fixnum)	;border and padding together
  (shift-x 0 :type fixnum) (shift-y 0 :type fixnum)	;what position: relative moves it by, when it's drawn
  (scroll-x 0 :type fixnum) (scroll-y 0 :type fixnum)	;how far what's in it is scrolled
  (scroll-wide 0 :type fixnum) (scroll-high 0 :type fixnum)	;how far what's in it goes
  baseline last-baseline narrow broad empty-known	;BASELINE: from its top, or NIL. NARROW, BROAD: the least and the most width that it'd like, once found
  (tail-up 0 :type fixnum) (tail-down 0 :type fixnum) through	;margins at its end that go on into what follows: the largest above and below nothing. THROUGH: there's nothing in it, and margins join through it
  address area room done wants-high static-x static-y edges ideal rows)			;DONE: what it was laid out with, so it isn't again. STATIC-X Y: where an absolute one would have been. EDGES: a cell's borders, joined with its neighbours'. IDEAL: a table's columns' least and most widths. ADDRESS: a picture's that no element has. ROOM: of one that's placed in a flexible box or a grid: how wide and high what it's aligned in is, and how, both ways. AREA: the part of a grid that it's placed by
(defmethod print-object ((b box) stream) (print-unreadable-object (b stream) (format stream "BOX ~A ~A~@[ ~A~]" (box-kind b) (if (box-element b) (element-name (box-element b)) "-") (box-part b))))
(defmacro prop (box name) `(style-value (box-style ,box) ,name))
(defun floats-p (b) (not (eq (prop b "float") :none)))
(defun placed-p (style) (member (style-value style "position") '(:absolute :fixed)))
(defun out-p (b) (or (floats-p b) (placed-p (box-style b))))
(defstruct (marker (:copier nil)) kind text style font (x 0) (y 0))	;KIND: :TEXT, :DISC, :CIRCLE, :SQUARE, :OPEN, :CLOSED or (:URL ...)

;;; What's in a box of text
(defstruct (word (:copier nil)) (wides (vector) :type simple-vector) (wide 0 :type fixnum) glyphs)	;letters that were shaped together. WIDES: how wide each character is. GLYPHS: (which-character face glyph x y) from the word's left end and the baseline: for whoever draws
(defstruct (inside (:copier nil)) (text "" :type simple-string) items breaks sums pure partly sum-key apart (levels :unknown) words)	;LEVELS: how deep each character is in texts of the other direction, odd: from right to left; NIL if all runs to the right. WORDS: a WORD at each character where one begins. ITEMS: a vector, in order. BREAKS: by character, whether a line may break before it. SUMS: by character, how far it is from the start, with the edges of inline elements. PURE: without them. PARTLY: some widths are percentages
(defstruct (item (:copier nil) (:constructor new-item (kind style element from))) kind style element (from 0 :type fixnum) (to 0 :type fixnum) box mate going on (parent nil))	;KIND: :TEXT :OPEN :CLOSE :BOX :FLOAT :PLACED. GOING: an :OPEN that goes on from before a block, or a :CLOSE that isn't the end

;;;; Building. A list of what's in the lines, and blocks between
(defvar *document* nil) (defvar *counters* nil) (defvar *quote-depth* 0)
(defconstant +deepest+ 400)
(defun counter-value (name) (let ((c (assoc name *counters* :test #'string=))) (if c (cadr c) 0)))	;*COUNTERS*: ((name value element) ...), the inmost first
(defun count-for (e style)			;counters of an element, before what's in it. LIST-ITEM is there for all lists
  (let ((r (style-value style "counter-reset")) (i (style-value style "counter-increment")) (s (style-value style "counter-set")))
    (if (consp r) (dolist (x r) (setq *counters* (cons (list (car x) (cdr x) (and e (parent-element e))) (remove-if #'(lambda (c) (and (string= (car c) (car x)) (eq (third c) (and e (parent-element e))))) *counters*)))))
    (flet ((change (l f) (if (consp l) (dolist (x l) (let ((c (assoc (car x) *counters* :test #'string=))) (if (null c) (progn (setq c (list (car x) 0 (and e (parent-element e)))) (push c *counters*))) (setf (cadr c) (funcall f (cadr c) (cdr x))))))))
      (change i #'+) (change s #'(lambda (a b) (declare (ignore a)) b)))))
(defun letters-of (n alphabet) (if (< n 1) (format nil "~D" n) (let ((l nil) (k (length alphabet))) (loop (if (<= n 0) (return (coerce l 'string))) (decf n) (push (char alphabet (mod n k)) l) (setq n (floor n k))))))
(defun counter-text (n style)
  (cond ((stringp style) style)
	(t (case style (:decimal (format nil "~D" n)) (:decimal-leading-zero (format nil "~2,'0D" n)) ((:lower-alpha :lower-latin) (letters-of n "abcdefghijklmnopqrstuvwxyz")) ((:upper-alpha :upper-latin) (letters-of n "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
	     (:lower-greek (letters-of n (map 'string #'code-char '(945 946 947 948 949 950 951 952 953 954 955 956 957 958 959 960 961 963 964 965 966 967 968 969))))
	     (:lower-roman (if (< 0 n 4000) (string-downcase (format nil "~@R" n)) (format nil "~D" n))) (:upper-roman (if (< 0 n 4000) (format nil "~@R" n) (format nil "~D" n)))
	     (:cjk-decimal (map 'string #'(lambda (c) (if (digit-char-p c) (code-char (aref '#(#x3007 #x4e00 #x4e8c #x4e09 #x56db #x4e94 #x516d #x4e03 #x516b #x4e5d) (digit-char-p c))) c)) (format nil "~D" n)))
	     (:hiragana (letters-of n (map 'string #'code-char (append (loop for i from #x3042 to #x304a by 2 collect i) (loop for i from #x304b to #x3061 by 2 collect i) '(#x3064 #x3066 #x3068 #x306a #x306b #x306c #x306d #x306e #x306f #x3072 #x3075 #x3078 #x307b #x307e #x307f #x3080 #x3081 #x3082 #x3084 #x3086 #x3088 #x3089 #x308a #x308b #x308c #x308d #x308f #x3092 #x3093)))))
	     (:disc (string (code-char #x2022))) (:circle (string (code-char #x25e6))) (:square (string (code-char #x25aa))) (:disclosure-open (string (code-char #x25be))) (:disclosure-closed (string (code-char #x25b8))) (:none "") (t (format nil "~D" n))))))
(defun quote-mark (style opening)
  (let* ((q (style-value style "quotes")) (l (if (consp q) q (if (eq q :none) nil (mapcar #'(lambda (c) (string (code-char c))) '(#x201c #x201d #x2018 #x2019)))))
	 (depth (if opening (prog1 *quote-depth* (incf *quote-depth*)) (setq *quote-depth* (max 0 (1- *quote-depth*))))) (n (floor (length l) 2)))
    (if (= n 0) "" (nth (+ (* 2 (min depth (1- n))) (if opening 0 1)) l))))
(defun content-text (content style e)		;what CONTENT puts there, as one text; pictures are left out for now
  (format nil "~{~A~}" (mapcar #'(lambda (x) (cond ((stringp x) x) ((eq x :open-quote) (quote-mark style t)) ((eq x :close-quote) (quote-mark style nil)) ((eq x :no-open-quote) (incf *quote-depth*) "") ((eq x :no-close-quote) (setq *quote-depth* (max 0 (1- *quote-depth*))) "")
    ((consp x) (case (car x) (:attr (or (attribute e (second x)) "")) (:counter (counter-text (counter-value (second x)) (or (third x) :decimal))) (:counters (let ((l (nreverse (mapcar #'cadr (remove (second x) *counters* :key #'car :test-not #'string=))))) (format nil (concatenate 'string "~{~A~^" (tildes (third x)) "~}") (mapcar #'(lambda (n) (counter-text n (or (fourth x) :decimal))) (or l '(0)))))) (t ""))) (t ""))) content)))
(defun tildes (s) (if (find #\~ s) (format nil "~{~A~}" (map 'list #'(lambda (c) (if (eql c #\~) "~~" (string c))) s)) s))

(defun kind-of-display (d) (case d ((:block :flow-root :list-item :inline-block) :block) ((:flex :inline-flex) :flex) ((:grid :inline-grid) :grid) ((:table :inline-table) :table) ((:table-row-group :table-header-group :table-footer-group) :row-group) (:table-row :row) (:table-cell :cell) (:table-caption :caption) (:table-column :column) (:table-column-group :column-group) (t :inline)))
(defun picture-p (e) (case (element-tag e) ((:img :video :canvas :iframe :embed :svg :audio) t) (:object (and (attribute e "data") (null (node-first e)))) (:input (equalp (attribute e "type") "image")) (t (string= (element-name e) "svg"))))
(defun control-p (e) (member (element-tag e) '(:input :select :textarea :meter :progress)))	;a BUTTON has a tree of its own in it
(defun windows-own-p (e)			;whether its OVERFLOW is the window's: the first of these two that has any
  (and e (or (eq (element-tag e) :html) (and (eq (element-tag e) :body) (parent-element e) (element-style (parent-element e)) (eq (style-value (element-style (parent-element e)) "overflow-x") :visible)))))
(defun new-box (e style kind parent) (let ((b (make-box :element e :style style :kind kind :parent parent))) (if (or (member (style-value style "display") '(:flow-root :inline-block :table-cell :table-caption :inline-flex :inline-grid :inline-table :table)) (not (eq kind :block)) (placed-p style) (floats-p b) (and (member (style-value style "overflow-x") '(:hidden :scroll :auto)) (not (windows-own-p e))) (columns-p style) (some #'(lambda (w) (member w '(:layout :paint :strict :content))) (let ((c (style-value style "contain"))) (if (listp c) c nil)))) (setf (box-apart b) t)) b))
(defun columns-p (style) (or (not (eq (style-value style "column-count") :auto)) (not (eq (style-value style "column-width") :auto))))
(defvar *plain-styles* nil)			;style -> one for a box around some of its content: inherited values only
(defun plain-style (style) (or (gethash style *plain-styles*) (setf (gethash style *plain-styles*) (web-style::bare-style style))))
(defun anonymous (style kind parent) (let ((b (make-box :style (plain-style style) :kind kind :part :anonymous :parent parent))) (if (not (eq kind :block)) (setf (box-apart b) t)) b))

(defstruct (builder (:copier nil)) box items blocks open)	;what's been met in BOX so far: ITEMS in the lines (last first), BLOCKS (last first), OPEN inline elements (inmost first)
(defun blank-items-p (items)			;nothing to see in the lines: only space that goes away, and what isn't in them
  (every #'(lambda (i) (case (item-kind i) ((:float :placed) t) ((:open :close) (or (item-going i) (not (has-edges-p (item-style i))))) (:text (and (null (item-going i)) (every #'space-p (item-on i)) (let ((s (item-style i))) (or (eq (style-value s "white-space-collapse") :collapse) (and (eq (style-value s "white-space-collapse") :preserve-breaks) (not (find #\Newline (item-on i)))))))) (t nil))) items))
(declaim (inline space-p)) (defun space-p (c) (or (eql c #\Space) (eql c #\Newline) (eql c #\Tab)))
(defun end-lines (b)				;what's been gathered in the lines becomes a box among the blocks
  (let ((items (reverse (builder-items b))))
    (if items
      (progn
	(dolist (o (builder-open b)) (let ((c (new-item :close (item-style o) (item-element o) 0))) (setf (item-going c) t (item-mate c) o) (setq items (append items (list c)))))
	(if (blank-items-p items) (dolist (i items) (if (member (item-kind i) '(:float :placed)) (progn (setf (box-parent (item-box i)) (builder-box b)) (push (item-box i) (builder-blocks b)))))
	  (let ((a (anonymous (box-style (builder-box b)) :block (builder-box b)))) (setf (box-inside a) (settle-text items a)) (dolist (i items) (if (item-box i) (setf (box-parent (item-box i)) a))) (push a (builder-blocks b))))
	(setf (builder-items b) nil)))
    (dolist (o (reverse (builder-open b))) (let ((n (new-item :open (item-style o) (item-element o) 0))) (setf (item-going n) t) (push n (builder-items b)) (setf (builder-open b) (substitute n o (builder-open b)))))))
(defun add-block (b box) (if (or (builder-items b)) (end-lines b)) (push box (builder-blocks b)))
(defun add-item (b item) (push item (builder-items b)) item)
(defun add-text (b text style e) (if (> (length text) 0) (let ((i (new-item :text style e 0))) (setf (item-on i) text) (add-item b i))))
(defun build-inside (box e depth)		;the boxes and lines of what's in the element E, or is generated for it
  (let ((b (make-builder :box box)))
    (gather b e (box-style box) depth) (finish-box b) box))
(defun finish-box (b)
  (let ((box (builder-box b)))
    (if (null (builder-blocks b)) (let ((items (nreverse (builder-items b)))) (cond ((null items)) ((blank-items-p items) (setf (box-children box) (mapcar #'item-box (remove-if-not #'item-box items)))) (t (setf (box-inside box) items))))
      (progn (end-lines b) (setf (box-children box) (nreverse (builder-blocks b)))))
    (if (box-inside box) (setf (box-inside box) (settle-text (box-inside box) box)))
    (let ((f (style-first-letter (box-style box)))) (if (and f (box-element box) (null (box-part box)) (member (box-kind box) '(:block :cell :caption))) (set-first-letter box f (box-element box))))))
(defun mark-letter-p (c) (member (unicode:category (char-code c)) '(:ps :pe :pi :pf :po)))
(defun set-first-letter (box style e)		;gives the first letter in BOX, with the marks around it, its own style. T if it's been found, or can't be
  (cond
    ((box-marker box) (if (box-inside box) (first-letter-in box style e) (some #'(lambda (c) (first-letter-of c style e)) (box-children box))))
    ((box-inside box) (first-letter-in box style e))
    (t (some #'(lambda (c) (first-letter-of c style e)) (box-children box)))))
(defun first-letter-of (c style e) (cond ((out-p c) nil) ((member (box-kind c) '(:block)) (set-first-letter c style e)) (t t)))
(defun first-letter-in (box style e)
  (let* ((inside (box-inside box)) (s (inside-text inside)) (n (length s)) (a (or (position-if-not #'(lambda (c) (or (space-p c) (= (char-code c) #x200B))) s) n)) (b a))
    (if (= a n) nil
      (progn
	(loop (if (and (< b n) (mark-letter-p (schar s b))) (incf b) (return)))
	(if (and (< b n) (not (space-p (schar s b))) (/= (char-code (schar s b)) #xFFFC)) (progn (incf b) (loop (if (and (< b n) (follows-p (schar s b))) (incf b) (return))) (loop (if (and (< b n) (mark-letter-p (schar s b))) (incf b) (return)))))
	(let* ((v (inside-items inside)) (k (position-if #'(lambda (i) (and (eq (item-kind i) :text) (<= (item-from i) a) (< a (item-to i)))) v)))
	  (if (or (null k) (= a b) (position-if #'(lambda (i) (eq (item-kind i) :box)) v :end k)) t
	    (let* ((i (svref v k)) (b (min b (item-to i))) (change (style-value style "text-transform")) (rest (new-item :text (item-style i) (item-element i) b)) (before (new-item :text (item-style i) (item-element i) (item-from i))))
	      (setf (item-to rest) (item-to i) (item-to before) a)
	      (if (not (eq change :none)) (loop for p from a below b do (setf (schar s p) (case change ((:uppercase :capitalize) (char-upcase (schar s p))) (:lowercase (char-downcase (schar s p))) (t (schar s p))))))
	      (if (not (eq (style-value style "float") :none))
		(let* ((x (new-box e style :block box)) (f (new-item :float style e a)) (gone (- b a)))
		  (setf (box-part x) :first-letter (item-box f) x (item-to f) a)
		  (let ((it (new-item :text style e 0))) (setf (item-on it) (subseq s a b)) (setf (box-inside x) (settle-text (list it) x)))
		  (loop for j across v do (if (not (eq j i)) (progn (if (>= (item-from j) b) (decf (item-from j) gone)) (if (>= (item-to j) b) (decf (item-to j) gone)))))
		  (setf (item-from rest) a (item-to rest) (- (item-to rest) gone))
		  (setf (inside-text inside) (concatenate 'simple-string (subseq s 0 a) (subseq s b)) (inside-items inside) (concatenate 'simple-vector (subseq v 0 k) (list before f rest) (subseq v (1+ k)))))
		(let ((o (new-item :open style e a)) (m (new-item :text style e a)) (c (new-item :close style e b)))
		  (setf (item-to o) a (item-to m) b (item-to c) b (item-mate c) o)
		  (setf (inside-items inside) (concatenate 'simple-vector (subseq v 0 k) (list before o m c rest) (subseq v (1+ k))))))
	      (link-items inside) (find-breaks inside box) t)))))))
(defun generated (b which style e)		;::before or ::after
  (if which
    (let ((d (style-value which "display")) (content (style-value which "content")))
      (if (eq d :none) nil
	(progn
	  (count-for nil which)
	  (flet ((put (b)			;texts and pictures, one after another
		   (dolist (x content) (if (and (consp x) (eq (car x) :url)) (if (and *picture-size* (funcall *picture-size* (second x))) (let ((p (new-box nil (plain-style which) :picture (builder-box b)))) (setf (box-address p) (second x)) (add-box b p :inline))) (add-text b (content-text (list x) which e) which e)))))
	    (if (member d '(:inline :contents))
	      (let ((o (add-item b (new-item :open which e 0)))) (push o (builder-open b)) (put b) (setq o (pop (builder-open b))) (let ((c (add-item b (new-item :close which e 0)))) (setf (item-mate c) o)))
	      (let* ((kind (kind-of-display d)) (box (new-box e which (if (eq kind :inline) :block kind) (builder-box b))) (inner (make-builder :box box)))
		(setf (box-part box) (if (eq which (style-before style)) :before :after))
		(put inner) (finish-box inner) (add-box b box d))))))))
  nil)
(defun add-box (b box d)			;a finished box, by its display and position
  (let ((style (box-style box)))
    (cond ((placed-p style) (if (or (builder-items b) (null (builder-blocks b))) (let ((i (new-item :placed style (box-element box) 0))) (setf (item-box i) box) (add-item b i)) (push box (builder-blocks b))))
	  ((floats-p box) (let ((i (new-item :float style (box-element box) 0))) (setf (item-box i) box) (add-item b i)))
	  ((member d '(:inline :inline-block :inline-flex :inline-grid :inline-table :contents :ruby :ruby-text)) (setf (box-level box) :inline (box-apart box) t) (let ((i (new-item :box (box-style (builder-box b)) (box-element box) 0))) (setf (item-box i) box) (add-item b i)))
	  (t (add-block b box)))))
(defvar *instead* nil)				;NIL, or a table from an element to what's shown in place of its children, a list of nodes, or of its label, a string: a translation. The document knows nothing of it
(defun instead-of (e) (if *instead* (gethash e *instead*) nil))
(defun label-of (e name) (let ((x (instead-of e))) (if (stringp x) x (attribute e name))))	;a button's or a field's hint
(defun gather (b e style depth)			;all that's in E, whose box is the builder's, or an inline one that's open
  (generated b (style-before style) style e)
  (if (< depth +deepest+)
    (flet ((one (n) (cond ((web-document:text-p n) (add-text b (data n) style e)) ((element-p n) (gather-element b n (element-style n) (1+ depth))))))
      (if (consp (instead-of e)) (mapc #'one (instead-of e)) (if (or (web-document:element-shadow e) (eq (element-tag e) :slot)) (mapc #'one (web-document:shown-children e)) (do-children (n e) (one n))))))
  (generated b (style-after style) style e))
(defun closed-details-p (e) (and (eq (element-tag e) :details) (not (attribute e "open"))))
(defun gather-element (b e style depth)
  (if *stamp* (let ((k (element-laid e))) (if (and k (kept-fine k)) nil (keep-element e style))))
  (if (or (null style) (eq (style-value style "display") :none)) nil
    (let* ((d (style-value style "display")) (tag (element-tag e)) (outer *counters*))
      (count-for e style)
      (cond
	((eq tag :br) (let ((i (add-text b (string #\Newline) style e))) (setf (item-going i) :break)))
	((eq tag :wbr) (let ((i (add-text b (string (code-char #x200b)) style e))) (setf (item-going i) :break)))
	((picture-p e) (let ((x (or (box-again e style (builder-box b)) (let ((x (new-box e style :picture (builder-box b)))) (keep-box e x (builder-box b) (if *stamp* (counters-now))) x)))) (add-box b x d)))
	((control-p e) (let ((x (new-box e style :control (builder-box b)))) (control-text x e) (add-box b x (if (eq d :inline) :inline-block d))))
	((eq d :contents) (gather b e style depth))
	((and (member d '(:inline :ruby)) (not (eq tag :button)))
	 (let ((o (add-item b (new-item :open style e 0))))
	   (push o (builder-open b)) (gather b e style depth) (let ((o (pop (builder-open b))) (c (new-item :close style e 0))) (setf (item-mate c) o) (add-item b c))))
	((and (eq d :ruby-text)) (let ((x (new-box e style :block (builder-box b)))) (build-inside x e depth) (add-box b x :inline-block)))
	((let ((x (box-again e style (builder-box b)))) (if x (progn (add-box b x d) t) nil)))
	(t (let* ((before (if *stamp* (counters-now) nil)) (*letter-apart* (or *letter-apart* (style-first-letter style) (member d '(:table-column :table-column-group)))) (kind (kind-of-display d)) (kind (if (eq kind :inline) :block kind)) (x (new-box e style kind (builder-box b))))
	     (if (eq d :list-item) (setf (box-marker x) (marker-of e style)))
	     (let ((inner (make-builder :box x)))
	       (if (and (box-marker x) (eq (style-value style "list-style-position") :inside)) (let ((m (box-marker x))) (setf (box-marker x) nil) (add-text inner (case (marker-kind m) (:text (concatenate 'string (marker-text m) " ")) (t (concatenate 'string (counter-text 1 (style-value style "list-style-type")) " "))) (marker-style m) e)))
	       (gather inner e style depth) (finish-box inner))
	     (if (member kind '(:flex :grid)) (children-to-boxes x))
	     (if (member kind '(:table :row-group :row)) (mend-table x))
	     (keep-box e x (builder-box b) before)
	     (add-box b x d))))
      ;; a counter that began in here isn't seen after its parent's end
      (setq *counters* (mapcan #'(lambda (c) (if (or (member c outer :test #'eq) (not (inside-of-p (third c) e))) (list c) nil)) *counters*)))))
(defun inside-of-p (x e) (loop (cond ((null x) (return nil)) ((eq x e) (return t))) (setq x (web-document:shown-parent x))))
(defun marker-of (e style)			;NIL if there's none
  (let* ((type (style-value style "list-style-type")) (image (style-value style "list-style-image")) (own (style-marker style)) (mark (or own (plain-style style))) (content (if own (style-value own "content") :normal)))
    (cond ((eq content :none) nil) ((consp content) (make-marker :kind :text :text (content-text content mark e) :style mark)) ((and (consp image) (eq (car image) :url)) (make-marker :kind image :style mark)) ((eq type :none) nil)
	  (t (case type ((:disc :circle :square) (make-marker :kind type :style mark)) (:disclosure-open (make-marker :kind :open :style mark)) (:disclosure-closed (make-marker :kind :closed :style mark))
	       (t (make-marker :kind :text :style mark :text (if (stringp type) type (concatenate 'string (counter-text (counter-value "list-item") type) ".")))))))))
;; in a field each blank that's been written is one that's seen, whatever the page's style says of blanks: so they become such as never shrink nor break. Each letter keeps its number
(defun kept-blanks-p (box e tag) (let ((v (state-of e :value)) (s (box-style box))) (and (stringp v) (string/= v "") (case tag (:input t) (:textarea (and (eq (style-value s "white-space-collapse") :collapse) (eq (style-value s "text-wrap-mode") :nowrap))) (t nil)))))
(defun control-text (box e)			;what's written in a field: its value, or the hint it has
  (let* ((type (string-downcase (or (attribute e "type") "text"))) (tag (element-tag e))
	 (text (case tag (:input (cond ((member type '("checkbox" "radio" "range" "color" "hidden") :test #'string=) nil) ((member type '("submit" "reset" "button") :test #'string=) (or (label-of e "value") (cond ((string= type "submit") "Submit") ((string= type "reset") "Reset") (t "")))) ((string= type "file") "Choose File") ((string= type "password") (let ((v (or (state-of e :value) ""))) (if (string= v "") (or (label-of e "placeholder") "") (make-string (length v) :initial-element (code-char #x2022))))) (t (let ((v (state-of e :value))) (if (and v (string/= v "")) v (or (label-of e "placeholder") ""))))))
		 (:textarea (let ((v (or (state-of e :value) (node-text e)))) (if (string/= v "") (if (eql (char v 0) #\Newline) (subseq v 1) v) (or (label-of e "placeholder") "")))) (:select (chosen-text e)) (t nil))))
    (if text (let ((b (make-builder :box box))) (add-text b (let ((text (if (eq tag :textarea) text (substitute #\Space #\Newline text)))) (if (kept-blanks-p box e tag) (substitute (code-char 160) #\Space text) text)) (box-style box) e) (finish-box b)))))
(defun options-of (e) (let ((l nil)) (do-nodes (n e (nreverse l)) (if (and (element-p n) (eq (element-tag n) :option)) (push n l)))))
(defun chosen-text (e) (let* ((l (options-of e)) (o (or (find-if #'(lambda (o) (state-of o :chosen)) l) (car l)))) (if o (or (attribute o "label") (node-text o :tidy t)) "")))

(defun children-to-boxes (x)			;in a flexible box or a grid all children are blocks, and text by itself is one
  (if (box-inside x) (let ((a (anonymous (box-style x) :block x))) (setf (box-inside a) (box-inside x) (box-inside x) nil (box-children x) (list a)) 
    ;; only one stretch of text; but boxes in its lines are children by themselves
    (split-lines x a)))
  (dolist (c (box-children x)) (setf (box-apart c) t (box-level c) nil)))
(defun split-lines (x a) (declare (ignore x a)) nil)

;;;; Tables: what's missing between a table and its cells is put in
(defun mend-table (x)
  (flet ((wrap (l good kind)			;runs of children that aren't GOOD go together in a box of KIND
	   (let ((out nil) (run nil))
	     (flet ((over () (if run (progn (let* ((l (nreverse run)) (a (anonymous (box-style x) kind x))) (setf (box-children a) l) (dolist (c l) (setf (box-parent c) a)) (setf run nil) (if (member kind '(:row :row-group)) (mend-table a)) (push a out))))))
	       (dolist (c l) (if (or (funcall good c) (and (null run) (out-p c))) (progn (over) (push c out)) (push c run))) (over) (nreverse out)))))
    (if (box-inside x) (let ((a (anonymous (box-style x) :block x))) (setf (box-inside a) (box-inside x) (box-inside x) nil (box-children x) (list a))))
    (setf (box-children x)
	  (ecase (box-kind x)
	    (:table (wrap (box-children x) #'(lambda (c) (member (box-kind c) '(:row-group :row :caption :column :column-group))) :row))
	    (:row-group (wrap (box-children x) #'(lambda (c) (eq (box-kind c) :row)) :row))
	    (:row (wrap (box-children x) #'(lambda (c) (eq (box-kind c) :cell)) :cell))))
    (dolist (c (box-children x)) (setf (box-parent c) x))))
(defun mend-loose (x)				;cells and rows that aren't in a table get one
  (let ((l (box-children x)))
    (if (and (not (member (box-kind x) '(:table :row-group :row))) (some #'(lambda (c) (member (box-kind c) '(:row-group :row :cell :caption :column :column-group))) l))
      (let ((out nil) (run nil))
	(flet ((over () (if run (let ((a (anonymous (box-style x) :table x))) (setf (box-children a) (nreverse run) run nil) (dolist (c (box-children a)) (setf (box-parent c) a)) (mend-table a) (push a out)))))
	  (dolist (c l) (if (member (box-kind c) '(:row-group :row :cell :caption :column :column-group)) (push c run) (progn (over) (push c out)))) (over) (setf (box-children x) (nreverse out)))))
    (dolist (c (box-children x)) (mend-loose c))
    (if (inside-p (box-inside x)) (loop for i across (inside-items (box-inside x)) do (if (item-box i) (mend-loose (item-box i)))))))

;;;; Text: spaces, capitals, and where lines may break
(defun settle-text (items box)			;a list of items, the texts apart -> INSIDE
  (let* ((n (let ((n 0)) (dolist (i items n) (incf n (case (item-kind i) (:text (length (item-on i))) (:box 1) (t 0)))))) (s (make-string (* 2 (+ n 8)))) (k 0) (last-space t) (partly nil) (out nil) (word t))
    (declare (ignorable word) (fixnum k) (type simple-string s))
    (flet ((put (c) (if (>= k (length s)) (let ((new (make-string (* 2 (length s))))) (replace new s) (setq s new))) (setf (schar s k) c) (incf k)))
      (dolist (i items)
	(setf (item-from i) k)
	(case (item-kind i)
	  (:box (put (code-char #xFFFC)) (setq last-space nil word t))
	  (:open (if (edges-partly-p (item-style i)) (setq partly t)) (if (item-going i) nil nil))
	  (:text
	    (let* ((style (item-style i)) (text (item-on i)) (mode (style-value style "white-space-collapse")) (change (style-value style "text-transform")) (n (length text)))
	      (declare (type string text))
	      (if (eq (item-going i) :break) (progn (if (eql (char text 0) #\Newline) (progn (loop (if (and (> k 0) (eql (schar s (1- k)) #\Space) last-space (not (eql k (item-from i)))) (decf k) (return))) (setq last-space t word t))) (put (char text 0)))
		(dotimes (j n)
		  (let ((c (char text j)))
		    (if (eql c #\Return) (setq c (if (eq mode :collapse) #\Space #\Newline)))
		    (cond
		      ((and (space-p c) (or (member mode '(:collapse :preserve-spaces)) (and (eq mode :preserve-breaks) (not (eql c #\Newline)))))
		       (if (eq mode :preserve-spaces) (progn (put #\Space) (setq last-space nil word t))
			 (if last-space nil (progn (put #\Space) (setq last-space t word t)))))
		      ((and (eql c #\Newline) (eq mode :preserve-breaks)) (if (and (> k 0) (eql (schar s (1- k)) #\Space)) (setf (schar s (1- k)) (code-char #x200b))) (put c) (setq last-space t word t))
		      (t (setq last-space nil)
			 (case change
			   (:none (put c)) (:lowercase (put (char-downcase c))) (:uppercase (if (= (char-code c) #xDF) (progn (put #\S) (put #\S)) (put (char-upcase c))))
			   (:capitalize (if (and word (letter-p c)) (progn (put (char-upcase c)) (setq word nil)) (put c))) (t (put c)))
			 (if (not (or (letter-p c) (digit-char-p c) (eql c #\') (= (char-code c) #x2019))) (setq word t) (setq word nil)))))))))
	  (t nil))
	(setf (item-to i) k) (if (eq (item-kind i) :text) (setf (item-on i) nil)) (push i out)))
    ;; a space at the end goes away
    (if (and (> k 0) (eql (schar s (1- k)) #\Space) last-space) (progn (decf k) (dolist (i out) (if (> (item-to i) k) (setf (item-to i) k)) (if (> (item-from i) k) (setf (item-from i) k)))))
    (let ((inside (make-inside :text (subseq s 0 k) :items (coerce (nreverse out) 'simple-vector) :partly partly)))
      (link-items inside) (find-breaks inside box) inside)))
(defun letter-p (c) (or (alpha-char-p c) (> (char-code c) 191)))
(defun edges-partly-p (style) (or (partly-p (style-value style "padding-left")) (partly-p (style-value style "padding-right")) (partly-p (style-value style "margin-left")) (partly-p (style-value style "margin-right"))))
(defun link-items (inside)			;each knows the inline element that it's in
  (let ((open nil)) (loop for i across (inside-items inside) do (if (eq (item-kind i) :close) (pop open)) (setf (item-parent i) (car open)) (if (eq (item-kind i) :open) (push i open)))))
(defun find-breaks (inside box)
  (declare (ignorable box))
  (let* ((s (inside-text inside)) (n (length s)) (b (make-array (1+ n) :initial-element nil)))
    (if (> n 0) (progn
      (let ((v (unicode:line-breaks s))) (dotimes (p (1+ n)) (if (/= 0 (aref v p)) (setf (svref b p) t))))
      (loop for i across (inside-items inside) do
	(if (member (item-kind i) '(:text :box))
	  (let* ((style (item-style i)) (from (item-from i)) (to (item-to i)))
	    (if (eq (style-value style "text-wrap-mode") :nowrap) (loop for p from (1+ from) to to do (if (not (eql (schar s (1- p)) #\Newline)) (setf (svref b p) nil)))
	      (let ((how (style-value style "word-break")) (strict (style-value style "line-break")) (spaces (eq (style-value style "white-space-collapse") :break-spaces)))
		(if (or (eq how :break-all) (eq strict :anywhere) spaces)
		  (loop for p from (if (eq strict :anywhere) from (1+ from)) below to do (if (and (> p 0) (or (and spaces (eql (schar s (1- p)) #\Space)) (and (not (eq how :normal)) (letter-or-digit-p (schar s p)) (letter-or-digit-p (schar s (1- p)))) (and (eq strict :anywhere) (not (follows-p (schar s p)))))) (setf (svref b p) t))))
		(if (eq how :keep-all) (loop for p from (1+ from) below to do (if (and (letter-or-digit-p (schar s p)) (letter-or-digit-p (schar s (1- p)))) (setf (svref b p) nil)))))))))))
    (setf (svref b 0) nil) (setf (inside-breaks inside) b)))
(defun letter-or-digit-p (c) (or (alphanumericp c) (> (char-code c) 191)))
(defun follows-p (c) (let ((n (char-code c))) (or (<= #x300 n #x36F) (<= #x200C n #x200D) (<= #xFE00 n #xFE0F) (<= #x1F3FB n #x1F3FF))))

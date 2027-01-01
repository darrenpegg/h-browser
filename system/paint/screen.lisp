;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; Marks drawn by Heartwood's 2D layer, and its fonts for pages. Only for Heartwood. Ours.
;;; What the 2D layer has no shape for (gradients, corners that differ, soft edges inside) is drawn by canvas.lisp, in squares, once, and kept as pictures.
(in-package "WEB-PAINT")

;;;; Fonts
(defstruct (typeface (:copier nil)) faces size)	;FACES: ((name slanted heavy) ...), a name or a WAITING, each asked for what those before it don't have. What a FONT's handle is
(defparameter *families*			;regular, bold, italic, both: a file's name, or (name slanted heavy)
  '((:sans "Inter-Regular" "Inter-SemiBold" "Inter-Italic" "Inter-BoldItalic") (:serif "DejaVuSerif" "DejaVuSerif-Bold" "DejaVuSerif-Italic" "DejaVuSerif-BoldItalic")
    (:mono "DejaVuSansMono" "DejaVuSansMono-Bold" "DejaVuSansMono-Oblique" "DejaVuSansMono-BoldOblique") (:wide-sans "DejaVuSans" "DejaVuSans-Bold" "DejaVuSans-Oblique" "DejaVuSans-BoldOblique")
    (:cascadia "CascadiaMono-Regular" "CascadiaMono-Bold" "CascadiaMono-Italic" "CascadiaMono-BoldItalic") (:selawik "selawk" "selawkb" ("selawk" t nil) ("selawkb" t nil))))
(defparameter *names*				;what pages ask for, and which of ours is nearest
  '((:sans "sans-serif" "arial" "helvetica" "helvetica neue" "inter" "system-ui" "ui-sans-serif" "-apple-system" "blinkmacsystemfont" "roboto" "open sans" "noto sans" "lato" "liberation sans" "ubuntu" "cantarell" "san francisco" "ui-rounded" "fantasy" "cursive")
    (:serif "serif" "ui-serif" "times" "times new roman" "georgia" "cambria" "palatino" "linux libertine" "noto serif" "liberation serif" "dejavu serif" "garamond" "math")
    (:mono "monospace" "ui-monospace" "menlo" "monaco" "courier" "courier new" "dejavu sans mono" "liberation mono" "sfmono-regular" "andale mono" "source code pro") (:wide-sans "verdana" "tahoma" "geneva" "dejavu sans" "trebuchet ms") (:cascadia "consolas" "cascadia mono" "cascadia code") (:selawik "segoe ui" "selawik")))
(defun nearest-family (names)
  (dolist (n (if (listp names) names (list names)) :serif) (let ((s (string-downcase (string n)))) (dolist (f *names*) (if (member s (cdr f) :test #'string=) (return-from nearest-family (car f)))))))
(defun face-list (family weight slanted japanese)
  (flet ((pick (f) (let ((x (nth (+ (if (>= weight 600) 1 0) (if slanted 2 0)) (cdr (assoc f *families*))))) (if (consp x) x (list x nil nil)))) (han (n) (list n nil (and (>= weight 600) t))))
    (append (list (pick family)) (if (eq family :wide-sans) nil (list (pick :wide-sans))) (if slanted (list (list (if (>= weight 600) "DejaVuSans-Bold" "DejaVuSans") t nil)) nil)	;the slanted ones have no Arabic
      (if (>= weight 600) (list (list "NotoSansThai-Bold" slanted nil) (list "NotoSansLao-Bold" slanted nil)) (list (list "NotoSansThai-Regular" slanted nil) (list "NotoSansLao-Regular" slanted nil))) (mapcar #'han (if japanese '("NotoSansJP-Regular" "NotoSansSC-Regular") '("NotoSansSC-Regular" "NotoSansJP-Regular"))))))
(defun unseen-p (code) (or (< code 32) (= code 173) (<= #x200B code #x200F) (<= #x202A code #x202E) (<= #x2060 code #x2064) (= code #xFEFF) (<= #xFE00 code #xFE0F) (= code #xFFFC)))
;;; A face that comes with the page stands there as a WAITING, till a letter needs it: only then it's asked for. What's drawn before it's there is drawn with the next one
(defstruct (waiting (:copier nil)) font axes (face nil) (over nil))	;FONT: a WEB-FACE. AXES: what's asked of a font that has some. FACE: once it's there. OVER: there's none to be had
(defvar *font-at* nil)				;(address axes ask) -> a face there, :NONE, or NIL if it isn't there yet; ASK: then it's fetched. Bound while a page is laid out
(defun face-of (f) (let ((x (car f))) (if (waiting-p x) (waiting-face x) (kernel::find-face x))))
(defun own-file (name)				;ours, if it's just what's named
  (flet ((bare (s) (remove-if #'(lambda (c) (member c '(#\Space #\-))) (let* ((s (string-downcase s)) (p (search "regular" s))) (if p (subseq s 0 p) s)))))
    (let ((n (bare name))) (dolist (l *families* nil) (dolist (x (cdr l)) (if (and (stringp x) (string= (bare x) n)) (return-from own-file (kernel::find-face x))))))))
(defun face-now (f ask)				;what's there of F. ASK: a letter needs it
  (let ((x (car f)))
    (if (or (not (waiting-p x)) (waiting-face x) (waiting-over x) (null *font-at*)) (face-of f)
      (dolist (s (web-face-sources (waiting-font x)) (progn (setf (waiting-over x) t) nil))
	(let ((face (if (eq (car s) :local) (or (own-file (second s)) :none) (funcall *font-at* (second s) (waiting-axes x) ask))))
	  (cond ((null face) (return nil)) ((eq face :none)) (t (return (setf (waiting-face x) face)))))))))
(defun for-code-p (f code) (or (not (waiting-p (car f))) (in-ranges-p code (web-face-ranges (waiting-font (car f))))))
(defun first-face (typeface) (find-if #'(lambda (f) (and (for-code-p f 32) (face-now f nil))) (typeface-faces typeface)))	;whose letters say how high a line is
(defun face-with (typeface code)		;the first that has that character, or the first of all; and its number there
  (dolist (f (typeface-faces typeface) (values (first-face typeface) 0))
    (if (for-code-p f code) (let ((face (face-now f (not (or (unseen-p code) (= code 32) (= code 160)))))) (if face (let ((n (kernel::glyph-number face code))) (if (/= n 0) (return (values f n)))))))))
(defun private-p (code) (or (<= #xE000 code #xF8FF) (>= code #xF0000)))	;each font's own signs: another has nothing to show for them
(defun page-families (names faces)		;of the families asked for, in turn, those the page brings, up to the first that's ours; and the names from there on
  (let ((l (if (listp names) names (list names))) (all nil))
    (loop (if (or (null faces) (null l)) (return))
	  (let ((n (car l))) (cond ((and (stringp n) (find n faces :key #'web-face-family :test #'string-equal)) (push n all)) ((let ((s (string-downcase (string n)))) (some #'(lambda (f) (member s (cdr f) :test #'string=)) *names*)) (return)))) (pop l))
    (values (nreverse all) (if faces l names))))
(defun page-faces (families faces size weight slanted stretch axes)	;as in a typeface's FACES
  (loop for n in families append
    (mapcar #'(lambda (f)
		(list (make-waiting :font f :axes (append (if (listp axes) axes nil) (list (cons "wght" (max (web-face-light f) (min weight (web-face-heavy f)))) (cons "wdth" (max (web-face-narrow f) (min stretch (web-face-broad f)))) (cons "opsz" size)) (if slanted '(("slnt" . -14) ("ital" . 1)) nil)))
		      (and slanted (not (web-face-slanted f))) (and (>= weight 600) (< (web-face-heavy f) 600))))
	    (nearest-faces faces n weight slanted stretch))))
;;; A word is shaped whole, by the font it's in, and by another where that one lacks a character. Kept, as most words come again
(defun word-shaper (typeface size)
  (let ((plain (make-hash-table :test #'equal)) (others (make-hash-table :test #'equal)))
    #'(lambda (text start end back letter)
	(let* ((a (if (and (> start 0) (kernel::joining-beside text start -1) (kernel::joining-beside text start 1)) (1- start) start)) (z (if (and (< end (length text)) (kernel::joining-beside text end 1) (kernel::joining-beside text end -1)) (1+ end) end)) (s (subseq text a z)) (from (- start a)) (to (- end a)) (easy (and (not back) (eql letter 0) (= a start) (= z end)))	;with a letter more at an end where it joins one of another part
	        (table (if easy plain others)) (key (if easy s (list s back letter from to)))) (or (gethash key table) (setf (gethash key table) (shaped-word typeface size s from to back letter)))))))
(defun shaped-word (typeface size all from to back letter)	;of ALL only what's between FROM and TO
  (let* ((s (subseq all from to)) (n (length s)) (faces (make-array n)) (scripts (make-array n)) (wides (make-array n :initial-element 0)) (own (make-array n :initial-element nil)) (glyphs nil) (last-face nil) (last-script nil))
    (dotimes (i n)
      (let* ((code (char-code (char s i))) (script (unicode:script code)))
	(if (and last-face (or (unseen-p code) (/= 0 (unicode:combining code)) (and (eq script :common) (/= 0 (kernel::glyph-number (face-of last-face) code))))) nil (setq last-face (values (face-with typeface code))))
	(if (or (member script '(:common :inherited :unknown nil))) nil (progn (if (null last-script) (dotimes (j i) (setf (svref scripts j) script))) (setq last-script script)))
	(setf (svref faces i) last-face (svref scripts i) (or last-script :latin))))
    (let ((a 0))
      (loop				;each part of one face and script
	(if (>= a n) (return))
	(let* ((f (svref faces a)) (face (face-of f)) (script (svref scripts a)) (b (or (position-if-not #'(lambda (i) (and (eq (svref faces i) f) (eq (svref scripts i) script))) (loop for i from a below n collect i)) (- n a))) (b (+ a b)) (k (/ (* 64.0 size) (kernel::face-units face))) (pen 0) (firsts (make-array n :initial-element nil)))
	  (loop for g across (kernel::shape-text face all :start (+ from a) :end (+ from b) :script script :back back :close (eql letter 0)) do
	    (let ((p (- (kernel::sign-place g) from))) (if (svref firsts p) nil (setf (svref firsts p) pen)) (if (and (kernel::sign-glyph g) (not (and (eql 0 (kernel::sign-glyph g)) (private-p (char-code (char s p)))))) (push (list p f (kernel::sign-glyph g) (- (+ pen (kernel::sign-x g)) (svref firsts p)) (kernel::sign-y g) k) glyphs)) (incf (svref wides p) (kernel::sign-wide g)) (setf (svref own p) t) (incf pen (kernel::sign-wide g))))
	  (loop for p from a below b do (setf (svref wides p) (round (* k (svref wides p)))))
	  (setq a b))))
    ;; letters that became one share its width; marks take none
    (let ((p 0))
      (loop (if (>= p n) (return))
	    (let ((e (1+ p)) (letters 1)) (loop (if (or (>= e n) (svref own e)) (return)) (if (or (/= 0 (unicode:combining (char-code (char s e)))) (unseen-p (char-code (char s e)))) nil (incf letters)) (incf e))
		 (if (> letters 1) (let* ((all (svref wides p)) (each (floor all letters)) (left all)) (loop for q from p below e do (if (or (/= 0 (unicode:combining (char-code (char s q)))) (unseen-p (char-code (char s q)))) (setf (svref wides q) 0) (progn (setf (svref wides q) (if (= letters 1) left each)) (decf left each) (decf letters))))))
		 (setq p e))))
    (if (eql letter 0) nil (dotimes (p n) (if (or (/= 0 (unicode:combining (char-code (char s p)))) (unseen-p (char-code (char s p)))) nil (incf (svref wides p) letter))))
    (let* ((wide (reduce #'+ wides)) (before (make-array (1+ n) :initial-element 0)))
      (dotimes (p n) (setf (svref before (1+ p)) (+ (svref before p) (svref wides p))))
      (make-word :wides wides :wide wide
	:glyphs (mapcar #'(lambda (g) (destructuring-bind (p f glyph x y k) g
					(let ((left (if back (+ (- wide (svref before (or (position t own :start (1+ p)) n))) (if (eql letter 0) 0 letter)) (svref before p)))) (list p f glyph (+ left (round (* k x))) (round (* k y)))))) (nreverse glyphs))))))
(defun page-font-finder (&key japanese faces)
  "A function for WEB-LAYOUT:*FIND-FONT*, with a memory of its own: one for each page. FACES: the WEB-FACEs that come with it, the last one first."
  (let ((known (make-hash-table :test #'equal)))
    #'(lambda (names size weight slanted small &optional (stretch 100) (axes :normal))
	(multiple-value-bind (own names) (page-families names faces)
	  (let* ((size (if small (* size 0.85) size)) (key (list* (nearest-family names) size (>= weight 600) slanted (if own (list weight stretch axes own) nil))))
	    (or (gethash key known)
		(setf (gethash key known)
		      (let* ((typeface (make-typeface :faces (append (page-faces own faces size weight slanted stretch axes) (face-list (first key) weight slanted japanese)) :size size)) (first (first-face typeface)) (face (face-of first)) (w (if (waiting-p (car first)) (waiting-font (car first)) nil)) (k (/ (* 64.0 size) (kernel::face-units face))))
			(flet ((high (said own) (if said (round (* 64.0 size said)) (round (* k own)))))
			  (let ((a (high (and w (web-face-ascent w)) (kernel::face-ascent face))) (d (high (and w (web-face-descent w)) (kernel::face-descent face))) (x (if w (kernel::face-x-height face) nil)))
			    (make-font :handle typeface :size size :ascent a :descent d :line (+ a d (if w (high (web-face-gap w) (kernel::face-gap face)) 0)) :x-height (if x (round (* k x)) (round (* 64 size 0.53)))
			      :shape (word-shaper typeface size)
			      :width #'(lambda (code) (if (unseen-p code) 0 (multiple-value-bind (f n) (face-with typeface code) (let ((face (face-of f))) (round (* 64.0 size (kernel::glyph-advance face n)) (kernel::face-units face)))))))))))))))))

;;;; What's shown: a page's marks, and what's been made to draw them
(defstruct (view (:copier nil)) (marks (vector)) spots (wide 0) (high 0) (scale 1.0) (color #xFFFFFF) (letters (make-hash-table :test #'eq)) (made (make-hash-table :test #'eq)) (scaled (make-hash-table :test #'equal)) (older nil) surfaces (since nil) (changed :all))	;CHANGED: where it isn't as SINCE, the view before it: see CHANGES. OLDER: what was made for the view before, while this one is made: what's still of use is taken from it
;;; WIDE, HIGH: in the screen's dots, all of the page. SCALE: the screen's dots to a pixel of the page. LETTERS: by typeface, a table from codes to outline fonts. MADE: by mark, a table of its squares. SCALED: (picture wide high) -> its dots in that size, made beforehand by whoever makes the view, or a surface since it was drawn
(defun outline-font-for (view typeface code)	;CODE: a character's, or one of the typeface's faces
  (let* ((table (or (gethash typeface (view-letters view)) (setf (gethash typeface (view-letters view)) (make-hash-table)))))
    (or (gethash code table)
	(setf (gethash code table)
	      (if (and (integerp code) (unseen-p code)) :none (destructuring-bind (name slanted heavy) (if (consp code) code (face-with typeface code)) (or (kernel::outline-font (if (waiting-p name) (waiting-face name) name) (let ((n (* (view-scale view) (typeface-size typeface)))) (/ (round (* n 8)) 8)) :slanted slanted :heavy heavy) :none)))))))
(defun screen-color (color) (logior (ash color -8) (ash (- 255 (logand color 255)) 24)))	;#xRRGGBBAA as the 2D layer has it: how much is seen through it, red, green, blue
(defun draw-view (view into left top from-x from-y wide high)
  "Draws what's to be seen of VIEW on the surface INTO, in a box at LEFT, TOP, so WIDE and HIGH; FROM-X, FROM-Y: which place of the page is at its corner. All in the screen's dots."
  (kernel:with-clip (left top (+ left wide) (+ top high))
    (kernel:draw-box into left top (+ left wide) (+ top high) (view-color view))
    (let ((k (view-scale view)) (first (second kernel::*clip*)) (last (fourth kernel::*clip*)))	;only what's asked for now
      (loop for m across (view-marks view) do
	(let* ((ox (if (mark-fixed m) left (- left from-x))) (oy (if (mark-fixed m) top (- top from-y))) (more (if (eq (mark-kind m) :shadow) (* k (first (mark-data m))) 0)))
	  (if (and (< (+ oy (* k (mark-top m)) (- more)) last) (> (+ oy (* k (mark-bottom m)) more) first))
	    (let ((c (mark-clip m)))
	      (if c (kernel:with-clip ((+ ox (dot (* k (first c)))) (+ oy (dot (* k (second c)))) (+ ox (dot (* k (third c)))) (+ oy (dot (* k (fourth c))))) (put-mark view m into ox oy k)) (put-mark view m into ox oy k)))))))))
(declaim (inline dot)) (defun dot (x) (if (integerp x) x (values (floor (+ x 0.5)))))
(defun alike-corners (radii) (let ((r (car (car radii)))) (if (every #'(lambda (p) (and (= (car p) r) (= (cdr p) r))) radii) r nil)))
(defun even-ring-p (m k)			;as wide everywhere, with the same corners: the 2D layer has that
  (destructuring-bind (il itp ir ib in) (mark-data m) (declare (ignore in))
    (flet ((d (x) (dot (* k x)))) (let ((w (- (d il) (d (mark-left m)))) (round (alike-corners (mark-radii m)))) (and round (= w (- (d itp) (d (mark-top m))) (- (d (mark-right m)) (d ir)) (- (d (mark-bottom m)) (d ib))) (> (* k round) w))))))
(defun put-mark (view m into ox oy k)
  (let ((color (screen-color (mark-color m))) (l (+ ox (dot (* k (mark-left m))))) (tp (+ oy (dot (* k (mark-top m))))) (r (+ ox (dot (* k (mark-right m))))) (b (+ oy (dot (* k (mark-bottom m))))) (radii (mark-radii m)) (data (mark-data m)))
    (ecase (mark-kind m)
      (:text (put-letters view into ox oy k color data))
      (:fill (cond ((null radii) (kernel:draw-box into l tp r b color)) ((alike-corners radii) (kernel:draw-rounded into l tp r b (* k (alike-corners radii)) color)) (t (put-squares view m into ox oy k))))
      (:ring (destructuring-bind (il itp ir ib in) data
	(declare (ignore in))
	(let* ((x0 (+ ox (dot (* k il)))) (y0 (+ oy (dot (* k itp)))) (x1 (+ ox (dot (* k ir)))) (y1 (+ oy (dot (* k ib)))) (w (- x0 l)))
	  (cond ((null radii) (kernel:draw-box into l tp r y0 color) (kernel:draw-box into l y1 r b color) (kernel:draw-box into l y0 x0 y1 color) (kernel:draw-box into x1 y0 r y1 color))
		((even-ring-p m k) (let ((h (/ w 2))) (kernel:draw-rounded into (+ l h) (+ tp h) (- r h) (- b h) (- (* k (alike-corners radii)) h) color w)))
		(t (put-squares view m into ox oy k))))))
      (:shape (kernel:draw-polygon into (loop for (x y) on data by #'cddr append (list (+ ox (* k x)) (+ oy (* k y)))) color))
      (:shadow (destructuring-bind (blur bl bt br bb &optional inner) data
	(if (or inner (and radii (null (alike-corners radii)))) (put-squares view m into ox oy k)
	  (let ((bl (+ ox (dot (* k bl)))) (bt (+ oy (dot (* k bt)))) (br (+ ox (dot (* k br)))) (bb (+ oy (dot (* k bb)))) (e (ceiling (* k blur))) (round (if radii (* k (alike-corners radii)) 0)))
	    (flet ((part (a c d f) (if (and (< a d) (< c f)) (kernel:with-clip (a c d f) (if (= blur 0) (kernel:draw-rounded into l tp r b round color) (kernel:draw-rounded into l tp r b (max round (* k blur 0.6)) color nil (* 2 k blur)))))))	;only what's outside of the box in DATA
	      (let ((x0 (- l e 1)) (y0 (- tp e 1)) (x1 (+ r e 1)) (y1 (+ b e 1))) (part x0 y0 x1 (min y1 bt)) (part x0 (max y0 bb) x1 y1) (part x0 (max y0 bt) (min x1 bl) (min y1 bb)) (part (max x0 br) (max y0 bt) x1 (min y1 bb))))))))
      (:picture (destructuring-bind (p x y w h sx sy) data
	(let ((s (if (or sx sy radii (picture-drawing p)) nil (scaled-surface view p (dot (* k w)) (dot (* k h))))))
	  (if (and (picture-drawing p) (not (or sx sy radii))) (kernel:with-clip (l tp r b) (kernel:draw-drawing into (picture-drawing p) (+ ox (dot (* k x))) (+ oy (dot (* k y))) (max 1 (dot (* k w))) (max 1 (dot (* k h))) (/ (logand 255 (mark-color m)) 255)) (return-from put-mark nil)))
	  (if s (kernel:with-clip (l tp r b) (kernel:draw-picture into s (+ ox (dot (* k x))) (+ oy (dot (* k y))) (/ (logand 255 (mark-color m)) 255))) (put-squares view m into ox oy k)))))
      (:shade (put-squares view m into ox oy k)))))
(defun put-letters (view into ox oy k color data)
  (destructuring-bind (font text start end places px base extra &optional hyphen back wide words) data
    (let ((typeface (font-handle font)) (from (svref places start)) (add 0) (y (+ oy (dot (* k base)))) (unit (/ k 64.0)) (i start))
      (flet ((letter (code at) (let ((f (outline-font-for view typeface code))) (if (not (eq f :none)) (kernel::draw-outline-character into code (+ ox (* unit at)) y f color)))))
	(loop
	  (if (>= i end) (return))
	  (let* ((c (char-code (char text i))) (at (if (and words (not (plain-letter-p c))) (let ((p i)) (loop (if (svref words p) (return p)) (if (or (/= i start) (= p 0) (plain-letter-p (char-code (char text (1- p))))) (return nil)) (decf p))) nil)))	;a line may begin within a word
	    (if at
	      (let* ((w (svref words at)) (to (+ at (length (word-wides w)))) (left (if back (+ px (- wide (- (svref places at) from) add (word-wide w))) (+ px (- (svref places at) from) add))))
		(dolist (g (word-glyphs w)) (destructuring-bind (which face glyph x up) g (if (and (<= i (+ at which)) (< (+ at which) end)) (let ((f (outline-font-for view typeface face))) (if (not (eq f :none)) (kernel::draw-outline-glyph into f glyph (+ ox (* unit (+ left x))) (- y (* unit up)) color))))))
		(setq i (max (1+ i) to)))
	      (progn (if (= c 32) (incf add extra) (letter c (if back (+ px (- wide (- (svref places (1+ i)) from) add)) (+ px (- (svref places i) from) add)))) (incf i)))))
	(if (eq hyphen t) (letter 45 (if back px (+ px (- (svref places end) from) add))))))))

;;;; Squares: what the canvas draws
(defconstant +square+ 256)
(defun by-squares-p (m k)			;whether PUT-MARK will ask for them
  (let ((radii (mark-radii m)) (data (mark-data m)))
    (case (mark-kind m)
      (:shade t) (:fill (and radii (null (alike-corners radii)))) (:shadow (or (sixth data) (and radii (null (alike-corners radii))))) (:picture (or radii (sixth data) (seventh data)))
      (:ring (and radii (not (even-ring-p m k)))) (t nil))))
(defun made-already (view key) (or (gethash key (view-scaled view)) (let ((v (if (view-older view) (gethash key (view-older view)) nil))) (if v (setf (gethash key (view-scaled view)) v) nil))))
(defun squares-of (view m k)			;a table of its squares, by place, each an array of dots or :EMPTY, made when first asked for; and how large all is, with what it takes at each side. Two marks that look the same have the same one, in the page's next view too
  (let* ((more (if (eq (mark-kind m) :shadow) (ceiling (* k (first (mark-data m)))) 0)) (l (- (dot (* k (mark-left m))) more)) (tp (- (dot (* k (mark-top m))) more)) (w (- (+ (dot (* k (mark-right m))) more) l)) (h (- (+ (dot (* k (mark-bottom m))) more) tp)) (near (larger-mark m k l tp))
	 (key (list :squares k w h (mark-kind m) (mark-color m) (mark-radii m) (mapcar #'(lambda (x) (if (floatp x) (/ (round (* 16 x)) 16) x)) (mark-data near)))))
    (values (or (made-already view key) (setf (gethash key (view-scaled view)) (make-hash-table :test #'equal))) near l tp w h)))
(defun square-at (table near i j w h)
  (let ((place (cons i j))) (or (gethash place table) (setf (gethash place table) (or (make-square near (* i +square+) (* j +square+) (min +square+ (- w (* i +square+))) (min +square+ (- h (* j +square+)))) :empty)))))
(defun put-squares (view m into ox oy k)
  (multiple-value-bind (table near l tp w h) (squares-of view m k)
    (let* ((shown (or (gethash table (view-made view)) (setf (gethash table (view-made view)) (make-hash-table :test #'equal)))) (clip kernel::*clip*) (x0 (+ ox l)) (y0 (+ oy tp)) (a (max 0 (- (first clip) x0))) (b (max 0 (- (second clip) y0))) (c (min w (- (third clip) x0))) (d (min h (- (fourth clip) y0))))
      (if (and (< a c) (< b d))
	(loop for j from (floor b +square+) to (floor (1- d) +square+) do
	  (loop for i from (floor a +square+) to (floor (1- c) +square+) do
	    (let* ((place (cons i j)) (s (or (gethash place shown) (setf (gethash place shown) (let ((v (square-at table near i j w h))) (if (eq v :empty) v (let ((s (kernel::picture-of (min +square+ (- w (* i +square+))) (min +square+ (- h (* j +square+))) v))) (push s (view-surfaces view)) s)))))))
	      (if (not (eq s :empty)) (kernel:draw-picture into s (+ x0 (* i +square+)) (+ y0 (* j +square+)))))))))))
(defun make-square (m x y w h)			;M as large as it's seen, its corner at 0 0: W by H dots of it from X Y on, as SCALED-DOTS gives them, or NIL if there's nothing there
  (case (mark-kind m)
    (:shade (shade-square m x y w h))
    (:picture (or (picture-square m x y w h) (any-square m x y w h)))
    (t (any-square m x y w h))))
(defun round-off (out m x y w h)		;takes the corners off
  (declare (type (simple-array (unsigned-byte 32) (*)) out) (fixnum x y w h))
  (let ((radii (mark-radii m)) (l (mark-left m)) (tp (mark-top m)) (r (mark-right m)) (b (mark-bottom m)))
    (if radii (let ((high (ceiling (reduce #'max radii :key #'cdr))) (wide (ceiling (reduce #'max radii :key #'car))))
      (dotimes (j h) (let ((py (+ y j))) (if (or (< py (+ tp high)) (>= py (- b high)))
	(dotimes (i w) (let ((px (+ x i))) (if (and (or (< px (+ l wide)) (>= px (- r wide))) (corner-p px py l tp r b radii))
	  (let* ((at (+ i (* j w))) (c (aref out at)) (part (round (* 256 (box-cover px py l tp r b radii))))) (declare (fixnum at c part)) (if (< part 256) (setf (aref out at) (logior (ash (ash (* (ash c -24) part) -8) 24) (logand c #xffffff)))))))))))))
    out))
(defconstant +steps+ 2048)
(defun shade-square (m x y w h)			;the stops' colors are looked up in a table, not worked out for each dot
  (declare (fixnum x y w h))
  (destructuring-bind (image x0 y0 iw ih sx sy &optional (k 1)) (mark-data m)
    (multiple-value-bind (f stops again) (shade-places image (/ iw k) (/ ih k))
      (let* ((a (float (car (first stops)) 1.0)) (z (float (car (car (last stops))) 1.0)) (long (if (> z a) (- z a) 1.0)) (table (make-array (+ 1 +steps+) :element-type '(unsigned-byte 32))) (out (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)) (per (/ +steps+ long)) (l (dot (mark-left m))) (tp (dot (mark-top m))) (r (dot (mark-right m))) (b (dot (mark-bottom m))) (some nil))
	(declare (fixnum l tp r b))
	(dotimes (i (1+ +steps+)) (let ((c (color-at stops (if (= i +steps+) z (+ a (* long (/ (+ i 0.5) +steps+)))) nil))) (setf (aref table i) (logior (ash (logand c 255) 24) (ash c -8)))))
	(flet ((places (from n x0 size step) (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) (let* ((u (- (+ from i 0.5) x0)) (u (if step (mod u step) u))) (if (<= 0 u size) (/ u (float k 1.0)) nil))))))
	       (color (n) (declare (fixnum n)) (aref table (cond (again (mod n +steps+)) ((< n 0) 0) ((> n +steps+) +steps+) (t n)))))
	  (declare (inline color))
	  (let ((across (places x w x0 iw sx)) (down (places y h y0 ih sy)))
	    (if (eq (car image) :linear)	;steps of 1/1024 of the table's
	      (let* ((base (funcall f 0 0)) (dx (* 1024 per (- (funcall f 1 0) base))) (dy (* 1024 per (- (funcall f 0 1) base))) (from (round (* 1024 per (- base a)))) (steps (map 'simple-vector #'(lambda (u) (if u (round (* dx u)) nil)) across)))
		(declare (fixnum from))
		(dotimes (j h) (let ((q (svref down j)) (py (+ y j)))
		  (if (and q (<= tp py) (< py b)) (let ((row (+ from (the fixnum (round (* dy q))))) (at (* j w))) (declare (fixnum row at))
		    (dotimes (i w) (let ((s (svref steps i)) (px (+ x i))) (if (and s (<= l px) (< px r)) (progn (setq some t) (setf (aref out (+ at i)) (color (ash (+ row (the fixnum s)) -10))))))))))))
	      (dotimes (j h) (let ((q (svref down j)) (py (+ y j)) (at (* j w))) (declare (fixnum at))
		(if (and q (<= tp py) (< py b)) (dotimes (i w) (let ((u (svref across i)) (px (+ x i))) (if (and u (<= l px) (< px r)) (progn (setq some t) (setf (aref out (+ at i)) (color (floor (* per (- (funcall f u q) a)))))))))))))))
	(if some (round-off out m x y w h) nil)))))
(defvar *whole* nil)				;the picture made last by PICTURE-SQUARE, in its size: its other squares come right after
(defun picture-square (m x y w h)
  (declare (fixnum x y w h))
  (destructuring-bind (p x0 y0 pw ph sx sy) (mark-data m)
    (let ((iw (dot pw)) (ih (dot ph)))
      (if (or (null (picture-data p)) (< iw 1) (< ih 1) (> iw 8192) (> ih 8192) (> (* iw ih) 20000000)) nil
	(let* ((whole (let ((o *whole*)) (if (and o (eq (first o) p) (= (second o) iw) (= (third o) ih)) (fourth o) (let ((v (scaled-dots p iw ih))) (setq *whole* (list p iw ih v)) v)))) (out (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)) (l (dot (mark-left m))) (tp (dot (mark-top m))) (r (dot (mark-right m))) (b (dot (mark-bottom m))) (some nil))
	  (declare (type (simple-array (unsigned-byte 32) (*)) whole out) (fixnum iw ih l tp r b))
	  (flet ((places (from n x0 size step low high) (let ((v (make-array n)) (x0 (if step x0 (dot x0)))) (dotimes (i n v) (setf (svref v i) (let* ((u (- (+ from i 0.5) x0)) (u (if step (mod u step) u))) (if (and (<= low (+ from i)) (< (+ from i) high) (<= 0 u) (< u size)) (min (1- size) (floor u)) nil)))))))
	    (let ((across (places x w x0 iw sx l r)) (down (places y h y0 ih sy tp b)))
	      (dotimes (j h) (let ((q (svref down j)) (at (* j w))) (declare (fixnum at)) (if q (let ((from (* iw (the fixnum q)))) (declare (fixnum from)) (dotimes (i w) (let ((u (svref across i))) (if u (progn (setq some t) (setf (aref out (+ at i)) (aref whole (+ from (the fixnum u))))))))))))))
	  (if some (round-off out m x y w h) nil))))))
(defun any-square (m x y w h)			;drawn on black and on white: how they differ is how much is seen through it
  (let* ((m (larger-mark m 1 x y)) (u (canvas-dots (draw-marks (list-of-one m) (make-canvas w h 0)))) (v (canvas-dots (draw-marks (list-of-one m) (make-canvas w h #xffffff)))) (out (make-array (* w h) :element-type '(unsigned-byte 32))) (some nil))
    (declare (type (simple-array (unsigned-byte 32) (*)) u v out))
    (dotimes (i (* w h))
      (let* ((c (aref u i)) (a (- 255 (- (logand 255 (ash (aref v i) -8)) (logand 255 (ash c -8))))))
	(declare (fixnum c a))
	(cond ((<= a 0) (setf (aref out i) 0)) ((>= a 255) (setq some t) (setf (aref out i) (logior #xff000000 c)))
	      (t (setq some t) (flet ((up (x) (min 255 (floor (* 255 x) a)))) (setf (aref out i) (logior (ash a 24) (ash (up (logand 255 (ash c -16))) 16) (ash (up (logand 255 (ash c -8))) 8) (up (logand 255 c)))))))))
    (if some out nil)))
(defun list-of-one (m) (vector m))
(defun larger-mark (m k x y)			;K times as large, and X and Y taken off
  (flet ((h (v) (- (* k v) x)) (v (n) (- (* k n) y)) (round-of (l) (mapcar #'(lambda (p) (cons (* k (car p)) (* k (cdr p)))) l)))
    (let ((d (mark-data m)))
      (make-mark :kind (mark-kind m) :left (- (dot (* k (mark-left m))) x) :top (- (dot (* k (mark-top m))) y) :right (- (dot (* k (mark-right m))) x) :bottom (- (dot (* k (mark-bottom m))) y) :color (mark-color m) :radii (if (mark-radii m) (round-of (mark-radii m)) nil)
	:data (ecase (mark-kind m)
		(:fill nil)
		(:ring (destructuring-bind (a b c e in) d (list (- (dot (* k a)) x) (- (dot (* k b)) y) (- (dot (* k c)) x) (- (dot (* k e)) y) (if in (round-of in) nil))))
		(:shape (loop for (a b) on d by #'cddr append (list (h a) (v b))))
		(:shadow (destructuring-bind (blur a b c e &optional inner) d (list (* k blur) (h a) (v b) (h c) (v e) inner)))
		(:shade (destructuring-bind (image a b w e sx sy) d (list image (h a) (v b) (* k w) (* k e) (if sx (* k sx) nil) (if sy (* k sy) nil) k)))
		(:picture (destructuring-bind (p a b w e sx sy) d (list p (h a) (v b) (* k w) (* k e) (if sx (* k sx) nil) (if sy (* k sy) nil)))))))))

;;;; Pictures in the size they're seen in
(defun scaled-surface (view p w h)
  (if (or (< w 1) (< h 1) (> w 8192) (> h 8192) (> (* w h) 20000000)) nil
    (let* ((key (cons w h)) (table (or (gethash p (view-made view)) (setf (gethash p (view-made view)) (make-hash-table :test #'equal)))) (s (gethash key table)))
      (or s (let ((s (kernel::picture-of w h (or (find-scaled view p w h) (keep-scaled view p w h))))) (push s (view-surfaces view)) (setf (gethash key table) s))))))
(defun find-scaled (view p w h) (let* ((key (cons w h)) (x (assoc p (gethash key (view-scaled view)))) (old (if (or x (null (view-older view))) nil (assoc p (gethash key (view-older view)))))) (if old (push old (gethash key (view-scaled view)))) (cdr (or x old))))
(defun keep-scaled (view p w h) (let ((v (scaled-dots p w h))) (push (cons p v) (gethash (cons w h) (view-scaled view))) v))
(defun rough-square (m k l tp x y w h)		;as MAKE-SQUARE, of a fourth of the dots each way
  (declare (fixnum x y w h))
  (let* ((small (larger-mark m (/ k 4) (floor l 4) (floor tp 4))) (sw (ceiling w 4)) (sh (ceiling h 4)) (from (make-square small (floor x 4) (floor y 4) sw sh)))
    (declare (fixnum sw sh))
    (if (null from) nil
      (let ((out (make-array (* w h) :element-type '(unsigned-byte 32))))
	(declare (type (simple-array (unsigned-byte 32) (*)) from out))
	(dotimes (j h out) (let ((a (* sw (ash j -2))) (b (* w j))) (declare (fixnum a b)) (dotimes (i w) (setf (aref out (the fixnum (+ b i))) (aref from (the fixnum (+ a (ash i -2))))))))))))
(defun make-shades (table m near k l tp w h)	;all the squares of a shade that aren't there yet, by several processes: each dot is worked out, and a page's background has millions
  (let ((places nil) (rough (and *rough* (> (* w h) 40000))))
    (dotimes (j (ceiling h +square+)) (dotimes (i (ceiling w +square+)) (if (gethash (cons i j) table) nil (push (cons i j) places))))
    (let* ((places (coerce places 'simple-vector)) (n (length places)) (made (make-array n)))
      (if (and rough (> n 0)) (setq *rough* :was))
      (in-bands n (if rough (floor (* w h) 8) (* w h))
	#'(lambda (a b) (loop for q from a below b do
	    (let* ((x (* +square+ (car (svref places q)))) (y (* +square+ (cdr (svref places q)))) (sw (min +square+ (- w x))) (sh (min +square+ (- h y))))
	      (setf (svref made q) (or (if rough (rough-square m k l tp x y sw sh) (make-square near x y sw sh)) :empty))))))
      (dotimes (q n) (setf (gethash (svref places q) table) (svref made q))))))
(defun prepare-view (view)
  "Makes the pictures of VIEW in the sizes they're seen in: for the process that makes the view, so that the one that draws doesn't wait."
  (let ((k (view-scale view)))
    (loop for m across (view-marks view) do (if (and (eq (mark-kind m) :picture) (null (mark-radii m))) (destructuring-bind (p x y w h sx sy) (mark-data m) (declare (ignore x y)) (let ((w (dot (* k w))) (h (dot (* k h)))) (if (and (null sx) (null sy) (null (picture-drawing p)) (< 0 w 8193) (< 0 h 8193) (<= (* w h) 20000000) (null (find-scaled view p w h))) (keep-scaled view p w h))))))
    (setq *whole* nil)
    (loop for m across (view-marks view) do
      (if (by-squares-p m k)
	(multiple-value-bind (table near l tp w h) (squares-of view m k)
	  (if (and (> w 0) (> h 0) (<= (* w h) 8000000)) (if (eq (mark-kind m) :shade) (make-shades table m near k l tp w h) (dotimes (j (ceiling h +square+)) (dotimes (i (ceiling w +square+)) (square-at table near i j w h))))))))	;larger ones a square at a time, when they're seen
    (setq *whole* nil))
  view)
(defun forget-view (view) (mapc #'kernel:free-surface (view-surfaces view)) (setf (view-surfaces view) nil) (clrhash (view-made view)) nil)
(defun shares (from to)				;for each dot of a row of TO: where it begins among FROM, and how much of it each of the next ones is, of 4096
  (let ((v (make-array to)) (k (/ from (float to 1.0))))
    (dotimes (i to v)
      (setf (svref v i)
	    (if (<= k 1.0)			;larger: between two
	      (let* ((c (- (* k (+ i 0.5)) 0.5)) (a (max 0 (floor c))) (b (min (1- from) (1+ a))) (f (max 0 (min 4096 (round (* 4096 (- c a))))))) (if (or (= a b) (= f 0)) (cons a '(4096)) (list a (- 4096 f) f)))
	      (let* ((x0 (* k i)) (x1 (min (float from 1.0) (* k (1+ i)))) (a (min (1- from) (floor x0))) (b (max (1+ a) (min from (ceiling x1)))) (l (loop for j from a below b collect (round (* 4096 (/ (max 0.0 (- (min x1 (+ j 1.0)) (max x0 (float j 1.0)))) (max 0.0001 (- x1 x0)))))))) (incf (first l) (- 4096 (reduce #'+ l))) (cons a l)))))))
(defvar *rough* nil)				;while a window's edge is dragged: pictures are only to be quick. :WAS, when some were made so
(defun rough-dots (p w h)			;the nearest dot of the picture for each
  (let* ((pw (picture-wide p)) (ph (picture-high p)) (d (picture-data p)) (out (make-array (* w h) :element-type '(unsigned-byte 32))) (across (make-array w :element-type '(unsigned-byte 32))))
    (declare (type (simple-array (unsigned-byte 32) (*)) d out across) (fixnum pw ph w h))
    (dotimes (i w) (setf (aref across i) (floor (* pw (+ i i 1)) (* 2 w))))
    (dotimes (j h out)
      (let ((from (* pw (the fixnum (floor (* ph (+ j j 1)) (* 2 h))))) (to (* j w)))
	(declare (fixnum from to))
	(dotimes (i w) (let ((c (aref d (the fixnum (+ from (aref across i)))))) (declare (fixnum c)) (setf (aref out (the fixnum (+ to i))) (logior (ash (logand c 255) 24) (ash c -8)))))))))
(defun scaled-dots (p w h)			;alpha, red, green, blue in one number each, as the 2D layer wants them
  (if (functionp (picture-data p)) (return-from scaled-dots (let ((d (funcall (picture-data p) w h))) (declare (type (simple-array (unsigned-byte 32) (*)) d)) (dotimes (i (length d) d) (let ((v (aref d i))) (setf (aref d i) (logior (ash (logand v 255) 24) (ash v -8))))))))
  (if (and *rough* (> (* w h) 10000) (not (and (= w (picture-wide p)) (= h (picture-high p))))) (progn (setq *rough* :was) (rough-dots p w h)) (fine-dots p w h)))
(defun in-bands (h size f)			;F of a first row and the one after the last, in several processes if there's much to do
  (let ((n (max 1 (min 8 h (floor size 150000))))) (if (= n 1) (funcall f 0 h) (kernel::call-with-workers n #'(lambda (i) (funcall f (floor (* i h) n) (floor (* (1+ i) h) n)))))))
(defun fine-dots (p w h)
  (let* ((pw (picture-wide p)) (ph (picture-high p)) (d (picture-data p)) (out (make-array (* w h) :element-type '(unsigned-byte 32))))
    (declare (type (simple-array (unsigned-byte 32) (*)) d out) (fixnum pw ph w h))
    (if (and (= pw w) (= ph h)) (dotimes (i (* w h) out) (let ((c (aref d i))) (declare (fixnum c)) (setf (aref out i) (logior (ash (logand c 255) 24) (ash c -8)))))
      (let* ((across (shares pw w)) (down (shares ph h)) (n (* 4 w)))	;each row made narrower first, colors times alpha, in 1/16ths
	(declare (fixnum n))
	(in-bands h (+ (* w ph) (* w h)) #'(lambda (j0 j1) (let ((rows (make-array ph :initial-element nil))) (declare (fixnum j0 j1))
	(flet ((row (j) (or (svref rows j)
			    (let ((v (make-array n :element-type '(unsigned-byte 32))) (from (* j pw)))
			      (declare (fixnum from))
			      (dotimes (i w)
				(let* ((s (svref across i)) (at (+ from (the fixnum (car s)))) (r 0) (g 0) (b 0) (a 0))
				  (declare (fixnum at r g b a))
				  (dolist (k (cdr s)) (let* ((c (aref d at)) (al (logand c 255)) (z (* (the fixnum k) al))) (declare (fixnum c al z)) (setq r (+ r (the fixnum (* z (logand 255 (ash c -24))))) g (+ g (the fixnum (* z (logand 255 (ash c -16))))) b (+ b (the fixnum (* z (logand 255 (ash c -8))))) a (+ a z) at (1+ at))))
				  (let ((o (* 4 i))) (declare (fixnum o)) (setf (aref v o) (ash r -12) (aref v (+ o 1)) (ash g -12) (aref v (+ o 2)) (ash b -12) (aref v (+ o 3)) (ash a -8)))))
			      (setf (svref rows j) v)))))
	  (let ((sum (make-array n)) (before (if (< j0 j1) (car (svref down j0)) 0)))
	    (do ((j j0 (1+ j))) ((>= j j1)) (declare (fixnum j))
	      (let* ((s (svref down j)) (at (car s)) (to (* j w)))
		(declare (fixnum to))
		(loop while (< before at) do (setf (svref rows before) nil) (incf before))
		(fill sum 0)
		(dolist (k (cdr s)) (let ((v (row at)) (k k)) (declare (fixnum k) (type (simple-array (unsigned-byte 32) (*)) v)) (dotimes (i n) (setf (svref sum i) (the fixnum (+ (the fixnum (svref sum i)) (the fixnum (* k (aref v i)))))))) (incf at))
		(dotimes (i w)
		  (let* ((o (* 4 i)) (a (svref sum (+ o 3))))
		    (declare (fixnum o a))
		    (setf (aref out (+ to i))
			  (if (<= a 32768) 0
			    (flet ((color (x) (declare (fixnum x)) (min 255 (floor (+ (* 16 x) (ash a -1)) a)))) (declare (inline color)) (logior (ash (min 255 (ash (+ a 32768) -16)) 24) (ash (color (svref sum o)) 16) (ash (color (svref sum (+ o 1))) 8) (color (svref sum (+ o 2)))))))))))))))) out))))

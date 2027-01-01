;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; Tokens to a tree, with the standard's exact repair of what's broken. Written from the HTML standard (WHATWG), 13.2.4 and 13.2.6: a function for each of its insertion modes. Ours.
;;; Not here yet: shadow roots made by a template, templates that patch another place (for=""), and which form a control belongs to.
(in-package "WEB-DOCUMENT")

(defstruct (builder (:include tokens) (:conc-name b-) (:copier nil))
  document (mode :initial) (back nil)
  (stack (make-array 64) :type simple-vector) (depth 0 :type fixnum)	;the open elements: the last one is at DEPTH - 1
  (active nil)				;the formatting that's on, the latest first: (element . attributes), or :MARK
  (templates nil) (head nil) (form nil) (frames-ok t) (foster nil) (scripting nil) (context nil) (fixed nil)
  (cells nil)				;characters in a table, till it's known what they are: (string from to), the latest first
  (parent nil) (before nil) (pieces nil)	;text that isn't in the tree yet, where it goes, and its pieces, the latest first
  (skip nil) (script nil) (came nil) (made nil) (shown nil) (over nil))	;MADE: called with an element that may be of a page's own kind, before it's in the tree; it gives that or another. SKIP: a newline just after <pre>. SCRIPT: called with a script element that's complete. CAME: with an element that brings something with it, such as an <iframe>, as soon as it's in the tree. SHOWN: whether there's a <selectedcontent>
(defconstant +deepest+ 512)			;the tree gets no deeper: what's further in is put beside. As in other browsers
(defconstant +most-open+ 4096)			;and this many may be open at once
(defconstant +most-formats+ 64)

(defun wrong (b what) (note b what (tk-at b)))
(defmacro now-open (b) `(let ((d (b-depth ,b))) (if (= d 0) nil (svref (b-stack ,b) (1- d)))))
(defun current (b) (now-open b))
(defun adjusted (b) (if (and (b-context b) (= (b-depth b) 1)) (b-context b) (now-open b)))
(defun push-element (b e)
  (let ((d (b-depth b)) (s (b-stack b))) (declare (fixnum d))
    (if (= d (length s)) (let ((new (make-array (* 2 d)))) (dotimes (i d) (setf (svref new i) (svref s i))) (setf (b-stack b) new s new)))
    (setf (svref s d) e (b-depth b) (1+ d)) e))
(defun pop-element (b) (let ((d (1- (b-depth b)))) (setf (b-depth b) d) (prog1 (svref (b-stack b) d) (setf (svref (b-stack b) d) 0))))
(defun open-at (b e) (let ((s (b-stack b))) (do ((i (1- (b-depth b)) (1- i))) ((< i 0) nil) (declare (fixnum i)) (if (eq (svref s i) e) (return i)))))
(defun close-at (b i)				;takes out the one there, wherever it is
  (declare (fixnum i)) (let ((s (b-stack b)) (d (1- (b-depth b)))) (declare (fixnum d)) (do ((k i (1+ k))) ((>= k d)) (declare (fixnum k)) (setf (svref s k) (svref s (1+ k)))) (setf (svref s d) 0 (b-depth b) d)))
(defun open-in (b e i) (declare (fixnum i)) (push-element b e) (let ((s (b-stack b))) (do ((k (1- (b-depth b)) (1- k))) ((<= k i)) (declare (fixnum k)) (setf (svref s k) (svref s (1- k)))) (setf (svref s i) e)))
(defun some-open (b tag) (let ((s (b-stack b))) (do ((i (1- (b-depth b)) (1- i))) ((< i 0) nil) (declare (fixnum i)) (if (eq (node-tag (svref s i)) tag) (return (svref s i))))))
(defun template-open (b) (and (b-templates b) (some-open b :template)))
(defun in-template-p (b) (or (template-open b) (and (b-context b) (eq (node-tag (b-context b)) :template))))

;;; ---- scopes: whether one's open with nothing in between that hides it
(defmacro scope-walk ((b e) found limit) `(let ((s (b-stack ,b))) (do ((i (1- (b-depth ,b)) (1- i))) ((< i 0) nil) (declare (fixnum i)) (let ((,e (svref s i))) (if ,found (return ,e)) (if ,limit (return nil))))))
(defun in-scope (b tag) (scope-walk (b e) (eq (node-tag e) tag) (bits-p (node-bits e) +scope+)))
(defun in-button-scope (b tag) (scope-walk (b e) (eq (node-tag e) tag) (or (bits-p (node-bits e) +scope+) (eq (node-tag e) :button))))
(defun in-list-scope (b tag) (scope-walk (b e) (eq (node-tag e) tag) (or (bits-p (node-bits e) +scope+) (member (node-tag e) '(:ol :ul)))))
(defun in-table-scope (b &rest tags) (scope-walk (b e) (and (node-tag e) (member (node-tag e) tags)) (member (node-tag e) '(:html :table :template))))
(defun element-in-scope (b x) (scope-walk (b e) (eq e x) (bits-p (node-bits e) +scope+)))
(defun heading-in-scope (b) (scope-walk (b e) (bits-p (node-bits e) +heading+) (bits-p (node-bits e) +scope+)))

;;; ---- closing
(defun close-to (b tag) (loop (if (= (b-depth b) 0) (return nil)) (if (eq (node-tag (pop-element b)) tag) (return t))))
(defun close-implied (b &optional but) (loop (let ((e (current b))) (if (and (bits-p (node-bits e) +implied+) (not (eq (node-tag e) but))) (pop-element b) (return nil)))))
(defun close-implied-in-tables (b) (loop (if (bits-p (node-bits (current b)) +implied-in-tables+) (pop-element b) (return nil))))
(defun close-with (b tag) (close-implied b tag) (if (eq (node-tag (current b)) tag) nil (wrong b :open-elements)) (close-to b tag))
(defun close-p (b) (if (in-button-scope b :p) (close-with b :p)))
(defun close-back-to (b &rest tags) (loop (if (or (member (node-tag (current b)) tags) (= (b-depth b) 1)) (return nil) (pop-element b))))
(defun table-context (b) (close-back-to b :table :template :html))
(defun body-context (b) (close-back-to b :tbody :tfoot :thead :template :html))
(defun row-context (b) (close-back-to b :tr :template :html))

;;; ---- where things go
(defun place (b &optional over)			;the parent, and the child before which it goes, or NIL
  (let ((target (or over (current b))) (before nil))
    (if (and (b-foster b) (bits-p (node-bits target) +table-part+) (eq (node-space target) :html))
      (let ((s (b-stack b)) (at nil))
	(do ((i (1- (b-depth b)) (1- i))) ((< i 0)) (declare (fixnum i)) (if (member (node-tag (svref s i)) '(:template :table)) (progn (setq at i) (return))))
	(cond ((null at) (setq target (svref s 0)))
	      ((eq (node-tag (svref s at)) :template) (setq target (svref s at)))
	      ((node-parent (svref s at)) (setq before (svref s at) target (node-parent before)))
	      (t (setq target (svref s (1- at)))))))
    (if (and (element-p target) (node-contents target)) (values (node-contents target) nil)
      (if (and (null over) (null before) (> (b-depth b) +deepest+) (> (depth-of target) +deepest+)) (values (node-parent target) nil) (values target before)))))
(defun depth-of (n) (let ((k 0)) (declare (fixnum k)) (loop (setq n (node-parent n)) (if (null n) (return k)) (incf k))))
(defun put-element (b e) (multiple-value-bind (parent before) (place b) (if (or (and (document-p parent) (root-element parent)) (and (node-custom e) (or (node-parent e) (do ((p parent (node-parent p))) ((null p) nil) (if (eq p e) (return t)))))) nil (link-node e parent before))) e)	;a page's constructor may have put E somewhere itself, even around PARENT

(defun flush-text (b)				;all the text that has come goes in, as one node, or into the one that's there
  (let ((pieces (b-pieces b)))
    (if pieces
      (let* ((parent (b-parent b)) (before (b-before b)) (previous (if before (node-previous before) (node-last parent))))
	(setf (b-pieces b) nil (b-parent b) nil (b-before b) nil)
	(if (text-p previous) (setf (leaf-data previous) (cut-pieces (append pieces (list (list (leaf-data previous) 0 (length (leaf-data previous)))))))
	  (link-node (new-text (cut-pieces pieces)) parent before))))))
(defun cut-pieces (pieces)			;the latest is first
  (if (null (cdr pieces)) (let ((p (car pieces))) (cut (first p) (second p) (third p)))
    (let* ((n (let ((n 0)) (dolist (p pieces n) (incf n (- (third p) (second p)))))) (all (make-string n)) (k n)) (declare (simple-string all) (fixnum k n))
      (dolist (p pieces all) (let ((s (first p)) (from (second p))) (declare (simple-string s) (fixnum from)) (do ((i (1- (third p)) (1- i))) ((< i from)) (declare (fixnum i)) (decf k) (setf (schar all k) (schar s i))))))))
(defun put-characters (b string from to)
  (declare (fixnum from to))
  (if (< from to)
    (multiple-value-bind (parent before) (place b)
      (if (document-p parent) nil
	(progn (if (and (b-pieces b) (not (and (eq parent (b-parent b)) (eq before (b-before b))))) (flush-text b))
	       (setf (b-parent b) parent (b-before b) before) (push (list string from to) (b-pieces b)))))))
(defun put-comment (b &optional parent) (multiple-value-bind (p before) (if parent (values parent nil) (place b)) (link-node (if (eq (tk-target b) :comment) (new-comment (tk-text b)) (new-processing (tk-target b) (tk-text b))) p before)))

(defun new-one (b name space attributes)
  (let ((e (element-of name space attributes)))
    (if (eq space :html)
      (let ((is (and attributes (is-in attributes))))
	(if is (setf (node-custom e) (make-custom :is is)))
	(if (and (b-made b) (or is (and (null (name-key name)) (find #\- (name-text name))))) (progn (flush-text b) (funcall (b-made b) e)) e))
      e)))
(defun insert-tag (b) (if (eq (name-key (tk-name b)) :selectedcontent) (setf (b-shown b) t)) (let ((e (new-one b (tk-name b) :html (tk-attributes b)))) (put-element b e) (push-element b e) (if (and (b-came b) (or (node-custom e) (member (node-tag e) '(:iframe :frame :object :img :link)))) (funcall (b-came b) e)) e))	;an element for the token, in the tree and open
(defun insert-plain (b text) (let ((e (new-one b (know-name text) :html nil))) (put-element b e) (push-element b e)))
(defun know-name (text) (name-in *known* (hash-of text) text 0 (length text) nil))
(defun insert-void (b) (insert-tag b) (pop-element b) (setf (tk-closed b) nil))
(defun insert-foreign (b space)
  (let* ((name (tk-name b)) (svg (eq space :svg)) (all (tk-attributes b)))
    (if svg (setq name (gethash name *large-in-svg* name)))
    (if all (setq all (loop for (n v) on all by #'cddr collect (or (gethash n *foreign-attributes*) (if svg (gethash n *large-attributes*) (if (eq n (car *definition-url*)) (cdr *definition-url*) nil)) n) collect v)))
    (let ((e (new-one b name space all))) (put-element b e) (push-element b e))))

;;; ---- formatting that's on
(defun clear-formats (b) (loop (let ((x (pop (b-active b)))) (if (or (null x) (eq x :mark)) (return nil)))))
(defun same-attributes (a b)			;in any order
  (and (= (length (the list a)) (length (the list b))) (do ((l a (cddr l))) ((null l) t) (if (do ((m b (cddr m))) ((null m) nil) (if (and (eq (car l) (car m)) (string= (cadr l) (cadr m))) (return t))) nil (return nil)))))
(defun add-format (b e)				;no more than three alike
  (let ((alike 0) (n 0) (last nil))
    (dolist (x (b-active b)) (if (eq x :mark) (return)) (incf n) (if (and (eq (node-name (car x)) (node-name e)) (same-attributes (cdr x) (node-attributes e))) (progn (incf alike) (setq last x))))
    (if (>= alike 3) (setf (b-active b) (delete last (b-active b) :test #'eq :count 1))
      (if (>= n +most-formats+) (let ((k 0)) (setf (b-active b) (remove-if #'(lambda (x) (declare (ignore x)) (= (incf k) n)) (b-active b))))))
    (push (cons e (node-attributes e)) (b-active b)) e))
(defun again-open (b)				;those that were closed by something else are opened again
  (let ((l (b-active b)))
    (if (or (null l) (eq (car l) :mark) (open-at b (caar l))) nil
      (let ((these nil))
	(do ((m l (cdr m))) ((or (null m) (eq (car m) :mark) (open-at b (caar m)))) (push m these))
	(dolist (m these) (let ((e (element-of (node-name (caar m)) :html (cdar m)))) (put-element b e) (push-element b e) (setf (car m) (cons e (cdar m)))))))))
(defun active-format (b tag) (dolist (x (b-active b) nil) (if (eq x :mark) (return nil)) (if (eq (node-tag (car x)) tag) (return x))))
(defun drop-format (b x) (setf (b-active b) (delete x (b-active b) :test #'eq :count 1)))

(defun close-format (b)				;the adoption agency: </b> where something else is open in between
  (let* ((tag (name-key (tk-name b))) (c (current b)))
    (if (and (eq (node-tag c) tag) (not (find c (b-active b) :key #'(lambda (x) (if (consp x) (car x) nil))))) (pop-element b)
      (dotimes (outer 8)
	(let* ((x (active-format b tag)) (f (if x (car x) nil)) (at (if f (open-at b f) nil)) (block nil))
	  (cond ((null x) (return (close-other b))) ((null at) (wrong b :adoption-agency-1.2) (return (drop-format b x))) ((not (element-in-scope b f)) (wrong b :adoption-agency-4.4) (return nil)))
	  (if (eq f (current b)) nil (wrong b :adoption-agency-1.3))
	  (do ((i (1+ at) (1+ i))) ((>= i (b-depth b))) (declare (fixnum i)) (if (bits-p (node-bits (svref (b-stack b) i)) +special+) (progn (setq block i) (return))))
	  (if (null block) (progn (setf (b-active b) (delete x (b-active b) :test #'eq :count 1)) (loop (if (eq (pop-element b) f) (return))) (return nil)))
	  (let* ((far (svref (b-stack b) block)) (above (svref (b-stack b) (1- at))) (last far) (i block) (inner 0) (mark x))	;MARK: the new one goes just before this one in the list, which is after it in time
	    (declare (fixnum i inner))
	    (loop
	      (incf inner) (decf i)
	      (let* ((n (svref (b-stack b) i)) (y (find n (b-active b) :key #'(lambda (x) (if (consp x) (car x) nil)))))
		(if (eq n f) (return))
		(if (and (> inner 3) y) (progn (drop-format b y) (setq y nil)))
		(if (null y) (close-at b i)
		  (let ((new (element-of (node-name n) :html (cdr y)))) (setf (car y) new (svref (b-stack b) i) new) (if (eq last far) (setq mark y)) (remove-node last) (link-node last new nil) (setq last new)))))
	    (remove-node last) (multiple-value-bind (parent before) (place b above) (link-node last parent before))
	    (let ((new (element-of (node-name f) :html (cdr x))) (inside (or (node-contents far) far)) (entry nil))
	      (do-children (c inside) (link-node (remove-node c) new nil))
	      (link-node new inside nil) (setq entry (cons new (cdr x)))
	      (if (eq mark x) (setf (b-active b) (substitute entry x (b-active b) :test #'eq))
		(setf (b-active b) (loop for y in (b-active b) if (eq y mark) collect entry if (not (eq y x)) collect y)))
	      (close-at b (open-at b f)) (open-in b new (1+ (open-at b far))))))))))
(defun same-name (e name) (let ((n (node-name e))) (and (eq (node-space e) :html) (or (eq n name) (and (null (name-key n)) (string= (name-text n) (name-text name)))))))
(defun close-other (b)				;any other end tag
  (let ((name (tk-name b)) (s (b-stack b)))
    (do ((i (1- (b-depth b)) (1- i))) ((< i 0) nil) (declare (fixnum i))
      (let ((e (svref s i)))
	(cond ((same-name e name) (loop (let ((c (current b))) (if (and (bits-p (node-bits c) +implied+) (not (same-name c name))) (pop-element b) (return))))
	       (if (eq e (current b)) nil (wrong b :unexpected-end-tag)) (loop (if (eq (pop-element b) e) (return))) (return nil))
	      ((bits-p (node-bits e) +special+) (wrong b :unexpected-end-tag) (return nil)))))))

;;; ---- which mode it is, from what's open
(defun find-mode (b)
  (setf (b-mode b)
    (do ((i (1- (b-depth b)) (1- i))) (nil) (declare (fixnum i))
      (let* ((last (= i 0)) (e (if (and last (b-context b)) (b-context b) (svref (b-stack b) i))))
	(case (node-tag e)
	  ((:td :th) (if last nil (return :cell))) (:tr (return :row)) ((:tbody :thead :tfoot) (return :rows)) (:caption (return :caption)) (:colgroup (return :columns)) (:table (return :table))
	  (:template (return (car (b-templates b)))) (:head (if last nil (return :head))) (:body (return :body)) (:frameset (return :frames)) (:html (return (if (b-head b) :after-head :before-head))))
	(if last (return :body))))))

;;; ---- the dispatcher. KIND is what NEXT-TOKEN gave, but characters are :BLANK if they're all space and the mode asks
(defun foreign-p (b kind)			;whether the token is for the rules of SVG and MathML
  (let ((e (if (= (b-depth b) 0) nil (adjusted b))))
    (cond ((or (null e) (eq (node-space e) :html) (eq kind :over)) nil)
	  ((and (bits-p (node-bits e) +math-text+) (or (member kind '(:characters :null)) (and (eq kind :start) (not (member (name-key (tk-name b)) '(:mglyph :malignmark)))))) nil)
	  ((and (eq (node-space e) :math) (eq (name-key (node-name e)) :annotation-xml) (eq kind :start) (eq (name-key (tk-name b)) :svg)) nil)
	  ((and (bits-p (node-bits e) +html-inside+) (member kind '(:start :characters :null))) nil)
	  (t t))))
(defun take-token (b kind)
  (case kind
    (:characters (take-characters b))
    (t (if (eq (b-mode b) :table-text) (if (eq kind :null) (return-from take-token nil) (finish-cells b)))
       (setf (b-skip b) nil)
       (if (eq kind :comment) (setf (tk-target b) :comment)) (if (eq kind :processing) (setq kind :comment))
       (if (eq kind :null) nil (flush-text b))
       (if (foreign-p b kind) (in-foreign b kind) (in-mode b kind))
       (if (and (eq kind :start) (tk-closed b)) (wrong b :non-void-html-element-start-tag-with-trailing-solidus))
       (let ((e (if (= (b-depth b) 0) nil (adjusted b)))) (setf (tk-foreign b) (and e (not (eq (node-space e) :html))))))))
(defun in-mode (b kind)
  (case (b-mode b)
    (:body (in-body b kind)) (:text (in-text b kind)) (:cell (in-cell b kind)) (:row (in-row b kind)) (:rows (in-rows b kind)) (:table (in-table b kind)) (:caption (in-caption b kind)) (:columns (in-columns b kind)) (:head (in-head b kind))
    (:after-head (after-head b kind)) (:template (in-template b kind)) (:before-head (before-head b kind)) (:before-html (before-html b kind)) (:initial (at-first b kind)) (:head-noscript (in-head-noscript b kind))
    (:after-body (after-body b kind)) (:frames (in-frames b kind)) (:after-frames (after-frames b kind)) (:after-all (after-all b kind)) (:after-all-frames (after-all-frames b kind)) (:table-text (finish-cells b) (in-mode b kind))))
(defun again (b kind) (if (eq kind :characters) (take-characters b) (in-mode b kind)))
(defun all-blank (string from to) (declare (simple-string string) (fixnum from to)) (do ((i from (1+ i))) ((>= i to) t) (declare (fixnum i)) (if (blank-p (schar string i)) nil (return nil))))
(defun take-characters (b)
  (if (b-skip b) (progn (setf (b-skip b) nil) (if (and (< (tk-from b) (tk-to b)) (eql (schar (tk-piece b) (tk-from b)) #\Newline)) (incf (tk-from b)))))
  (loop
    (let ((from (tk-from b)) (to (tk-to b)) (piece (tk-piece b)) (mode (b-mode b)))
      (declare (fixnum from to) (simple-string piece))
      (if (>= from to) (return))
      (cond ((foreign-p b :characters) (put-characters b piece from to) (if (and (b-frames-ok b) (not (all-blank piece from to))) (setf (b-frames-ok b) nil)) (return))
	    ((eq mode :text) (put-characters b piece from to) (return))
	    ((member mode '(:body :cell :caption :template)) (body-characters b piece from to) (return))
	    ((eq mode :table-text) (push (list piece from to) (b-cells b)) (return))
	    ((member mode '(:table :rows :row))
	     (if (member (node-tag (current b)) '(:table :tbody :template :tfoot :thead :tr)) (setf (b-cells b) nil (b-back b) mode (b-mode b) :table-text)
	       (progn (wrong b :unexpected-char-implies-table-voodoo) (setf (b-foster b) t) (body-characters b piece from to) (setf (b-foster b) nil) (return))))
	    ((blank-p (schar piece from))	;space first, and the rest by itself
	     (let ((i from)) (declare (fixnum i)) (loop (if (and (< i to) (blank-p (schar piece i))) (incf i) (return)))
	       (setf (tk-to b) i) (in-mode b :blank) (setf (tk-to b) to (tk-from b) i)))
	    ((member mode '(:frames :after-frames :after-all-frames)) (wrong b :unexpected-char-in-frameset) (let ((i from)) (declare (fixnum i)) (loop (if (and (< i to) (not (blank-p (schar piece i)))) (incf i) (return))) (setf (tk-from b) i)))
	    ((and (eq mode :columns) (not (eq (node-tag (current b)) :colgroup))) (wrong b :unexpected-characters-in-column-group) (let ((i from)) (declare (fixnum i)) (loop (if (and (< i to) (not (blank-p (schar piece i)))) (incf i) (return))) (setf (tk-from b) i)))
	    (t (in-mode b :characters) (return))))))		;these change the mode and come back here by AGAIN
(defun body-characters (b piece from to) (again-open b) (put-characters b piece from to) (if (and (b-frames-ok b) (not (all-blank piece from to))) (setf (b-frames-ok b) nil)))
(defun put-token (b) (put-characters b (tk-piece b) (tk-from b) (tk-to b)))
(defun finish-cells (b)
  (let ((cells (reverse (b-cells b))))
    (setf (b-cells b) nil (b-mode b) (b-back b))
    (if (every #'(lambda (c) (all-blank (first c) (second c) (third c))) cells) (dolist (c cells) (put-characters b (first c) (second c) (third c)))
      (progn (wrong b :foster-parenting-character) (setf (b-foster b) t) (dolist (c cells) (body-characters b (first c) (second c) (third c))) (setf (b-foster b) nil)))
    (flush-text b)))

;;; ---- the modes
(defmacro tag-case (b &body clauses) `(case (name-key (tk-name ,b)) ,@clauses))
(defvar *quirky-starts*
  '("+//silmaril//dtd html pro v0r11 19970101//" "-//as//dtd html 3.0 aswedit + extensions//" "-//advasoft ltd//dtd html 3.0 aswedit + extensions//" "-//ietf//dtd html 2.0 level 1//" "-//ietf//dtd html 2.0 level 2//"
    "-//ietf//dtd html 2.0 strict level 1//" "-//ietf//dtd html 2.0 strict level 2//" "-//ietf//dtd html 2.0 strict//" "-//ietf//dtd html 2.0//" "-//ietf//dtd html 2.1e//" "-//ietf//dtd html 3.0//" "-//ietf//dtd html 3.2 final//"
    "-//ietf//dtd html 3.2//" "-//ietf//dtd html 3//" "-//ietf//dtd html level 0//" "-//ietf//dtd html level 1//" "-//ietf//dtd html level 2//" "-//ietf//dtd html level 3//" "-//ietf//dtd html strict level 0//"
    "-//ietf//dtd html strict level 1//" "-//ietf//dtd html strict level 2//" "-//ietf//dtd html strict level 3//" "-//ietf//dtd html strict//" "-//ietf//dtd html//" "-//metrius//dtd metrius presentational//"
    "-//microsoft//dtd internet explorer 2.0 html strict//" "-//microsoft//dtd internet explorer 2.0 html//" "-//microsoft//dtd internet explorer 2.0 tables//" "-//microsoft//dtd internet explorer 3.0 html strict//"
    "-//microsoft//dtd internet explorer 3.0 html//" "-//microsoft//dtd internet explorer 3.0 tables//" "-//netscape comm. corp.//dtd html//" "-//netscape comm. corp.//dtd strict html//" "-//o'reilly and associates//dtd html 2.0//"
    "-//o'reilly and associates//dtd html extended 1.0//" "-//o'reilly and associates//dtd html extended relaxed 1.0//" "-//sq//dtd html 2.0 hotmetal + extensions//"
    "-//softquad software//dtd hotmetal pro 6.0::19990601::extensions to html 4.0//" "-//softquad//dtd hotmetal pro 4.0::19971010::extensions to html 4.0//" "-//spyglass//dtd html 2.0 extended//"
    "-//sun microsystems corp.//dtd hotjava html//" "-//sun microsystems corp.//dtd hotjava strict html//" "-//w3c//dtd html 3 1995-03-24//" "-//w3c//dtd html 3.2 draft//" "-//w3c//dtd html 3.2 final//" "-//w3c//dtd html 3.2//"
    "-//w3c//dtd html 3.2s draft//" "-//w3c//dtd html 4.0 frameset//" "-//w3c//dtd html 4.0 transitional//" "-//w3c//dtd html experimental 19960712//" "-//w3c//dtd html experimental 970421//" "-//w3c//dtd w3 html//"
    "-//w3o//dtd w3 html 3.0//" "-//webtechs//dtd mozilla html 2.0//" "-//webtechs//dtd mozilla html//"))
(defun mode-for (b)				;from the doctype
  (let ((public (tk-public b)) (system (tk-system b)))
    (flet ((starts (&rest l) (and public (some #'(lambda (s) (and (>= (length public) (length s)) (string-equal s public :end2 (length s)))) l))) (is (x s) (and x (string-equal x s))))
      (cond ((or (tk-broken b) (not (equal (tk-target b) "html")) (is public "-//W3O//DTD W3 HTML Strict 3.0//EN//") (is public "-/W3C/DTD HTML 4.0 Transitional/EN") (is public "HTML")
		 (is system "http://www.ibm.com/data/dtd/v11/ibmxhtml1-transitional.dtd") (apply #'starts *quirky-starts*)
		 (and (or (null system) (equal system "")) (starts "-//W3C//DTD HTML 4.01 Frameset//" "-//W3C//DTD HTML 4.01 Transitional//"))) :quirks)
	    ((starts "-//W3C//DTD XHTML 1.0 Frameset//" "-//W3C//DTD XHTML 1.0 Transitional//" "-//W3C//DTD HTML 4.01 Frameset//" "-//W3C//DTD HTML 4.01 Transitional//") :limited)
	    (t :standard)))))
(defun at-first (b kind)
  (case kind
    (:blank nil) (:comment (put-comment b (b-document b)))
    (:doctype
     (if (or (not (equal (tk-target b) "html")) (tk-public b) (not (or (null (tk-system b)) (equal (tk-system b) "about:legacy-compat")))) (wrong b :unknown-doctype))
     (link-node (new-doctype (or (tk-target b) "") (or (tk-public b) "") (or (tk-system b) "")) (b-document b) nil)
     (if (b-fixed b) nil (setf (document-mode (b-document b)) (mode-for b))) (setf (b-mode b) :before-html))
    (t (wrong b :expected-doctype) (if (b-fixed b) nil (setf (document-mode (b-document b)) :quirks)) (setf (b-mode b) :before-html) (again b kind))))
(defun before-html (b kind)
  (flet ((other () (let ((e (element-of (know-name "html") :html nil))) (link-node e (b-document b) nil) (push-element b e) (setf (b-mode b) :before-head) (again b kind))))
    (case kind
      (:doctype (wrong b :unexpected-doctype)) (:comment (put-comment b (b-document b))) (:blank nil)
      (:start (tag-case b (:html (let ((e (element-of (tk-name b) :html (tk-attributes b)))) (link-node e (b-document b) nil) (push-element b e) (setf (b-mode b) :before-head))) (t (other))))
      (:end (tag-case b ((:head :body :html :br) (other)) (t (wrong b :unexpected-end-tag))))
      (t (other)))))
(defun before-head (b kind)
  (flet ((other () (setf (b-head b) (insert-plain b "head") (b-mode b) :head) (again b kind)))
    (case kind
      (:blank nil) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype))
      (:start (tag-case b (:html (in-body b kind)) (:head (setf (b-head b) (insert-tag b) (b-mode b) :head)) (t (other))))
      (:end (tag-case b ((:head :body :html :br) (other)) (t (wrong b :unexpected-end-tag))))
      (t (other)))))
(defun take-raw (b state) (insert-tag b) (setf (tk-state b) state (b-back b) (b-mode b) (b-mode b) :text))
(defun in-head (b kind)
  (flet ((other () (pop-element b) (setf (b-mode b) :after-head) (again b kind)))
    (case kind
      (:blank (put-token b)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype))
      (:start
       (tag-case b
	 (:html (in-body b kind)) ((:base :basefont :bgsound :link :meta) (insert-void b)) (:title (take-raw b :references)) ((:noframes :style) (take-raw b :raw))
	 (:noscript (if (b-scripting b) (take-raw b :raw) (progn (insert-tag b) (setf (b-mode b) :head-noscript))))
	 (:script (take-raw b :script) (setf (tk-escaped b) 0 (tk-dashes b) 0))
	 (:template (insert-tag b) (push :mark (b-active b)) (setf (b-frames-ok b) nil (b-mode b) :template) (push :template (b-templates b)))
	 (:head (wrong b :two-heads-are-not-better-than-one)) (t (other))))
      (:end
       (tag-case b
	 (:head (pop-element b) (setf (b-mode b) :after-head)) ((:body :html :br) (other))
	 (:template (if (null (some-open b :template)) (wrong b :unexpected-end-tag)
		      (progn (close-implied-in-tables b) (if (eq (node-tag (current b)) :template) nil (wrong b :expected-closing-tag)) (close-to b :template) (clear-formats b) (pop (b-templates b)) (find-mode b))))
	 (t (wrong b :unexpected-end-tag))))
      (t (other)))))
(defun in-head-noscript (b kind)
  (flet ((other () (wrong b :unexpected-in-noscript) (pop-element b) (setf (b-mode b) :head) (again b kind)))
    (case kind
      (:doctype (wrong b :unexpected-doctype)) ((:blank :comment) (in-head b kind))
      (:start (tag-case b (:html (in-body b kind)) ((:basefont :bgsound :link :meta :noframes :style) (in-head b kind)) ((:head :noscript) (wrong b :unexpected-start-tag)) (t (other))))
      (:end (tag-case b (:noscript (pop-element b) (setf (b-mode b) :head)) (:br (other)) (t (wrong b :unexpected-end-tag))))
      (t (other)))))
(defun after-head (b kind)
  (flet ((other () (insert-plain b "body") (setf (b-frames-ok b) t (b-mode b) :body) (again b kind)))
    (case kind
      (:blank (put-token b)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype))
      (:start
       (tag-case b
	 (:html (in-body b kind)) (:body (insert-tag b) (setf (b-frames-ok b) nil (b-mode b) :body)) (:frameset (insert-tag b) (setf (b-mode b) :frames)) (:head (wrong b :unexpected-start-tag))
	 (t (if (bits-p (name-bits (tk-name b)) +head-part+)
	      (progn (wrong b :unexpected-start-tag-out-of-my-head) (push-element b (b-head b)) (in-head b kind) (let ((i (open-at b (b-head b)))) (if i (close-at b i))))
	      (other)))))
      (:end (tag-case b (:template (in-head b kind)) ((:body :html :br) (other)) (t (wrong b :unexpected-end-tag))))
      (t (other)))))

(defun add-attributes (b e) (loop for (n v) on (tk-attributes b) by #'cddr do (if (do ((l (node-attributes e) (cddr l))) ((null l) nil) (if (eq (car l) n) (return t))) nil (setf (node-attributes e) (append (node-attributes e) (list n v))))))
(defun all-may-be-open (b)
  (dotimes (i (b-depth b)) (let ((e (svref (b-stack b) i))) (if (or (bits-p (node-bits e) +implied-in-tables+) (member (node-tag e) '(:body :html))) (if (member (node-tag e) '(:caption :colgroup)) (return (wrong b :expected-closing-tag))) (return (wrong b :expected-closing-tag))))))
(defun hidden-p (b) (let ((type (value-of (tk-attributes b) :type))) (and type (string-equal type "hidden"))))
(defun in-body (b kind)
  (case kind
    (:start (body-start b)) (:end (body-end b)) (:null (wrong b :unexpected-null-character)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype))
    ((:characters :blank) (body-characters b (tk-piece b) (tk-from b) (tk-to b)))
    (:over (if (b-templates b) (in-template b kind) (progn (all-may-be-open b) (setf (b-over b) t))))))
(defun insert-block (b) (close-p b) (insert-tag b))
(defun body-start (b)
  (if (and (> (b-depth b) +most-open+) (not (bits-p (name-bits (tk-name b)) +void+ +raw+ +head-part+))) (return-from body-start (wrong b :too-many-open)))
  (tag-case b
    ((:div :address :article :aside :blockquote :center :details :dialog :dir :dl :fieldset :figcaption :figure :footer :header :hgroup :main :menu :nav :ol :p :search :section :summary :ul) (insert-block b))
    ((:a) (let ((x (active-format b :a)))
	    (if x (progn (wrong b :unexpected-start-tag-implies-end-tag) (close-format b) (drop-format b x) (let ((i (open-at b (car x)))) (if i (close-at b i)))))
	    (again-open b) (add-format b (insert-tag b))))
    ((:b :big :code :em :font :i :s :small :strike :strong :tt :u) (again-open b) (add-format b (insert-tag b)))
    ((:area :br :embed :img :keygen :wbr) (again-open b) (insert-void b) (setf (b-frames-ok b) nil))
    (:li (list-item b :li)) ((:dd :dt) (list-item b :dd :dt))
    ((:h1 :h2 :h3 :h4 :h5 :h6) (close-p b) (if (bits-p (node-bits (current b)) +heading+) (progn (wrong b :unexpected-start-tag) (pop-element b))) (insert-tag b))
    ((:base :basefont :bgsound :link :meta :noframes :script :style :template :title) (in-head b :start))
    (:html (wrong b :non-html-root) (if (some-open b :template) nil (add-attributes b (svref (b-stack b) 0))))
    (:body (wrong b :unexpected-start-tag) (if (or (< (b-depth b) 2) (not (eq (node-tag (svref (b-stack b) 1)) :body)) (some-open b :template)) nil (progn (setf (b-frames-ok b) nil) (add-attributes b (svref (b-stack b) 1)))))
    (:frameset (wrong b :unexpected-start-tag)
	       (if (or (< (b-depth b) 2) (not (eq (node-tag (svref (b-stack b) 1)) :body)) (not (b-frames-ok b))) nil
		 (progn (remove-node (svref (b-stack b) 1)) (loop (if (= (b-depth b) 1) (return) (pop-element b))) (insert-tag b) (setf (b-mode b) :frames))))
    ((:pre :listing) (insert-block b) (setf (b-skip b) t (b-frames-ok b) nil))
    (:form (if (and (b-form b) (not (in-template-p b))) (wrong b :unexpected-start-tag) (progn (close-p b) (let ((e (insert-tag b))) (if (in-template-p b) nil (setf (b-form b) e))))))
    (:plaintext (insert-block b) (setf (tk-state b) :plain))
    (:button (if (in-scope b :button) (progn (wrong b :unexpected-start-tag-implies-end-tag) (close-implied b) (close-to b :button))) (again-open b) (insert-tag b) (setf (b-frames-ok b) nil))
    (:nobr (again-open b) (if (in-scope b :nobr) (progn (wrong b :unexpected-start-tag-implies-end-tag) (close-format b) (again-open b))) (add-format b (insert-tag b)))
    ((:applet :marquee :object) (again-open b) (insert-tag b) (push :mark (b-active b)) (setf (b-frames-ok b) nil))
    (:table (if (eq (document-mode (b-document b)) :quirks) nil (close-p b)) (insert-tag b) (setf (b-frames-ok b) nil (b-mode b) :table))
    (:input (if (and (b-context b) (eq (node-tag (b-context b)) :select)) (wrong b :unexpected-input-in-select)
	      (progn (if (in-scope b :select) (progn (wrong b :unexpected-input-in-select) (close-to b :select))) (again-open b) (insert-void b) (if (hidden-p b) nil (setf (b-frames-ok b) nil)))))
    ((:param :source :track) (insert-void b))
    (:hr (close-p b) (if (in-scope b :select) (progn (close-implied b) (if (or (in-scope b :option) (in-scope b :optgroup)) (wrong b :unexpected-start-tag)))) (insert-void b) (setf (b-frames-ok b) nil))
    (:image (wrong b :unexpected-start-tag-treated-as) (setf (tk-name b) (know-name "img")) (body-start b))
    (:textarea (insert-tag b) (setf (b-skip b) t (tk-state b) :references (b-back b) (b-mode b) (b-frames-ok b) nil (b-mode b) :text))
    (:xmp (close-p b) (again-open b) (setf (b-frames-ok b) nil) (take-raw b :raw))
    (:iframe (setf (b-frames-ok b) nil) (take-raw b :raw)) (:noembed (take-raw b :raw))
    (:noscript (if (b-scripting b) (take-raw b :raw) (progn (again-open b) (insert-tag b))))
    (:select (cond ((and (b-context b) (eq (node-tag (b-context b)) :select)) (wrong b :unexpected-select-in-select)) ((in-scope b :select) (wrong b :unexpected-select-in-select) (close-to b :select))
		   (t (again-open b) (insert-tag b) (setf (b-frames-ok b) nil))))
    (:option (if (in-scope b :select) (progn (close-implied b :optgroup) (if (in-scope b :option) (wrong b :unexpected-start-tag))) (if (eq (node-tag (current b)) :option) (pop-element b))) (again-open b) (insert-tag b))
    (:optgroup (if (in-scope b :select) (progn (close-implied b) (if (or (in-scope b :option) (in-scope b :optgroup)) (wrong b :unexpected-start-tag))) (if (eq (node-tag (current b)) :option) (pop-element b))) (again-open b) (insert-tag b))
    ((:rb :rtc) (if (in-scope b :ruby) (progn (close-implied b) (if (eq (node-tag (current b)) :ruby) nil (wrong b :unexpected-start-tag)))) (insert-tag b))
    ((:rp :rt) (if (in-scope b :ruby) (progn (close-implied b :rtc) (if (member (node-tag (current b)) '(:rtc :ruby)) nil (wrong b :unexpected-start-tag)))) (insert-tag b))
    ((:math :svg) (again-open b) (insert-foreign b (name-key (tk-name b))) (if (tk-closed b) (progn (pop-element b) (setf (tk-closed b) nil))))
    ((:caption :col :colgroup :frame :head :tbody :td :tfoot :th :thead :tr) (wrong b :unexpected-start-tag-ignored))
    (t (again-open b) (insert-tag b))))
(defun list-item (b &rest tags)			;<li> ends the <li> before it, <dt> or <dd> either
  (setf (b-frames-ok b) nil)
  (let ((s (b-stack b)))
    (do ((i (1- (b-depth b)) (1- i))) ((< i 0)) (declare (fixnum i))
      (let ((e (svref s i)))
	(cond ((and (node-tag e) (member (node-tag e) tags)) (close-with b (node-tag e)) (return)) ((and (bits-p (node-bits e) +special+) (not (member (node-tag e) '(:address :div :p)))) (return))))))
  (insert-block b))
(defun body-end (b)
  (let ((tag (name-key (tk-name b))))
    (case tag
      (:p (if (in-button-scope b :p) nil (progn (wrong b :unexpected-end-tag) (insert-plain b "p"))) (close-with b :p))
      ((:a :b :big :code :em :font :i :nobr :s :small :strike :strong :tt :u) (close-format b))
      ((:div :address :article :aside :blockquote :button :center :details :dialog :dir :dl :fieldset :figcaption :figure :footer :header :hgroup :listing :main :menu :nav :ol :pre :search :section :select :summary :ul)
       (if (in-scope b tag) (progn (close-implied b) (if (eq (node-tag (current b)) tag) nil (wrong b :end-tag-too-early)) (close-to b tag)) (wrong b :unexpected-end-tag)))
      (:li (if (in-list-scope b :li) (close-with b :li) (wrong b :unexpected-end-tag))) ((:dd :dt) (if (in-scope b tag) (close-with b tag) (wrong b :unexpected-end-tag)))
      ((:h1 :h2 :h3 :h4 :h5 :h6)
       (if (heading-in-scope b) (progn (close-implied b) (if (eq (node-tag (current b)) tag) nil (wrong b :end-tag-too-early)) (loop (if (bits-p (node-bits (pop-element b)) +heading+) (return)))) (wrong b :unexpected-end-tag)))
      (:template (in-head b :end))
      ((:body :html) (if (in-scope b :body) (progn (all-may-be-open b) (setf (b-mode b) :after-body) (if (eq tag :html) (in-mode b :end))) (wrong b :unexpected-end-tag)))
      (:form
       (if (in-template-p b) (if (in-scope b :form) (progn (close-implied b) (if (eq (node-tag (current b)) :form) nil (wrong b :unexpected-end-tag)) (close-to b :form)) (wrong b :unexpected-end-tag))
	 (let ((e (b-form b))) (setf (b-form b) nil)
	   (if (and e (element-in-scope b e)) (progn (close-implied b) (if (eq (current b) e) nil (wrong b :end-tag-too-early-ignored)) (close-at b (open-at b e))) (wrong b :unexpected-end-tag)))))
      ((:applet :marquee :object) (if (in-scope b tag) (progn (close-implied b) (if (eq (node-tag (current b)) tag) nil (wrong b :end-tag-too-early)) (close-to b tag) (clear-formats b)) (wrong b :unexpected-end-tag)))
      (:br (wrong b :unexpected-end-tag-treated-as) (setf (tk-attributes b) nil) (body-start b))
      (t (close-other b)))))
(defun in-text (b kind)
  (case kind
    (:over (wrong b :expected-named-closing-tag-but-got-eof) (pop-element b) (setf (b-mode b) (b-back b)) (in-mode b kind))
    (:end (let ((e (pop-element b))) (setf (b-mode b) (b-back b)) (if (and (eq (node-tag e) :script) (b-script b)) (funcall (b-script b) e))))))

(defun reset-table (b) (close-to b :table) (find-mode b))
(defun in-table (b kind)
  (flet ((other () (wrong b :unexpected-in-table) (setf (b-foster b) t) (in-body b kind) (setf (b-foster b) nil)))
    (case kind
      (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype)) (:over (in-body b kind))
      (:start
       (tag-case b
	 (:caption (table-context b) (push :mark (b-active b)) (insert-tag b) (setf (b-mode b) :caption)) (:colgroup (table-context b) (insert-tag b) (setf (b-mode b) :columns))
	 (:col (table-context b) (insert-plain b "colgroup") (setf (b-mode b) :columns) (in-mode b kind)) ((:tbody :tfoot :thead) (table-context b) (insert-tag b) (setf (b-mode b) :rows))
	 ((:td :th :tr) (table-context b) (insert-plain b "tbody") (setf (b-mode b) :rows) (in-mode b kind))
	 (:table (wrong b :unexpected-start-tag-implies-end-tag) (if (in-table-scope b :table) (progn (reset-table b) (in-mode b kind))))
	 ((:style :script :template) (in-head b kind))
	 (:input (if (hidden-p b) (progn (wrong b :unexpected-hidden-input-in-table) (insert-void b)) (other)))
	 (:form (wrong b :unexpected-form-in-table) (if (and (b-form b) (not (in-template-p b))) nil (let ((e (insert-tag b))) (if (in-template-p b) nil (setf (b-form b) e)) (pop-element b))))
	 (t (other))))
      (:end
       (tag-case b (:table (if (in-table-scope b :table) (reset-table b) (wrong b :unexpected-end-tag))) ((:body :caption :col :colgroup :html :tbody :td :tfoot :th :thead :tr) (wrong b :unexpected-end-tag))
	 (:template (in-head b kind)) (t (other))))
      (t (other)))))
(defun in-caption (b kind)
  (flet ((over () (if (in-table-scope b :caption) (progn (close-implied b) (if (eq (node-tag (current b)) :caption) nil (wrong b :expected-one-end-tag-but-got-another)) (close-to b :caption) (clear-formats b) (setf (b-mode b) :table) t) (progn (wrong b :unexpected-end-tag) nil))))
    (case kind
      (:start (tag-case b ((:caption :col :colgroup :tbody :td :tfoot :th :thead :tr) (if (over) (in-mode b kind))) (t (in-body b kind))))
      (:end (tag-case b (:caption (over)) (:table (if (over) (in-mode b kind))) ((:body :col :colgroup :html :tbody :td :tfoot :th :thead :tr) (wrong b :unexpected-end-tag)) (t (in-body b kind))))
      (t (in-body b kind)))))
(defun in-columns (b kind)
  (flet ((other () (if (eq (node-tag (current b)) :colgroup) (progn (pop-element b) (setf (b-mode b) :table) (again b kind)) (wrong b :unexpected-in-column-group))))
    (case kind
      (:blank (put-token b)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype)) (:over (in-body b kind))
      (:start (tag-case b (:html (in-body b kind)) (:col (insert-void b)) (:template (in-head b kind)) (t (other))))
      (:end (tag-case b (:colgroup (if (eq (node-tag (current b)) :colgroup) (progn (pop-element b) (setf (b-mode b) :table)) (wrong b :unexpected-end-tag))) (:col (wrong b :no-end-tag)) (:template (in-head b kind)) (t (other))))
      (t (other)))))
(defun in-rows (b kind)
  (flet ((over () (if (in-table-scope b :tbody :thead :tfoot) (progn (body-context b) (pop-element b) (setf (b-mode b) :table) (in-mode b kind)) (wrong b :unexpected-end-tag))))
    (case kind
      (:start
       (tag-case b
	 (:tr (body-context b) (insert-tag b) (setf (b-mode b) :row)) ((:th :td) (wrong b :unexpected-cell-in-table-body) (body-context b) (insert-plain b "tr") (setf (b-mode b) :row) (in-mode b kind))
	 ((:caption :col :colgroup :tbody :tfoot :thead) (over)) (t (in-table b kind))))
      (:end
       (tag-case b
	 ((:tbody :tfoot :thead) (if (in-table-scope b (name-key (tk-name b))) (progn (body-context b) (pop-element b) (setf (b-mode b) :table)) (wrong b :unexpected-end-tag-in-table-body)))
	 (:table (over)) ((:body :caption :col :colgroup :html :td :th :tr) (wrong b :unexpected-end-tag-in-table-body)) (t (in-table b kind))))
      (t (in-table b kind)))))
(defun in-row (b kind)
  (flet ((over () (if (in-table-scope b :tr) (progn (row-context b) (pop-element b) (setf (b-mode b) :rows) t) (progn (wrong b :unexpected-end-tag) nil))))
    (case kind
      (:start (tag-case b ((:th :td) (row-context b) (insert-tag b) (setf (b-mode b) :cell) (push :mark (b-active b))) ((:caption :col :colgroup :tbody :tfoot :thead :tr) (if (over) (in-mode b kind))) (t (in-table b kind))))
      (:end
       (tag-case b (:tr (over)) (:table (if (over) (in-mode b kind))) ((:tbody :tfoot :thead) (if (in-table-scope b (name-key (tk-name b))) (if (over) (in-mode b kind)) (wrong b :unexpected-end-tag)))
	 ((:body :caption :col :colgroup :html :td :th) (wrong b :unexpected-end-tag-in-table-row)) (t (in-table b kind))))
      (t (in-table b kind)))))
(defun close-cell (b)
  (close-implied b) (if (member (node-tag (current b)) '(:td :th)) nil (wrong b :unexpected-cell-end-tag)) (loop (if (or (= (b-depth b) 1) (member (node-tag (pop-element b)) '(:td :th))) (return))) (clear-formats b) (setf (b-mode b) :row))
(defun in-cell (b kind)
  (case kind
    (:start (tag-case b ((:caption :col :colgroup :tbody :td :tfoot :th :thead :tr) (if (in-table-scope b :td :th) (progn (close-cell b) (in-mode b kind)) (wrong b :unexpected-start-tag))) (t (in-body b kind))))
    (:end
     (let ((tag (name-key (tk-name b))))
       (case tag
	 ((:td :th) (if (in-table-scope b tag) (progn (close-implied b) (if (eq (node-tag (current b)) tag) nil (wrong b :unexpected-cell-end-tag)) (close-to b tag) (clear-formats b) (setf (b-mode b) :row)) (wrong b :unexpected-end-tag)))
	 ((:body :caption :col :colgroup :html) (wrong b :unexpected-end-tag)) ((:table :tbody :tfoot :thead :tr) (if (in-table-scope b tag) (progn (close-cell b) (in-mode b kind)) (wrong b :unexpected-end-tag)))
	 (t (in-body b kind)))))
    (t (in-body b kind))))
(defun in-template (b kind)
  (flet ((other-mode (mode) (setf (car (b-templates b)) mode (b-mode b) mode) (in-mode b kind)))
    (case kind
      (:start
       (tag-case b
	 ((:base :basefont :bgsound :link :meta :noframes :script :style :template :title) (in-head b kind)) ((:caption :colgroup :tbody :tfoot :thead) (other-mode :table)) (:col (other-mode :columns))
	 (:tr (other-mode :rows)) ((:td :th) (other-mode :row)) (t (other-mode :body))))
      (:end (tag-case b (:template (in-head b kind)) (t (wrong b :unexpected-end-tag))))
      (:over (if (null (some-open b :template)) (setf (b-over b) t) (progn (wrong b :expected-closing-tag-but-got-eof) (close-to b :template) (clear-formats b) (pop (b-templates b)) (find-mode b) (in-mode b kind))))
      (t (in-body b kind)))))
(defun after-body (b kind)
  (flet ((other () (wrong b :unexpected-after-body) (setf (b-mode b) :body) (again b kind)))
    (case kind
      (:blank (in-body b kind)) (:comment (put-comment b (svref (b-stack b) 0))) (:doctype (wrong b :unexpected-doctype)) (:over (setf (b-over b) t))
      (:start (tag-case b (:html (in-body b kind)) (t (other)))) (:end (tag-case b (:html (if (b-context b) (wrong b :unexpected-end-tag-after-body-innerhtml) (setf (b-mode b) :after-all))) (t (other)))) (t (other)))))
(defun in-frames (b kind)
  (case kind
    (:blank (put-token b)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype)) (:over (if (= (b-depth b) 1) nil (wrong b :eof-in-frameset)) (setf (b-over b) t))
    (:start (tag-case b (:html (in-body b kind)) (:frameset (insert-tag b)) (:frame (insert-void b)) (:noframes (in-head b kind)) (t (wrong b :unexpected-start-tag-in-frameset))))
    (:end (tag-case b (:frameset (if (= (b-depth b) 1) (wrong b :unexpected-frameset-in-frameset-innerhtml) (progn (pop-element b) (if (and (null (b-context b)) (not (eq (node-tag (current b)) :frameset))) (setf (b-mode b) :after-frames)))))
	    (t (wrong b :unexpected-end-tag-in-frameset))))
    (t (wrong b :unexpected-char-in-frameset))))
(defun after-frames (b kind)
  (case kind
    (:blank (put-token b)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype)) (:over (setf (b-over b) t))
    (:start (tag-case b (:html (in-body b kind)) (:noframes (in-head b kind)) (t (wrong b :unexpected-start-tag-after-frameset)))) (:end (tag-case b (:html (setf (b-mode b) :after-all-frames)) (t (wrong b :unexpected-end-tag-after-frameset))))
    (t (wrong b :unexpected-char-after-frameset))))
(defun after-all (b kind)
  (flet ((other () (wrong b :expected-eof-but-got-another) (setf (b-mode b) :body) (again b kind)))
    (case kind (:comment (put-comment b (b-document b))) (:doctype (in-body b kind)) (:blank (in-body b kind)) (:over (setf (b-over b) t)) (:start (tag-case b (:html (in-body b kind)) (t (other)))) (t (other)))))
(defun after-all-frames (b kind)
  (case kind
    (:comment (put-comment b (b-document b))) ((:doctype :blank) (in-body b kind)) (:over (setf (b-over b) t)) (:start (tag-case b (:html (in-body b kind)) (:noframes (in-head b kind)) (t (wrong b :expected-eof-but-got-start-tag))))
    (t (wrong b :expected-eof-but-got-another))))

;;; ---- inside SVG and MathML
(defun has-any (attributes &rest keys) (do ((l attributes (cddr l))) ((null l) nil) (if (member (name-key (car l)) keys) (return t))))
(defun in-foreign (b kind)
  (flet ((leave ()				;a tag that can only be HTML's ends it all
	   (wrong b :unexpected-html-element-in-foreign-content)
	   (loop (let ((e (current b))) (if (or (eq (node-space e) :html) (bits-p (node-bits e) +math-text+ +html-inside+)) (return) (pop-element b)))) (in-mode b kind)))
    (case kind
      (:null (wrong b :unexpected-null-character) (put-characters b (string +unknown+) 0 1)) (:comment (put-comment b)) (:doctype (wrong b :unexpected-doctype))
      (:start
       (let ((name (tk-name b)))
	 (if (or (bits-p (name-bits name) +breaks-out+) (and (eq (name-key name) :font) (has-any (tk-attributes b) :color :face :size))) (leave)
	   (let ((e (insert-foreign b (node-space (adjusted b))))) (if (tk-closed b) (progn (setf (tk-closed b) nil) (pop-element b) (if (and (b-script b) (eq (name-key (node-name e)) :script) (eq (node-space e) :svg)) (funcall (b-script b) e))))))))
      (:end
       (if (member (name-key (tk-name b)) '(:br :p)) (leave)
	 (let ((s (b-stack b)) (text (name-text (tk-name b))) (i (1- (b-depth b)))) (declare (fixnum i))
	   (if (string-equal (element-name (svref s i)) text) nil (wrong b :unexpected-end-tag))
	   (loop
	     (if (= i 0) (return))
	     (let ((e (svref s i)))
	       (if (string-equal (element-name e) text) (progn (loop (if (eq (pop-element b) e) (return))) (if (and (b-script b) (eq (name-key (node-name e)) :script) (eq (node-space e) :svg)) (funcall (b-script b) e)) (return))))
	     (decf i)
	     (if (eq (node-space (svref s i)) :html) (return (in-mode b kind))))))))))

;;; ---- from outside
(defun chosen-option (select)			;the last one that says so, or the first that can be
  (let ((first nil) (said nil))
    (do-nodes (n select (or said first)) (if (and (element-p n) (eq (node-tag n) :option)) (progn (if (attribute n "selected") (setq said n)) (if (or first (disabled-p n)) nil (setq first n)))))))
(defun show-chosen (select)			;its <selectedcontent> has what the chosen option has
  (let ((place (do-nodes (n select nil) (if (and (element-p n) (eq (node-tag n) :selectedcontent)) (return n)))) (o (if (attribute select "multiple") nil (chosen-option select))))
    (if (and place o) (progn (do-children (c place) (remove-node c)) (do-children (c o) (link-node (copy-node c t) place nil))))))
(defun run-reader (b)
  (loop (if (b-over b) (return)) (let ((kind (next-token b))) (if (null kind) (return)) (take-token b kind) (if (eq kind :over) (progn (setf (b-over b) t) (return)))))
  (if (b-over b) (progn (flush-text b) (if (b-shown b) (do-nodes (n (b-document b)) (if (and (element-p n) (eq (node-tag n) :select)) (show-chosen n)))))) b)
(defun make-reader (&key scripting errors script came made encoding)
  "A reader for a page that comes in pieces: FEED it, then FINISH. READER-DOCUMENT is the tree as far as it has come. ERRORS: whether to note what's broken. SCRIPTING: whether scripts run, so that <noscript> is only text; SCRIPT is called with each script element when it's complete, CAME with each <iframe>, <frame>, <object>, <img>, <link> and element of a page's own kind when it's in the tree, MADE with the last before they're in it."
  (let ((d (new-document :encoding encoding))) (make-builder :document d :names (document-names d) :noting errors :scripting scripting :script script :came came :made made)))
(defun reader-document (reader) (b-document reader))
(defun reader-errors (reader) (nreverse (mapcar #'(lambda (e) (cons (car e) (cdr e))) (tk-errors reader))))	;((what . place) ...), the place counted in characters
(defun feed (reader text &optional (from 0) (to (length text)))
  "More of the page. As much as can be read of it is in the tree afterwards."
  (add-text reader (coerce text 'simple-string) from to)
  (if (< (- (tk-end reader) (tk-at reader)) (tk-wanted reader)) nil	;a token that's very long isn't begun again for every piece, but when there's twice as much
    (progn (run-reader reader) (setf (tk-wanted reader) (let ((left (- (tk-end reader) (tk-at reader)))) (if (> left 1000) (* 2 left) 0)))))
  (reader-document reader))
(defun finish (reader) "That was all. Gives the document." (setf (tk-final reader) t) (run-reader reader) (reader-document reader))
(defun read-html (source &key encoding scripting)
  "The document that SOURCE is, a text or octets. ENCODING: the name of the one that the server gave, if it gave one. Whatever is broken is repaired as every browser does; there's never an error."
  (multiple-value-bind (text name) (if (stringp source) (values source nil) (decode source encoding))
    (let ((r (make-reader :scripting scripting :encoding name))) (feed-all r text))))
(defun feed-all (r text) (setf (tk-final r) t) (add-text r (coerce text 'simple-string)) (run-reader r) (reader-document r))
(defun read-html-part (source context &key scripting document)
  "A fragment with what SOURCE is inside of CONTEXT: an element, or its name, such as \"div\" or \"tr\"."
  (let* ((e (if (stringp context) (make-element context) context)) (d (or document (node-document e))) (new (new-document :mode (if d (document-mode d) :standard)))
	 (b (make-builder :document new :names (if d (document-names d) (document-names new)) :scripting scripting :context e :fixed t)))
    (part-reader b source)))
(defun part-reader (b source)
  (let* ((e (b-context b)) (root (element-of (know-name "html") :html nil)) (part (new-fragment)) (html (eq (node-space e) :html)))
    (link-node root (b-document b) nil) (push-element b root)
    (if html (case (node-tag e) ((:title :textarea) (setf (tk-state b) :references)) ((:style :xmp :iframe :noembed :noframes) (setf (tk-state b) :raw)) (:script (setf (tk-state b) :script)) (:plaintext (setf (tk-state b) :plain)) (:noscript (if (b-scripting b) (setf (tk-state b) :raw)))
	       (:template (push :template (b-templates b)))))
    (setf (tk-foreign b) (not html)) (find-mode b)
    (do ((p e (node-parent p))) ((null p)) (if (and (element-p p) (eq (node-tag p) :form)) (progn (setf (b-form b) p) (return))))
    (feed-all b source) (do-children (c root) (link-node (remove-node c) part nil)) part))

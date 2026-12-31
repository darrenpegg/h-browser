;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; Which rules hold for an element, which of them wins, and what its style comes to. Written from CSS Cascade 5 and CSS Variables (W3C's drafts). Ours.
;;; Rules are found by what the last part of their selector asks for: an ID, a class, a name. So an element is only tried with those that could be its.
;;; Elements with the same parent's style and the same rules have the very same style, not just an equal one: a page of ten thousand elements has a few hundred styles.
(in-package "WEB-STYLE")

(defstruct (styler (:copier nil) (:constructor new-styler))
  document wide high dark quirks (ids (make-hash-table :test 'equal)) (classes (make-hash-table :test 'equal)) (names (make-hash-table :test 'equal)) (others nil)	;name -> rules
  (class-sets (make-hash-table :test 'equal))	;a class attribute's text -> the rules of all its classes, and their keys
  (keys (make-hash-table :test 'equal)) (around (make-array 4096 :initial-element 0))	;how many elements around the one that's looked at have each key: a class, an ID or a name. Two may share a key, so it only tells what surely isn't there
  (many 0) (made 0) fonts root-size root-line sheets-in (inner nil) (hosts nil) (slots nil) (watch 0) (answers nil) (tops nil) (declared (vector)) (effects (make-hash-table :test 'equal)))	;EFFECTS: what the rules ask for, as in COMPOUND-MET -> whose style may be another if that changes; see EFFECT. TOPS: the root's styles, as STYLE-CACHE has those of others. ANSWERS: of those that ask where an element stands, or what's in it, and aren't the last of the selector: see *ANSWERS* where selectors are. WATCH: whose, for those that ask it of what an element is in: they're never known to be as before. DECLARED: *DECLARED* for its styles, since other pages are styled at the same time. SHEETS-IN: a function that gives a shadow root's sheets. INNER: ((sheets . styler) ..) for those. HOSTS, SLOTS: the rules for :host and ::slotted()

;;;; The rules of all sheets, in the order they win by
(defun flat-rules (styler sheets)
  "All rules that hold for the window now, each with its level: later layers over earlier ones, what's in none over all of them, and authors' over the browser's."
  (let ((out nil) (order 0) (tops nil))
    ;; a layer: (name rules-so-far . layers in it)
    (labels ((layer-in (top name) (let ((l top)) (dolist (n (split-name name) l) (setq l (or (find n (cddr l) :key #'car :test #'equal) (let ((new (list n nil))) (setf (cddr l) (append (cddr l) (list new))) new))))))
	     (walk (items layer)
	       (dolist (x items)
		 (if (style-rule-p x) (progn (setf (style-rule-order x) (incf order)) (push x (second layer)))
		   (ecase (car x) (:media (if (media-holds (second x)) (walk (cddr x) layer))) (:layer (walk (cddr x) (layer-in layer (second x)))) (:layers (dolist (n (cdr x)) (if n (layer-in layer n))))
		     (:import (destructuring-bind (sheet name query) (cdr x) (if (media-holds query) (progn (dolist (f (sheet-fonts sheet)) (push f (styler-fonts styler))) (walk (sheet-items sheet) (if name (layer-in layer name) layer)))))) (:font (push (second x) (styler-fonts styler))))))))
      (dolist (origin '(:browser :user :author))
	(let ((top (list nil nil))) (push (cons origin top) tops) (dolist (s sheets) (if (eq (sheet-origin s) origin) (progn (dolist (f (sheet-fonts s)) (push f (styler-fonts styler))) (walk (sheet-items s) top))))))
      (dolist (x (nreverse tops))
	(let ((base (ecase (car x) (:browser 0) (:user 10000) (:author 20000))) (n 0))
	  (labels ((number (layer) (dolist (l (cddr layer)) (number l)) (incf n) (dolist (r (second layer)) (setf (style-rule-level r) (+ base (min n 4000)) (style-rule-turned r) (- (- 30000 base) (min n 4000))) (push r out)))) (number (cdr x)))))
      out)))
(defun split-name (name) (if (stringp name) (let ((l nil) (a 0)) (loop (let ((e (position #\. name :start a))) (push (subseq name a e) l) (if e (setq a (1+ e)) (return (nreverse l)))))) (list name)))
(defun make-styler (document sheets &key (wide 1000) (high 800) dark (sheets-in #'(lambda (root) (sheets-of root #'(lambda (a) (declare (ignore a)) nil) ""))))
  "What's needed to style a DOCUMENT's elements by SHEETS, in a window of WIDE by HIGH pixels. The browser's own sheet is put before them."
  (let* ((*view-wide* (float wide 1.0f0)) (*view-high* (float high 1.0f0)) (*dark* dark) (quirks (and document (quirky (root-or document)))) (s (new-styler :document document :wide (float wide 1.0f0) :high (float high 1.0f0) :dark dark :quirks quirks :sheets-in sheets-in :root-size 16.0 :root-line 19.2)))
    (dolist (r (flat-rules s (cons (browser-sheet) (if quirks (cons (quirks-sheet) sheets) sheets))))
      (note-effects s (selector-compounds (style-rule-selector r)))
      (let ((c (car (selector-compounds (style-rule-selector r)))))
	(if (or (compound-host c) (eq (compound-part c) :slotted)) (let ((r (cons r (selector-compounds (style-rule-selector r))))) (if (compound-host c) (push r (styler-hosts s)) (push r (styler-slots s)))))
	(if (and (not (compound-host c)) (member (compound-part c) '(nil :before :after :marker :first-letter :first-line)))
	  (let ((r (list* r (keys-around (selector-compounds (style-rule-selector r)) quirks) (selector-compounds (style-rule-selector r)))))
	    (incf (styler-many s))
	    (cond ((compound-ids c) (push r (gethash (folded (car (compound-ids c)) quirks) (styler-ids s)))) ((compound-classes c) (push r (gethash (folded (car (last (compound-classes c))) quirks) (styler-classes s)))) ((compound-name c) (push r (gethash (compound-any-case c) (styler-names s)))) (t (push r (styler-others s))))))))
    s))
(defun rules-from (l test) (sort (loop for r in l if (funcall test (cdr r)) collect (car r)) #'before-p))
(defun host-rules (styler e) (let ((*quirks* nil) (*host* e)) (rules-from (styler-hosts styler) #'(lambda (l) (fits-all e l)))))	;what a shadow root's own sheets say of the element it's in
(defun slot-rules (styler host slot e)	;and of E, that's shown in SLOT
  (let ((*quirks* nil)) (rules-from (styler-slots styler) #'(lambda (l) (and (let ((*host* nil)) (web-document::matches-any e (compound-slotted (car l)))) (let ((*host* host)) (fits-all slot l)))))))
(defun inner-styler (outer top root)
  (let* ((sheets (funcall (styler-sheets-in top) root)) (old (find-if #'(lambda (x) (same-list (car x) sheets)) (styler-inner top))) (s (if old (cdr old) (make-styler nil sheets :wide (styler-wide top) :high (styler-high top) :dark (styler-dark top)))))
    (if old nil (push (cons sheets s) (styler-inner top))) (setf (styler-root-size s) (styler-root-size outer) (styler-root-line s) (styler-root-line outer)) s))
(defun with-more (matched more) (if more (let ((k (or (position-if #'(lambda (r) (>= (style-rule-level r) 20000)) matched) (length matched)))) (append (subseq matched 0 k) more (nthcdr k matched))) matched))	;after the browser's, before the page's
(defun root-or (document) (or (root-element document) (make-element "html")))
(defun folded (s quirks) (if quirks (string-downcase s) s))

;;;; Matching
(defun key-of (kind text) (logand 4095 (+ (sxhash text) (ecase kind (:name 0) (:class 1) (:id 2)))))
(defun keys-around (l quirks)			;what must be around an element for the compounds L, last first
  (let ((keys nil))
    (loop (let ((link (compound-link (car l)))) (pop l) (if (null l) (return keys))
	    (if (member link '(:inside :child)) (let ((c (car l))) (dolist (x (compound-ids c)) (push (key-of :id (folded x quirks)) keys)) (dolist (x (compound-classes c)) (push (key-of :class (folded x quirks)) keys)) (if (compound-any-case c) (push (key-of :name (compound-any-case c)) keys))))))))
(defun keys-of (styler e)
  (let* ((quirks (styler-quirks styler)) (l (cdr (class-rules styler (or (attribute e "class") "")))) (id (attribute e "id")) (name (element-name e)))
    (cons (or (gethash name (styler-keys styler)) (setf (gethash name (styler-keys styler)) (key-of :name (string-downcase name)))) (if id (cons (key-of :id (folded id quirks)) l) l))))
(defun enter-element (styler keys by) (let ((v (styler-around styler))) (dolist (k keys) (incf (svref v k) by))))
(defun words-in (s) (let ((l nil) (a nil) (n (length s))) (dotimes (i (1+ n) (nreverse l)) (let ((c (if (< i n) (char s i) #\Space))) (if (or (blank-p c) (eql c #\Return) (eql c #\Page)) (if a (progn (push (subseq s a i) l) (setq a nil))) (if (null a) (setq a i)))))))
(defun class-rules (styler text)
  (multiple-value-bind (v some) (gethash text (styler-class-sets styler))
    (if some v (let ((l nil) (keys nil)) (dolist (w (remove-duplicates (words-in text) :test #'string=)) (let ((w (folded w (styler-quirks styler)))) (push (key-of :class w) keys) (setq l (append (gethash w (styler-classes styler)) l)))) (setf (gethash text (styler-class-sets styler)) (cons l keys))))))
(declaim (inline before-p))
(defun before-p (a b) (let ((x (style-rule-level a)) (y (style-rule-level b))) (declare (fixnum x y)) (or (< x y) (and (= x y) (let ((x (style-rule-weight a)) (y (style-rule-weight b))) (declare (fixnum x y)) (or (< x y) (and (= x y) (< (style-rule-order a) (style-rule-order b)))))))))
(defun matched-rules (styler e &optional walking)	;in the order they win by, the last one most. WALKING: what's around E has been entered
  (let ((got nil) (*quirks* (styler-quirks styler)) (around (styler-around styler)))
    (declare (type simple-vector around))
    (flet ((try (l) (dolist (r l) (if (and (or (not walking) (dolist (k (cadr r) t) (if (eql 0 (svref around k)) (return nil)))) (fits-all e (cddr r))) (let ((r (car r))) (if (or (null got) (before-p (car got) r)) (push r got) (do ((p got (cdr p))) ((or (null (cdr p)) (before-p (cadr p) r)) (setf (cdr p) (cons r (cdr p)))))))))))
      (try (styler-others styler)) (try (gethash (string-downcase (element-name e)) (styler-names styler)))
      (let ((c (attribute e "class"))) (if c (try (car (class-rules styler c))))) (let ((id (attribute e "id"))) (if id (try (gethash (folded id (styler-quirks styler)) (styler-ids styler))))))
    (nreverse got)))

;;;; Variables: a table for what an element has of its own, and then its parent's
(defstruct (names (:copier nil)) (table (make-hash-table :test 'equal)) outer)
(defun variable-value (names name) (loop (if (null names) (return (values nil nil))) (multiple-value-bind (v some) (gethash name (names-table names)) (if some (return (if (eq v :none) (values nil nil) (values v t))))) (setq names (names-outer names))))
(defvar *busy* nil) (defvar *spent* 0)
(defconstant +most-parts+ 20000)		;what variables in variables may grow to, for one element
(defun filled-in (l names)			;L with values for its var()s; :WRONG if one's missing
  (let ((out nil))
    (dolist (p l (nreverse out))
      (if (> (incf *spent*) +most-parts+) (return :wrong))
      (cond ((not (member (part-kind p) '(:function :paren :bracket :brace))) (push p out))
	    ((and (eq (part-kind p) :function) (member (part-word p) '(:var :env)))
	     (let* ((c (part-content p)) (k (position-if #'(lambda (p) (mark-p p #\,)) c)) (name (part-text (car (or (trimmed (subseq c 0 (or k (length c)))) '(nil . nil)))))
		    (v (if (and name (eq (part-word p) :var)) (multiple-value-bind (v some) (own-value name names) (if some v :wrong)) :wrong)) (v (if (eq v :wrong) (if k (filled-in (nthcdr (1+ k) c) names) :wrong) v)))
	       (if (eq v :wrong) (return :wrong)) (dolist (x (trimmed v)) (push x out))))
	    ((uses-variables-p (part-content p)) (let ((v (filled-in (part-content p) names))) (if (eq v :wrong) (return :wrong)) (let ((q (new-part (part-kind p) (part-text p) (part-number p) (part-word p) (part-from p) (part-to p)))) (setf (part-content q) v) (push q out))))
	    (t (push p out))))))
(defun own-value (name names)			;the value of a variable; one that's defined by itself is none
  (multiple-value-bind (v some) (variable-value names name)
    (cond ((not some) (values nil nil)) ((and (consp v) (eq (car v) :raw)) (if (member name *busy* :test #'string=) (values nil nil) (let ((x (let ((*busy* (cons name *busy*))) (filled-in (cdr v) names)))) (setf (gethash name (names-table names)) (if (eq x :wrong) :none x)) (if (eq x :wrong) (values nil nil) (values x t))))) (t (values v t)))))

;;;; One element's style
(defvar *declared*) (defvar *touched*)	;the value that wins, by place, while a style's made
(defvar *pendings* nil)
(defvar *initial* nil)
(defun initial-values () (or *initial* (let ((v (make-array *many*))) (dotimes (i *many*) (setf (svref v i) (property-initial (svref *by-index* i)))) (setq *initial* v))))
(defun declare-values (l right-to-left names matched)
  (dolist (x l)
    (let ((place (car x)) (v (cdr x)))
      (cond ((stringp place) (setf (gethash place (names-table names)) (let ((w (wide-word (no-spaces v)))) (cond ((eq w :initial) :none) (w (multiple-value-bind (v some) (variable-value (names-outer names) place) (if some v :none))) ((uses-variables-p v) (cons :raw v)) (t v)))))
	    (t (let ((i (if (integerp place) place (if right-to-left (cdr (property-sides place)) (car (property-sides place))))))
		 (cond ((eq v :revert-layer)) (t (if (null (svref *declared* i)) (push i *touched*)) (setf (svref *declared* i) (if (eq v :revert) (or (browser-value i matched right-to-left) :unset) v))))))))))
(defun browser-value (i matched right-to-left)	;what the browser's own sheet has for it
  (let ((found nil)) (dolist (r matched found) (if (< (style-rule-level r) 10000) (dolist (x (style-rule-normal r)) (if (eql i (let ((p (car x))) (cond ((property-p p) (if right-to-left (cdr (property-sides p)) (car (property-sides p)))) (t p)))) (setq found (cdr x))))))))
(defun pending-value (v i names)		;what a value with variables means here; :UNSET if nothing
  (let ((l (cdr (or (assoc v *pendings* :test #'eq) (car (push (cons v (let ((parts (filled-in (pending-values v) names))) (if (eq parts :wrong) nil (values-for (pending-property v) parts)))) *pendings*))))) (p (svref *by-index* i)))
    (let ((x (or (assoc i l :test #'eql) (find-if #'(lambda (x) (and (property-p (car x)) (or (eql i (car (property-sides (car x)))) (eql i (cdr (property-sides (car x))))))) l)))) (declare (ignorable p)) (if x (cdr x) :unset))))
(defun size-of (v parent-size) (cond ((eq v :smaller) (/ parent-size 1.2)) ((eq v :larger) (* parent-size 1.2)) ((symbolp v) (or (cdr (assoc v *sizes*)) 16.0)) ((realp v) v) (t (let ((c (computed-length v))) (max 0 (float (resolve c parent-size) 1.0f0))))))
(defun weight-of (v parent) (case v (:bolder (cond ((< parent 350) 400) ((< parent 550) 700) (t (max parent 900)))) (:lighter (cond ((< parent 550) 100) ((< parent 750) 400) (t 700))) (t v)))
(defun line-of (v size) (cond ((eq v :normal) (* size 1.2)) ((and (consp v) (eq (car v) :times)) (* size (cdr v))) (t v)))	;for the units lh, and percentages of vertical-align
(defun make-the-style (styler matched hints inline parent part)	;PART: NIL, :BEFORE, :AFTER or :MARKER
  (let* ((n *many*) (above (if parent (style-values parent) (initial-values))) (first (initial-values)) (values (make-array n)) (names (style-variables-of parent)) (rtl (eq (svref above (place-named "direction")) :rtl)) (*pendings* nil) (*spent* 0) (*touched* nil) (*declared* (if (= (length (styler-declared styler)) n) (styler-declared styler) (setf (styler-declared styler) (make-array n :initial-element nil)))) (keyed (if parent (style-keyed parent) t)))
    (let ((rules (remove-if-not #'(lambda (r) (or (eq (style-rule-part r) part) (and (null part) (eq (style-rule-part r) :slotted)))) matched)) (inline-normal nil) (inline-important nil))
      (if (and inline (null part)) (multiple-value-setq (inline-normal inline-important) (read-settings (parse-declarations inline))))
      (if (or (some #'style-rule-customs rules) (some #'(lambda (x) (stringp (car x))) inline-normal) (some #'(lambda (x) (stringp (car x))) inline-important)) (setq names (make-names :outer names)))
      (flet ((turn (l) (let ((x (assoc (place-named "direction") l :test #'eql))) (case (cdr x) (:rtl (setq rtl t)) (:ltr (setq rtl nil))))))
	(dolist (r rules) (if (style-rule-turns r) (turn (style-rule-normal r)))) (turn hints) (turn inline-normal))
      (let ((hinted (null hints)))
	(dolist (r rules) (if (and (not hinted) (>= (style-rule-level r) 20000)) (progn (setq hinted t) (declare-values hints rtl names rules))) (declare-values (style-rule-normal r) rtl names rules))
	(if (not hinted) (declare-values hints rtl names rules)))
      (declare-values inline-normal rtl names rules)
      (let ((l (remove-if-not #'style-rule-important rules)))
	(if l (dolist (r (stable-sort l #'< :key #'style-rule-turned)) (if (> (style-rule-turned r) 20000) (progn (declare-values inline-important rtl names rules) (setq inline-important nil))) (declare-values (style-rule-important r) rtl names rules)))
	(declare-values inline-important rtl names rules)))
    (macrolet ((place (name) (place-named name)))
      (let* ((up (if parent (svref above (place "font-size")) 16.0)) (*em* up) (*line* (line-of (svref above (place "line-height")) up)) (*root-em* (styler-root-size styler)) (*root-line* (styler-root-line styler)) (*view-wide* (styler-wide styler)) (*view-high* (styler-high styler)) (*own-color* 255))
	(dotimes (i n)
	  (let* ((p (svref *by-index* i)) (v (svref *declared* i)) (v (if (pending-p v) (pending-value v i names) v)) (inherited (property-inherited p)))
	    (if (or (null v) (eq v :unset) (eq v :revert)) (setq v (if inherited :inherit :initial)))
	    (setf (svref values i)
		  (cond
		    ((and (eq v :inherit) parent) (if (and (= i (place "font-size")) (style-keyed parent) (not (eq (null (one-width-p values)) (null (one-width-p above))))) (if (one-width-p values) (* up 0.8125) (/ up 0.8125)) (svref above i)))
		    ((member v '(:inherit :initial)) (if (= i (place "font-size")) (setq keyed t)) (let ((x (svref first i))) (if (and (eq x :current) (/= i (place "color"))) *own-color* x)))
		    ((= i (place "font-size")) (setq keyed (and (symbolp v) (not (member v '(:smaller :larger))) t)) (let ((s (size-of v up))) (if (and keyed (one-width-p values)) (* s 0.8125) s)))
		    ((= i (place "font-weight")) (weight-of v (svref above i)))
		    ((= i (place "line-height")) (cond ((or (eq v :normal) (eq (car v) :times)) v) (t (let ((c (computed-length v))) (if (realp c) c (resolve c *em*))))))
		    ((= i (place "color")) (if (eq v :current) (svref above i) (color-number v)))
		    ((property-computer p) (funcall (property-computer p) v)) (t v)))
	    (cond ((= i (place "font-size")) (setq *em* (svref values i))) ((= i (place "line-height")) (setq *line* (line-of (svref values i) *em*))) ((= i (place "color")) (setq *own-color* (svref values i))))))
	(dolist (i *touched*) (setf (svref *declared* i) nil))))
    (incf (styler-made styler))
    (make-style :inline (prog1 (and (member (svref values (place-named "display")) '(:inline :inline-block :inline-flex :inline-grid :inline-table)) t) (adjust values above parent)) :values values :variables names :parent parent :keyed keyed)))
(defun style-variables-of (parent) (if parent (style-variables parent) nil))
(defun one-width-p (values) (equal (svref values (place-named "font-family")) '(:monospace)))	;a page's plain text is a little smaller in letters of one width, in all browsers

;;; for a layer above: a style for a box that no element has, with what's inherited from STYLE and nothing else
(defun bare-style (style &optional (display :block)) (let* ((above (style-values style)) (first (initial-values)) (v (make-array *many*))) (dotimes (i *many*) (setf (svref v i) (if (property-inherited (svref *by-index* i)) (svref above i) (let ((x (svref first i))) (if (eq x :current) (svref above (place-named "color")) x))))) (setf (svref v (place-named "display")) display) (adjust v above nil) (make-style :values v :variables (style-variables style) :parent style)))
(defun as-block (d) (case d (:inline-table :table) (:inline-flex :flex) (:inline-grid :grid) ((:inline :inline-block :table-row-group :table-header-group :table-footer-group :table-row :table-cell :table-column-group :table-column :table-caption :ruby :ruby-text) :block) (t d)))
(defun adjust (values above parent)		;what one value means for another
  (macrolet ((v (name) `(svref values ,(place-named name))) (up (name) `(svref above ,(place-named name))))
    (if (or (member (v "position") '(:absolute :fixed)) (member (up "display") '(:flex :inline-flex :grid :inline-grid))) (setf (v "float") :none))
    (if (or (null parent) (not (eq (v "float") :none)) (member (v "position") '(:absolute :fixed)) (member (up "display") '(:flex :inline-flex :grid :inline-grid))) (setf (v "display") (as-block (v "display"))))
    (macrolet ((edges (&rest l) `(progn ,@(mapcar #'(lambda (s) `(if (member (v ,(concatenate 'string "border-" s "-style")) '(:none :hidden)) (setf (v ,(concatenate 'string "border-" s "-width")) 0))) l)))) (edges "top" "right" "bottom" "left"))
    (if (eq (v "outline-style") :none) (setf (v "outline-width") 0)) (if (eq (v "column-rule-style") :none) (setf (v "column-rule-width") 0))
    (let ((x (v "overflow-x")) (y (v "overflow-y"))) (if (not (eq (null (member x '(:visible :clip))) (null (member y '(:visible :clip))))) (progn (if (member x '(:visible :clip)) (setf (v "overflow-x") (if (eq x :clip) :hidden :auto))) (if (member y '(:visible :clip)) (setf (v "overflow-y") (if (eq y :clip) :hidden :auto))))))
    (if (eq (v "text-align") :match-parent) (setf (v "text-align") (let ((a (up "text-align"))) (case a (:start (if (eq (up "direction") :rtl) :right :left)) (:end (if (eq (up "direction") :rtl) :left :right)) (t a)))))))

(defun same-list (a b) (loop (cond ((null a) (return (null b))) ((null b) (return nil)) ((not (eq (pop a) (pop b))) (return nil)))))
(defun style-element (styler e parent &optional walking more)
  "The style of the element E, whose parent has the style PARENT."
  (let* ((matched (with-more (matched-rules styler e walking) more)) (hints (hints-of e)) (inline (attribute e "style")) (key (if parent (style-cache parent) (styler-tops styler))))
    (or (dolist (c key nil) (if (and (same-list (car c) matched) (equal (cadr c) hints) (equal (caddr c) inline)) (return (cdddr c))))
	(let ((s (make-the-style styler matched hints inline parent nil)))
	  (if (null parent) (setf (styler-root-size styler) (float (style-value s "font-size") 1.0f0) (styler-root-line styler) (float (line-of (style-value s "line-height") (style-value s "font-size")) 1.0f0)))
	  (flet ((part (which) (if (some #'(lambda (r) (eq (style-rule-part r) which)) matched) (let ((p (make-the-style styler matched nil nil s which))) (if (and (member which '(:before :after)) (member (style-value p "content") '(:normal :none))) nil p)) nil)))
	    (setf (style-before s) (part :before) (style-after s) (part :after) (style-marker s) (part :marker) (style-first-letter s) (part :first-letter) (style-first-line s) (part :first-line)))
	  (if parent (progn (if (nthcdr 200 (style-cache parent)) (setf (style-cache parent) nil)) (push (list* matched hints inline s) (style-cache parent))) (setf (styler-tops styler) (list (list* matched hints inline s))))
	  s))))
(defun element-style (e) "The style that STYLE-DOCUMENT gave an element, or NIL: it, or one around it, isn't shown." (element-note e))
(defun style-document (styler)
  "Give each element of the document its style: ELEMENT-STYLE then tells it. What's in an element that isn't shown gets none."
  (let ((*dark* (styler-dark styler)) (top (root-element (styler-document styler))) (web-document::*answers* (setf (styler-answers styler) (make-hash-table :test 'eq)))) (if top (style-tree styler top nil)) styler))
(defvar *other* nil)				;whether STYLE-TREE has given an element another style than it had
(defun style-tree (styler top parent)		;TOP, and all that's in it
    (labels ((walk (e parent stylers more)	;STYLERS: (styler . host) of the shadow root that E is in, then of the one its host is in, and so on to the document's
	       (let* ((styler (car (car stylers))) (root (element-shadow e)) (inner (if root (inner-styler styler (car (car (last stylers))) root) nil)) (more (if inner (append (host-rules inner e) more) more))
		      (s (let ((*host* (cdr (car stylers)))) (style-element styler e parent t more))) (keys (keys-of styler e)))
		 (if (eq s (element-note e)) nil (setf *other* t (element-note e) s)) (enter-element styler keys 1)
		 (cond ((eq (style-value s "display") :none) (clear-in e))
		       (root (do-children (c e) (if (element-p c) (clear c))) (do-children (c root) (if (element-p c) (walk c s (cons (cons inner e) stylers) nil))))
		       ((and (eq (element-tag e) :slot) (cdr stylers) (slotted e)) (do-children (c e) (if (element-p c) (clear c))) (dolist (c (slotted e)) (if (element-p c) (walk c s (cdr stylers) (slot-rules styler (cdr (car stylers)) e c)))))
		       (t (do-children (c e) (if (element-p c) (walk c s stylers nil)))))
		 (enter-element styler keys -1)))
	     (clear-in (e) (do-children (c e) (if (element-p c) (clear c))) (if (element-shadow e) (do-children (c (element-shadow e)) (if (element-p c) (clear c)))))
	     (clear (e) (setf (element-note e) nil) (clear-in e)))
      (walk top parent (list (cons styler nil)) nil)))
;;; What a change of one element does to the others. Without this each class that a script gives would have the whole page styled anew
(defconstant +own+ 1) (defconstant +below+ 2) (defconstant +beside+ 4) (defconstant +around+ 8) (defconstant +any+ 16) (defconstant +among+ 32)	;whose style may be another: its own; that of what's in it, too; also of what's beside it, and in that; of those that it's in, because of :HAS; of who knows whom; of what's in its parent with it, since one came or went there
(defun note-effects (styler l)			;L: the compounds of a rule, the last one first
  (let ((how +own+) (all (styler-effects styler)))
    (loop
      (if (null l) (return))
      (let* ((c (car l)) (watch (member (compound-link c) '(:next :later))))
	(dolist (m (compound-met c))
	  (let* ((said (and (consp m) (member (car m) '(:any :around :below)) (car m))) (what (if said (cdr m) m)) (how (cond ((or (eq said :any) (compound-host c)) +any+) ((eq said :around) +around+) (said (logior how +below+)) (t how))))
	    (if (consp what) (push (cons how (cddr what)) (gethash (cadr what) all)) (setf (gethash what all) (logior how (gethash what all 0))))
	    (if (and (stringp what) (char= (char what 0) #\:)) (if said (if (eq said :below) (setf (styler-watch styler) (logior how (styler-watch styler)))) (setq watch t)))))
	(if watch (progn (setf (gethash ":place" all) (logior how (gethash ":place" all 0))) (if (= how +own+) nil (setf (web-document::compound-asked c) how))))
	(setq how (logior how (if (member (compound-link c) '(:inside :child)) +below+ +beside+)) l (cdr l))))))
(defun effect (styler name old new)
  "Whose style may be another when an element's attribute NAME was OLD and is NEW now (NIL: it wasn't there, isn't): 0, or some of +OWN+ and the others."
  (let ((all 0))
    (dolist (x (gethash (concatenate 'string "[" (string-downcase name)) (styler-effects styler))) (if (eq (not (funcall (cdr x) old)) (not (funcall (cdr x) new))) nil (setq all (logior (car x) all))))	;only if the answer is another
    (flet ((met (mark word) (setq all (logior (gethash (concatenate 'string mark (string-downcase word)) (styler-effects styler) 0) all))))
      (cond ((string= name "class") (let ((a (if old (words-in old) nil)) (b (if new (words-in new) nil))) (dolist (x (set-exclusive-or a b :test #'string=)) (met "." x))) all)
	    ((string= name "id") (if old (met "#" old)) (if new (met "#" new)) all)
	    ((string= name "style") (logior +own+ all))
	    ((only-styles-p name) all)
	    (t (logior all (other-effect styler)))))))
(defun other-effect (styler) (let ((has (gethash ":has" (styler-effects styler)))) (if has (logior +own+ +beside+ +around+ (logand has +any+)) (logior +own+ +beside+))))	;of whatever isn't known more exactly
(defun tree-effect (styler) (let ((has (gethash ":has" (styler-effects styler)))) (logior +among+ (logand +any+ (gethash ":place" (styler-effects styler) 0)) (if has (logior +around+ (logand has +any+)) 0))))	;of children that came or went
(defun only-styles-p (name)			;an attribute that nothing but a sheet's rules looks at
  (or (member name '("class" "id" "style" "role") :test #'string=) (and (> (length name) 5) (or (string= name "data-" :end1 5) (string= name "aria-" :end1 5)))))
(defun whom (styler roots)			;the elements that are to be styled: (element . +OWN+ or +BELOW+)
  (let ((l nil) (beside (gethash ":has-beside" (styler-effects styler))))
    (labels ((put (e how) (if (and (consp (car l)) (eq (car (car l)) e) (>= (cdr (car l)) how)) nil (push (cons e how) l)))
	     (over (e) (if (element-p (node-parent e)) (put (node-parent e) +below+) (put e +below+)))
	     (all (e how) (if (/= 0 (logand how +beside+)) (over e) (if (/= 0 (logand how +below+)) (put e +below+) (if (/= 0 (logand how +own+)) (put e +own+)))))
	     (watched (e) (let ((how (logior +own+ (styler-watch styler)))) (dolist (x (gethash e web-document::*answers*)) (let ((old (cdr x))) (if (eq (not old) (not (fits-all e (car x)))) nil (setq how (logior how (web-document::compound-asked (car (car x)))))))) (all e how))))
      (dolist (r roots (nreverse l))
	(let ((e (car r)) (how (cdr r)))
	  (all e how)
	  (if (/= 0 (logand how +around+)) (do ((x e (node-parent x))) ((not (element-p x))) (watched x) (if beside (do ((y (web-document::previous-element x) (web-document::previous-element y))) ((null y)) (watched y)))))
	  (if (/= 0 (logand how +among+)) (progn (if (= 0 (logand how +around+)) (watched e)) (let ((n 0)) (do-children (c e) (incf n)) (if (> n 2000) (put e +below+) (do-children (c e) (if (element-p c) (watched c))))))))))))
(defun style-again (styler roots)
  "Styles what may be another after some changes. ROOTS: (element . what EFFECT gave) for each, in the order they came. True if a style is another; :ALL if STYLE-DOCUMENT is needed."
  (let ((*other* nil) (*dark* (styler-dark styler)) (d (styler-document styler)) (web-document::*answers* (styler-answers styler)) (*quirks* (styler-quirks styler)) (done nil))	;DONE: those that all's been styled in
    (if (or (styler-inner styler) (null web-document::*answers*)) (return-from style-again :all))
    (as-new styler)
    (dolist (r (whom styler roots) *other*)
      (let ((e (car r)) (over nil))
	(if (do ((n (node-parent e) (node-parent n))) ((not (element-p n)) (eq n d)) (push n over))	;if not, it's no longer in the page
	  (let ((parent (if over (element-note (car (last over))) nil)))
	    (cond ((null over) (if (and (= (cdr r) +own+) (eq (style-element styler e nil) (element-note e))) nil (return :all)))
		  ((or (member e done :test #'eq) (some #'(lambda (o) (member o done :test #'eq)) over)) nil)
		  ((or (null parent) (eq (style-value parent "display") :none)) (setf (element-note e) nil) (do-nodes (x e) (if (element-p x) (setf (element-note x) nil))))	;it isn't shown
		  ((and (= (cdr r) +own+) (eq (style-element styler e parent) (element-note e))) nil)
		  (t (let ((keys (mapcar #'(lambda (x) (keys-of styler x)) over)))
		       (push e done) (dolist (k keys) (enter-element styler k 1)) (style-tree styler e parent) (dolist (k keys) (enter-element styler k -1)))))))))))
;; A script asks for the style of one element, changes something, and asks again. Then only that element and those around it are looked at
(defun style-alone (styler e known)
  "The style of the element E alone, or NIL if it isn't shown. KNOWN: an EQ table for the styles made so. The second value is false if that can't be told like this, since shadow roots are about."
  (let ((l nil) (parent nil) (*dark* (styler-dark styler)))
    (do ((n e (node-parent n))) ((not (element-p n)) (if (eq n (styler-document styler)) nil (return-from style-alone (values nil nil)))) (if (element-shadow n) (return-from style-alone (values nil nil))) (push n l))
    (dolist (x l (values parent t))
      (let ((s (or (gethash x known) (setf (gethash x known) (style-element styler x parent)))))
	(if (and (eq (style-value s "display") :none) (not (eq x e))) (return (values nil t))) (setq parent s)))))
(defun same-sheets (a b)			;those with a MEDIA are put in a sheet of their own each time
  (loop (cond ((null a) (return (null b))) ((null b) (return nil))
	      (t (let ((x (pop a)) (y (pop b)))
		   (if (or (eq x y) (let ((p (sheet-items x)) (q (sheet-items y))) (and p q (null (cdr p)) (null (cdr q)) (eq (car (car p)) :import) (eq (car (car q)) :import) (eq (second (car p)) (second (car q))) (equalp (cddr (car p)) (cddr (car q)))))) nil (return nil)))))))
(defun as-new (styler) (fill (styler-around styler) 0) (dolist (x (styler-inner styler)) (as-new (cdr x))) styler)	;it may have been left in the middle
(defun style-text (style &optional all)
  "A style as text, for reading and for tests: what isn't as it is at first, or ALL."
  (with-output-to-string (s) (let ((l nil)) (dotimes (i *many*) (let ((v (svref (style-values style) i))) (if (or all (not (equalp v (svref (initial-values) i)))) (push (cons (property-name (svref *by-index* i)) v) l)))) (dolist (x (sort l #'string< :key #'car)) (format s "~A: ~S~%" (car x) (cdr x))))))

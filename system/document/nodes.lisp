;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; The tree: what nodes there are, and how they're put in, taken out and changed. Written from the DOM standard (WHATWG). Ours.
(in-package "WEB-DOCUMENT")
(defvar *other-names*)				;given its value below

(defstruct (node (:copier nil) (:constructor nil)) parent next previous (mirror nil))	;MIRROR: for whoever gives scripts an object for it
(defstruct (branch (:include node) (:copier nil) (:constructor nil)) child final)			;what can have children
(defstruct (document (:include branch) (:copier nil) (:constructor new-document)) (mode :standard) (encoding nil) (names (make-names)) (kind :html) (aim nil))	;AIM: the element that the address names, for :target. MODE: :STANDARD, :LIMITED or :QUIRKS. KIND: :HTML, or :XML, where names keep their large letters
(defstruct (fragment (:include branch) (:copier nil) (:constructor new-fragment (&optional host))) host)
(defstruct (shadow-root (:include fragment) (:copier nil) (:constructor new-shadow-root (host &optional (mode "open") focus))) mode focus)	;a tree of an element's own, that's shown in place of its children
(defstruct (element (:include branch) (:copier nil) (:conc-name node-) (:constructor new-element (name space tag bits attributes)))
  name space tag (bits 0 :type fixnum) attributes contents (note nil) (shadow nil) (words nil) (laid nil) (custom nil))	;CUSTOM: see below. LAID: for whoever lays it out, as NOTE is for its style. WORDS: CLASS-BITS of the class it had when they were made, and that text. TAG: a keyword, if it's one of HTML's own that's known. ATTRIBUTES: (name value name value ...). CONTENTS: a template's, a fragment
(defstruct (custom (:copier nil) (:predicate nil)) (state :undefined) (is nil) (definition nil) (queue nil) (states nil) (control nil) (internals nil))	;what an element has that a page makes its own kind of: STATE is :UNDEFINED, :CUSTOM, :PRECUSTOMIZED while it's being made, or :FAILED. IS: the kind's name, when it's a <button is="..">. STATES: words for :state(). CONTROL: whether it's a form's. The rest is for whoever runs scripts
(defstruct (leaf (:include node) (:copier nil) (:constructor nil)) (data "" :type simple-string))
(defstruct (text (:include leaf) (:copier nil) (:constructor new-text (data))))
(defstruct (comment (:include leaf) (:copier nil) (:constructor new-comment (data))))
(defstruct (processing (:include leaf) (:copier nil) (:constructor new-processing (target data))) (target "" :type simple-string))
(defstruct (doctype (:include node) (:copier nil) (:constructor new-doctype (name public system))) name public system)

(defmethod print-object ((n element) stream) (print-unreadable-object (n stream) (format stream "ELEMENT ~A~@[ #~A~]" (element-name n) (attribute n "id"))))
(defmethod print-object ((n leaf) stream) (print-unreadable-object (n stream :type t) (prin1 (if (> (length (leaf-data n)) 40) (concatenate 'string (subseq (leaf-data n) 0 40) "...") (leaf-data n)) stream)))
(defmethod print-object ((n node) stream) (print-unreadable-object (n stream :type t)))

(defun node-first (n) (if (branch-p n) (branch-child n) nil)) (defun node-last (n) (if (branch-p n) (branch-final n) nil))
(defun data (n) (leaf-data n)) (defun (setf data) (new n) (setf (leaf-data n) (coerce new 'simple-string)))		;of a text, a comment or a processing instruction
(defun element-name (e) (name-text (node-name e)))	;"div"
(defun element-space (e) (node-space e))		;:HTML, :SVG or :MATH
(defun element-tag (e) (node-tag e))		;:DIV, or NIL if it's none of HTML's that are known here
(defun element-contents (e) (node-contents e))
(defun element-laid (e) (node-laid e)) (defun (setf element-laid) (new e) (setf (node-laid e) new))
(defun element-note (e) (node-note e)) (defun (setf element-note) (new e) (setf (node-note e) new))	;for whoever uses the tree: whatever they like. Nothing here looks at it
(defmacro do-children ((n parent &optional value) &body body)	;the next one is looked up first, so N may be taken out
  (let ((next (gensym))) `(do* ((,n (node-first ,parent) ,next) (,next (if ,n (node-next ,n)) (if ,n (node-next ,n)))) ((null ,n) ,value) ,@body)))
(defun children (n) (let ((l nil)) (do-children (c n (nreverse l)) (push c l))))
(defun node-after (n top)			;the next one below TOP, in the order they're written in. No stack is needed, however deep it goes
  (or (node-first n) (loop (if (eq n top) (return nil)) (if (node-next n) (return (node-next n))) (setq n (node-parent n)) (if (null n) (return nil)))))
(defmacro do-nodes ((n top &optional value) &body body) (let ((r (gensym))) `(let ((,r ,top)) (do ((,n (node-after ,r ,r) (node-after ,n ,r))) ((null ,n) ,value) ,@body))))	;all below TOP
(defun node-top (n) (loop (if (node-parent n) (setq n (node-parent n)) (return n))))
(defun whole-top (n) (loop (let ((top (node-top n))) (if (shadow-root-p top) (setq n (fragment-host top)) (return top)))))	;also from shadow roots on to what they belong to
(defun element-shadow (e) (node-shadow e))
(defun slot-named (root name) (do-nodes (n root nil) (if (and (element-p n) (eq (node-tag n) :slot) (string= name (or (attribute n "name") ""))) (return n))))	;the first of that name is the one that counts
(defun slot-of (n)				;where N, a child of an element with a shadow root, is shown, or NIL
  (let ((p (node-parent n))) (if (and p (element-p p) (node-shadow p) (or (element-p n) (text-p n))) (slot-named (node-shadow p) (or (if (element-p n) (attribute n "slot") nil) "")) nil)))
(defun slotted (slot)				;what's shown in a slot, but for its own children
  (let ((top (node-top slot)) (name (or (attribute slot "name") "")))
    (if (and (shadow-root-p top) (eq slot (slot-named top name)))
      (let ((l nil)) (do-children (c (fragment-host top) (nreverse l)) (if (or (text-p c) (element-p c)) (if (string= name (or (if (element-p c) (attribute c "slot") nil) "")) (push c l))))) nil)))
(defun shown-children (e) (cond ((node-shadow e) (children (node-shadow e))) ((and (eq (node-tag e) :slot) (slotted e))) (t (children e))))
(defun shown-parent (n) (let ((p (node-parent n))) (cond ((null p) nil) ((element-p p) p) ((shadow-root-p p) (fragment-host p)) (t nil))))	;the element around it, also out of a shadow root
(defun node-document (n) (let ((top (whole-top n))) (if (document-p top) top nil)))	;NIL if it's in none

;;; ---- making
(defun make-document () (new-document))
(defconstant +html-bits+ (logxor #x3FFFFFF (logior +math-text+ +html-inside+)))
(defun bits-in (name space attributes)		;what an element of that name is to the parser: it depends on the namespace
  (case space
    (:html (logand (name-bits name) +html-bits+))
    (:svg (if (bits-p (name-bits name) +html-inside+) (logior +special+ +scope+ +html-inside+) 0))
    (:math (cond ((bits-p (name-bits name) +math-text+) (logior +special+ +scope+ +math-text+))
		 ((eq (name-key name) :annotation-xml)
		  (logior +special+ +scope+ (let ((e (value-of attributes :encoding))) (if (and e (or (string-equal e "text/html") (string-equal e "application/xhtml+xml"))) +html-inside+ 0))))
		 (t 0)))
    (t 0)))
(defun value-of (attributes key) (do ((l attributes (cddr l))) ((null l) nil) (if (eq (name-key (car l)) key) (return (cadr l)))))
(defvar *no-customs* '("annotation-xml" "color-profile" "font-face" "font-face-src" "font-face-uri" "font-face-format" "font-face-name" "missing-glyph"))
(defun element-kind-name-p (s)			;whether a page may make a kind of element of that name
  (let ((n (length s))) (and (> n 1) (char<= #\a (char s 0) #\z) (find #\- s) (notany #'(lambda (c) (or (char<= #\A c #\Z) (member (char-code c) '(0 9 10 12 13 32 47 62)))) s) (not (member s *no-customs* :test #'string=)))))
(defun element-custom (e) (node-custom e)) (defun (setf element-custom) (new e) (setf (node-custom e) new))
(defun defined-p (e) (or (not (eq (node-space e) :html)) (let ((c (node-custom e))) (if c (eq (custom-state c) :custom) (or (and (node-tag e) t) (not (element-kind-name-p (name-text (node-name e)))))))))
(defun is-in (attributes) (do ((l attributes (cddr l))) ((null l) nil) (let ((s (name-text (car l)))) (if (and (= (length s) 2) (char= (schar s 0) #\i) (char= (schar s 1) #\s)) (return (cadr l))))))
(defun element-of (name space attributes)
  (let ((e (new-element name space (if (eq space :html) (name-key name) nil) (bits-in name space attributes) attributes)))
    (if (eq (node-tag e) :template) (setf (node-contents e) (new-fragment e))) e))
(defun make-element (name &key (space :html) attributes)	;ATTRIBUTES: ("href" "x" ...)
  (let ((e (element-of (name-of *other-names* (if (eq space :html) (string-downcase name) name)) space nil))) (loop for (n v) on attributes by #'cddr do (setf (attribute e n) v)) e))
(defun make-text (data) (new-text (coerce data 'simple-string))) (defun make-comment (data) (new-comment (coerce data 'simple-string)))

;;; ---- the tree
(defun remove-node (n)
  (let ((p (node-parent n)) (before (node-previous n)) (after (node-next n)))
    (if p (progn (if before (setf (node-next before) after) (setf (branch-child p) after)) (if after (setf (node-previous after) before) (setf (branch-final p) before))
		 (setf (node-parent n) nil (node-next n) nil (node-previous n) nil)))
    n))
(defun link-node (n parent before)		;N is in no tree. Nothing's checked
  (let ((previous (if before (node-previous before) (branch-final parent))))
    (setf (node-parent n) parent (node-next n) before (node-previous n) previous)
    (if previous (setf (node-next previous) n) (setf (branch-child parent) n)) (if before (setf (node-previous before) n) (setf (branch-final parent) n)) n))
(defun insert-node (n parent &optional before)	;before BEFORE, a child of PARENT's, or at the end. Of a fragment, all that's in it
  (cond ((not (branch-p parent)) (error "~S can't have children" parent)) ((and before (not (eq (node-parent before) parent))) (error "~S isn't a child of ~S" before parent))
	((document-p n) (error "A document can't be in a tree")))
  (do ((p parent (or (node-parent p) (if (fragment-p p) (fragment-host p) nil)))) ((null p)) (if (eq p n) (error "~S would be inside itself" n)))
  (cond ((eq n before) n) ((fragment-p n) (do-children (c n) (link-node (remove-node c) parent before)) n) (t (remove-node n) (link-node n parent before))))
(defun append-node (n parent) (insert-node n parent))
(defun copy-node (n &optional deep)
  (let ((new (etypecase n
	       (element (element-of (node-name n) (node-space n) (copy-list (node-attributes n)))) (text (new-text (leaf-data n))) (comment (new-comment (leaf-data n)))
	       (processing (new-processing (processing-target n) (leaf-data n))) (doctype (new-doctype (doctype-name n) (doctype-public n) (doctype-system n)))
	       (fragment (new-fragment)) (document (new-document :mode (document-mode n) :encoding (document-encoding n))))))
    (if deep (progn (do-children (c n) (link-node (copy-node c t) new nil)) (if (and (element-p n) (node-contents n)) (do-children (c (node-contents n)) (link-node (copy-node c t) (node-contents new) nil)))))
    new))

;;; ---- attributes. A list isn't changed but copied: the parser may still look at the one it made
(defvar *other-names* (make-names))		;those that programs ask for. It stays small: only names that are written in programs, or made with MAKE-ELEMENT
(defun same-text (a b)				;whether two names are the same; most aren't, and their lengths tell
  (declare (type simple-string a b))
  (or (eq a b) (let ((n (length a))) (declare (fixnum n)) (and (= n (length b)) (do ((i 0 (1+ i))) ((>= i n) t) (declare (fixnum i)) (if (not (eql (schar a i) (schar b i))) (return nil)))))))
(defun place-of (e name) (let ((s (coerce (string name) 'simple-string))) (do ((l (node-attributes e) (cddr l))) ((null l) nil) (if (same-text (name-text (car l)) s) (return l)))))
(defun attribute (e name) (let ((l (place-of e name))) (if l (values (cadr l) t) (values nil nil))))	;its text, or NIL if it isn't there
(defun (setf attribute) (new e name)
  (let ((new (coerce new 'simple-string)) (s (string name)) (found nil))
    (let ((l (loop for (n v) on (node-attributes e) by #'cddr collect n collect (if (string= (name-text n) s) (progn (setq found t) new) v))))
      (setf (node-attributes e) (if found l (nconc l (list (name-of *other-names* (if (eq (node-space e) :html) (string-downcase s) s)) new)))) new)))
(defun remove-attribute (e name) (let ((s (string name))) (setf (node-attributes e) (loop for (n v) on (node-attributes e) by #'cddr if (string/= (name-text n) s) collect n and collect v)) nil))
(defun attributes (e) (loop for (n v) on (node-attributes e) by #'cddr collect (cons (name-text n) v)))	;(("href" . "x") ...)
(defun has-word (value word fold)		;whether WORD is one of those in VALUE, which has them with space between
  (declare (simple-string value word))
  (let ((n (length value)) (m (length word)) (i 0)) (declare (fixnum n m i))
    (loop (loop (if (and (< i n) (blank-p (schar value i))) (incf i) (return)))
	  (if (>= i n) (return nil))
	  (let ((from i)) (declare (fixnum from)) (loop (if (and (< i n) (not (blank-p (schar value i)))) (incf i) (return)))
	    (if (and (= (- i from) m) (> m 0) (dotimes (k m t) (let ((a (schar value (+ from k))) (b (schar word k))) (if (or (eql a b) (and fold (eql (lower a) (lower b)))) nil (return nil))))) (return t))))))
;; The words of a class, each with a number made from its letters: most that aren't there are seen to be missing without a letter being compared. Large and small are the same in the numbers. The first number says which of 60 kinds there are
(defun word-number (s from to)
  (declare (simple-string s) (fixnum from to))
  (let ((h 7)) (declare (fixnum h)) (do ((i from (1+ i))) ((>= i to) h) (declare (fixnum i)) (setq h (logand (+ (the fixnum (* h 31)) (logior (char-code (schar s i)) 32)) #xffffffffffff)))))
(declaim (inline kind-bit)) (defun kind-bit (number) (ash 1 (mod (the fixnum number) 60)))
(defun class-words (e text)			;(bits text (number . word) ...)
  (declare (type simple-string text))
  (let ((w (node-words e)))
    (if (and w (eq (cadr w) text)) w
      (let ((bits 0) (n (length text)) (i 0) (l nil)) (declare (fixnum bits n i))
	(loop (loop (if (and (< i n) (blank-p (schar text i))) (incf i) (return)))
	      (if (>= i n) (return))
	      (let ((from i)) (loop (if (and (< i n) (not (blank-p (schar text i)))) (incf i) (return))) (let ((h (word-number text from i))) (setq bits (logior bits (kind-bit h))) (push (cons h (subseq text from i)) l))))
	(setf (node-words e) (list* bits text (nreverse l)))))))
(defun has-class (e class) (let ((v (value-of (node-attributes e) :class))) (and v (has-word v (coerce class 'simple-string) nil))))

;;; ---- a document's own parts
(defun child-with-tag (n &rest tags) (do-children (c n nil) (if (and (element-p c) (member (node-tag c) tags)) (return c))))
(defun root-element (document) (do-children (c document nil) (if (element-p c) (return c))))
(defun document-head (document) (let ((r (root-element document))) (if r (child-with-tag r :head) nil)))
(defun document-body (document) (let ((r (root-element document))) (if r (child-with-tag r :body :frameset) nil)))
(defun document-title (document)			;in one line, or NIL
  (do-nodes (n document nil) (if (and (element-p n) (eq (node-tag n) :title)) (return (one-line (node-text n))))))
(defun one-line (text) (let ((l nil) (space nil)) (loop for c across text do (if (blank-p c) (setq space t) (progn (if (and space l) (push #\Space l)) (setq space nil) (push c l)))) (coerce (nreverse l) 'simple-string)))

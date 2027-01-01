;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; A style sheet as it's kept: rules with their selectors and their properties' values, read once. Written from CSS Cascade 5, Nesting, Conditional Rules and Media Queries 4 (W3C's drafts). Ours.
(in-package "WEB-STYLE")

(defvar *unknown* nil)				;a hash table of what sheets have that isn't known here, and how often: put one here to see
(defun unknown (what) (if *unknown* (incf (gethash what *unknown* 0))) nil)
(defstruct (sheet (:copier nil) (:constructor make-sheet-struct)) items imports fonts (origin :author))
;;; Items: STYLE-RULEs, (:MEDIA query . items), (:LAYER name . items), (:LAYERS name ...), (:IMPORT sheet layer query)
(defstruct (style-rule (:copier nil)) selector (weight 0 :type fixnum) (level 0 :type fixnum) (turned 0 :type fixnum) (order 0 :type fixnum) part normal important customs turns)	;NORMAL, IMPORTANT: ((place . value) ...), the place an index or a PROPERTY by the text's direction. CUSTOMS: the variables in either. TURNS: it says which way text goes
(defstruct (pending (:copier nil)) property values)	;a value with var() in it: what it means is only known for an element

;;;; Declarations
(know :var :env :supports)
(defun uses-variables-p (l) (some #'(lambda (p) (and (eq (part-kind p) :function) (or (member (part-word p) '(:var :env)) (uses-variables-p (part-content p)))) ) l))
(defun wide-word (l) (among l '(:inherit :initial :unset :revert :revert-layer)))
(defun places-of (p) (if (shorthand-p p) (shorthand-indexes p) (list (or (property-index p) p))))
(defun values-for (p l)				;property and values, no variables -> ((place . value) ...), or NIL if that's wrong
  (let* ((l (no-spaces l)) (w (wide-word l)))
    (cond (w (mapcar #'(lambda (i) (cons i w)) (places-of p)))
	  ((shorthand-p p) (mapcar #'(lambda (x) (cons (long-place (car x)) (cdr x))) (funcall (shorthand-reader p) l)))
	  (t (let ((v (funcall (property-reader p) l))) (if v (list (cons (or (property-index p) p) v)) nil))))))
(defun read-setting (s)				;-> ((place . value) ...), or (("--name" . values)) for a variable
  (let ((name (setting-name s)) (l (setting-value s)))
    (cond ((custom-p name) (list (cons name l)))
	  ((string= name "all") (let ((w (wide-word (no-spaces l)))) (if w (loop for i from 0 below *many* unless (= i (place-named "direction")) collect (cons i w)) nil)))
	  (t (let ((p (gethash name *properties*)))
	       (cond ((null p) (unknown name)) ((uses-variables-p l) (let ((v (make-pending :property p :values l))) (mapcar #'(lambda (i) (cons i v)) (places-of p)))) (t (or (values-for p l) (unknown (format nil "~A: ~{~A~^ ~}" name (mapcar #'(lambda (p) (or (part-text p) (part-number p) (part-word p))) (no-spaces l))))))))))))
(defun read-settings (settings)			;two lists: plain ones, and those that are important. In order, the last one wins
  (let ((normal nil) (important nil)) (dolist (s settings) (dolist (x (read-setting s)) (if (setting-important s) (push x important) (push x normal)))) (values (nreverse normal) (nreverse important))))

;;;; Reading a sheet
(defconstant +longest-selector+ 20000)		;what nesting may make of one
(defun nested-selector (text outer)		;TEXT with & for the rule around it. Outside of any, & is :scope
  (if (null outer) (if (find #\& text) (with-ampersands text ":scope") text)
    (let ((around (concatenate 'string ":is(" outer ")")))
      (format nil "~{~A~^,~}" (mapcar #'(lambda (s) (if (find #\& s) (with-ampersands s around) (concatenate 'string around " " s))) (split-selectors text))))))
(defun with-ampersands (s with) (let ((quote nil) (out (make-string-output-stream))) (loop for c across s do (cond (quote (if (eql c quote) (setq quote nil)) (write-char c out)) ((member c '(#\" #\')) (setq quote c) (write-char c out)) ((eql c #\&) (write-string with out)) (t (write-char c out)))) (get-output-stream-string out)))
(defun split-selectors (s) (let ((l nil) (a 0) (deep 0) (quote nil)) (loop for i from 0 below (length s) do (let ((c (char s i))) (cond (quote (if (eql c quote) (setq quote nil))) ((member c '(#\" #\')) (setq quote c)) ((member c '(#\( #\[)) (incf deep)) ((member c '(#\) #\])) (decf deep)) ((and (eql c #\,) (= deep 0)) (push (subseq s a i) l) (setq a (1+ i)))))) (push (subseq s a) l) (nreverse l)))
(defun rules-of (text normal important)		;a STYLE-RULE for each selector
  (if (not (or normal important)) nil
    (handler-case
      (let ((customs (or (find-if #'(lambda (x) (stringp (car x))) normal) (find-if #'(lambda (x) (stringp (car x))) important))) (turns (let ((i (place-named "direction"))) (or (assoc i normal :test #'eql) (assoc i important :test #'eql)))))
	(mapcar #'(lambda (s) (make-style-rule :selector s :weight (min (selector-weight s) 1000000000) :part (compound-part (car (selector-compounds s))) :normal normal :important important :customs (and customs t) :turns (and turns t))) (parse-selector text)))
      (selector-error () (unknown text)))))
(defun items-of (rules outer load)		;rules and settings, as PARSE-SHEET and PARSE-CONTENTS give them -> items
  (let ((out nil) (settings nil))
    (flet ((flush () (if settings (multiple-value-bind (normal important) (read-settings (nreverse settings)) (setq settings nil) (if outer (dolist (r (rules-of outer normal important)) (push r out)))))))
      (dolist (r rules)
	(if (setting-p r) (push r settings)
	  (progn
	    (flush)
	    (if (null (rule-name r))
	      (let ((text (nested-selector (rule-prelude-text r) outer))) (if (<= (length text) +longest-selector+) (dolist (x (items-of (parse-contents r) text load)) (push x out))))
	      (let ((name (rule-name r)) (inside #'(lambda () (items-of (if outer (parse-contents r) (parse-rules r)) outer load))))
		(cond ((string= name "media") (push (list* :media (read-media (rule-prelude-values r)) (funcall inside)) out))
		      ((string= name "supports") (if (supported-p (rule-prelude-values r)) (dolist (x (funcall inside)) (push x out))))
		      ((string= name "layer") (let ((names (mapcar #'(lambda (l) (layer-name l)) (commas (rule-prelude-values r))))) (if (rule-start r) (push (list* :layer (or (car names) (gensym)) (funcall inside)) out) (push (cons :layers names) out))))
		      ((string= name "import") (let ((x (read-import (rule-prelude-values r) load))) (if x (push x out))))
		      ((string= name "font-face") (let ((f (read-web-face (remove-if-not #'setting-p (parse-contents r)) #'(lambda (l) (if l (subseq (source-text (rule-source r)) (part-from (car l)) (part-to (car (last l)))) ""))))) (if f (push (list :font f) out))))
		      ((member name '("charset" "namespace" "keyframes" "-webkit-keyframes" "-moz-keyframes" "-o-keyframes" "page" "property" "counter-style" "font-feature-values" "view-transition" "-ms-viewport" "viewport") :test #'string=) nil)
		      (t (unknown (concatenate 'string "@" name)))))))))
      (flush) (nreverse out))))
(defun layer-name (l) (let ((s (format nil "~{~A~}" (mapcar #'(lambda (p) (or (part-text p) (part-word p))) (no-spaces l))))) (if (string= s "") nil s)))
(defun read-import (l load)
  (let* ((l (trimmed l)) (p (car l)) (address (and p (or (an-address p) (if (eq (part-kind p) :string) (part-text p) nil)))) (rest (trimmed (cdr l))) (layer nil))
    (if (null address) nil
      (progn (if (and rest (part-text (car rest)) (string-equal (part-text (car rest)) "layer")) (let ((p (pop rest))) (setq layer (if (eq (part-kind p) :function) (layer-name (part-content p)) (gensym)))))
	     (if (and rest (eq (part-kind (car rest)) :function) (eq (part-word (car rest)) :supports)) (if (supported-p (part-content (car rest))) (pop rest) (return-from read-import nil)))
	     (let ((sheet (if load (funcall load (if *join* (funcall *join* address) address)) nil))) (if sheet (list :import sheet layer (read-media rest)) nil))))))
(defun make-sheet (text &key (origin :author) load)
  "TEXT as a sheet. ORIGIN: :AUTHOR, :USER or :BROWSER. LOAD: a function from an address to the sheet there, or NIL, for @import."
  (let* ((items (items-of (parse-sheet text) nil load)) (fonts nil))
    (setq items (remove-if #'(lambda (x) (and (consp x) (eq (car x) :font) (push (second x) fonts))) items))
    (make-sheet-struct :items items :origin origin :fonts (nreverse fonts))))

;;;; All sheets of a document, in order
(defun load-sheet (text address fetch join &optional (deep 0))	;what's in it that has an address is from its own
  (let ((*join* #'(lambda (a) (funcall join address a)))) (make-sheet text :load #'(lambda (a) (if (< deep 20) (let ((s (funcall fetch a))) (if s (load-sheet s a fetch join (1+ deep)) nil)) nil)))))
(defun sheets-of (document fetch address &optional (join #'(lambda (base a) (declare (ignore base)) a)) (loaded #'(lambda (e text address fetch join) (declare (ignore e)) (load-sheet text address fetch join))))
  "The sheets that DOCUMENT, which is at ADDRESS, has in it and asks for. FETCH: a function from an address to the text there, or NIL if there's none. JOIN: one from a base and an address to the whole address. LOADED: makes the sheet of an element from its text; it may give one that it has already, or NIL."
  (let ((l nil))
    (flet ((take (sheet media) (if sheet (push (if (and media (string/= media "")) (make-sheet-struct :items (list (list :import sheet nil (read-media (trimmed (parse-values media)))))) sheet) l))))
      (do-nodes (e document)
	(if (element-p e)
	  (case (if (and (eq (element-space e) :svg) (string= (element-name e) "style")) :style (element-tag e))	;one in a drawing counts for the whole page, too
	    (:style (let ((type (attribute e "type"))) (if (or (null type) (string= type "") (string-equal type "text/css")) (take (funcall loaded e (node-text e) address fetch join) (attribute e "media")))))
	    (:link (let ((rel (string-downcase (or (attribute e "rel") ""))) (at (attribute e "href"))) (if (and at (string/= at "") (search "stylesheet" rel) (not (search "alternate" rel)) (not (attribute e "disabled"))) (let* ((a (funcall join address at)) (s (funcall fetch a))) (if s (take (funcall loaded e s a fetch join) (attribute e "media")))))))
	    (t nil)))))
    (nreverse l)))

;;;; @supports
(know :not :and :or :selector)
(defun supported-p (l)
  (let ((l (no-spaces l)))
    (labels ((one (p) (cond ((eq (part-kind p) :paren) (let ((c (part-content p))) (if (find-if #'(lambda (p) (mark-p p #\:)) c) (holds c) (supported-p c)))) ((and (eq (part-kind p) :function) (eq (part-word p) :selector)) t) (t nil)))
	     (holds (c) (let* ((c (trimmed c)) (name (and (eq (part-kind (car c)) :ident) (part-text (car c)))) (v (and name (trimmed (cdr c))))) (if (and v (mark-p (car v) #\:)) (or (custom-p name) (let ((p (gethash (small name) *properties*)) (v (trimmed (cdr v)))) (and p (or (uses-variables-p v) (values-for p v)) t))) nil))))
      (cond ((null l) nil) ((word-in (car l) '(:not)) (and (cdr l) (not (one (cadr l))))) (t (let ((v (one (car l))) (rest (cdr l))) (loop (if (or (null rest) (null (cdr rest))) (return v)) (let ((w (part-word (pop rest))) (x (one (pop rest)))) (setq v (if (eq w :or) (or v x) (and v x)))))))))))

;;;; @media
(know :only :screen :print :speech :width :height :min-width :max-width :min-height :max-height :orientation :portrait :landscape :prefers-color-scheme :prefers-reduced-motion :prefers-contrast :prefers-reduced-transparency :forced-colors :inverted-colors :hover :any-hover :pointer :any-pointer :fine :coarse :resolution :min-resolution :max-resolution :-webkit-min-device-pixel-ratio :-webkit-max-device-pixel-ratio :-webkit-device-pixel-ratio :device-width :min-device-width :max-device-width :device-height :min-device-height :max-device-height :aspect-ratio :min-aspect-ratio :max-aspect-ratio :monochrome :min-monochrome :min-color :grid :scripting :update :display-mode :browser :dark :light :no-preference :reduce :more :less :active :fast :enabled :color-gamut)
(defvar *dots* 1.0)				;dots of the screen in a pixel
(defun read-media (l) (let ((c (commas l))) (if (and (null (cdr c)) (null (car c))) nil (mapcar #'no-spaces c))))	;kept as it is: whether it holds changes with the window
(defun media-holds (query)
  "Whether a list of media queries holds for the window as it is now: *VIEW-WIDE*, *VIEW-HIGH*, *DARK*."
  (or (null query) (some #'(lambda (l) (eq (one-media l) t)) query)))
(defun both-of (a b) (cond ((or (null a) (null b)) nil) ((or (eq a :unknown) (eq b :unknown)) :unknown) (t t))) (defun either-of (a b) (cond ((or (eq a t) (eq b t)) t) ((or (eq a :unknown) (eq b :unknown)) :unknown) (t nil))) (defun not-of (a) (case a (:unknown :unknown) ((nil) t) (t nil)))
(defun one-media (l)				;T, NIL or :UNKNOWN
  (let ((turn nil) (kind t))
    (if (and l (eq (part-kind (car l)) :ident) (or (not (word-in (car l) '(:not))) (and (cdr l) (eq (part-kind (cadr l)) :ident))))
      (progn (if (word-in (car l) '(:not :only)) (if (eq (part-word (pop l)) :not) (setq turn t)))
	     (setq kind (if l (and (word-in (pop l) '(:all :screen)) t) :unknown)) (if (and l (word-in (car l) '(:and))) (pop l) (if l (setq kind :unknown l nil)))))
    (let ((v (if l (both-of kind (media-condition l)) kind))) (if turn (not-of v) v))))
(defun media-condition (l)
  (flet ((one (p) (if (eq (part-kind p) :paren) (let ((c (no-spaces (part-content p)))) (cond ((null c) :unknown) ((or (eq (part-kind (car c)) :paren) (word-in (car c) '(:not))) (media-condition c)) (t (media-feature c)))) :unknown)))
    (if (word-in (car l) '(:not)) (if (and (cdr l) (null (cddr l))) (not-of (one (cadr l))) :unknown)
      (let ((v (one (car l))) (rest (cdr l)) (op nil))
	(loop (if (null rest) (return v)) (let ((w (word-in (pop rest) '(:and :or)))) (if (or (null w) (null rest) (and op (not (eq op w)))) (return :unknown)) (setq op w v (if (eq w :and) (both-of v (one (pop rest))) (either-of v (one (pop rest)))))))))))
(defun media-number (l)				;a value there: pixels, a number, a ratio, or a word
  (cond ((null l) nil) ((and (cddr l) (mark-p (cadr l) #\/)) (let ((a (a-number (first l))) (b (a-number (third l)))) (if (and a b) (divided a b) nil))) ((cdr l) nil)
	(t (let ((p (car l)) (*em* 16.0) (*root-em* 16.0)) (cond ((a-number p)) ((a-length p) (computed-length (a-length p))) ((a-size p :resolution nil) (cdr (a-size p :resolution nil))) ((eq (part-kind p) :ident) (or (part-word p) :unknown)) (t nil))))))
(defun media-now (w)				;what a feature is now: a number or a word, or NIL if it isn't known
  (case w ((:width :device-width) *view-wide*) ((:height :device-height) *view-high*) (:aspect-ratio (divided *view-wide* *view-high*)) (:orientation (if (>= *view-high* *view-wide*) :portrait :landscape)) ((:resolution :-webkit-device-pixel-ratio) *dots*)
    (:prefers-color-scheme (if *dark* :dark :light)) ((:prefers-reduced-motion :prefers-contrast :prefers-reduced-transparency) :no-preference) ((:forced-colors :inverted-colors :scripting) :none) ((:hover :any-hover) :hover) ((:pointer :any-pointer) :fine) (:color 8) ((:monochrome :grid) 0) (:update :fast) (:display-mode :browser) (:color-gamut :srgb) (t nil)))
(defun media-feature (l)
  (let* ((marks (remove-if-not #'(lambda (p) (and (eq (part-kind p) :mark) (member (part-word p) '(#\< #\> #\=)))) l)) (p (car l)) (w (and (eq (part-kind p) :ident) (part-word p))))
    (cond
      (marks					;400px <= width < 800px
	(let ((groups nil) (one nil) (ops nil) (op nil))
	  (dolist (p l) (if (member p marks) (progn (if one (progn (push (nreverse one) groups) (setq one nil))) (setq op (append op (list (part-word p))))) (progn (if op (progn (push op ops) (setq op nil))) (push p one)))) (push (nreverse one) groups) (setq groups (nreverse groups) ops (nreverse ops))
	  (let ((v (mapcar #'(lambda (g) (let ((now (and (null (cdr g)) (eq (part-kind (car g)) :ident) (media-now (part-word (car g)))))) (or now (media-number g)))) groups)))
	    (if (or (notevery #'realp v) (/= (length v) (1+ (length ops)))) :unknown (and (every #'(lambda (a op b) (cond ((equal op '(#\<)) (< a b)) ((equal op '(#\>)) (> a b)) ((equal op '(#\=)) (= a b)) ((equal op '(#\< #\=)) (<= a b)) ((equal op '(#\> #\=)) (>= a b)) (t nil))) v ops (cdr v)) t)))))
      ((null w) :unknown)
      ((null (cdr l)) (let ((now (media-now w))) (cond ((null now) :unknown) ((member now '(:none :no-preference 0)) nil) (t t))))
      ((not (mark-p (cadr l) #\:)) :unknown)
      (t (let* ((v (media-number (cddr l))) (limit (cdr (assoc w '((:min-width :width . >=) (:max-width :width . <=) (:min-height :height . >=) (:max-height :height . <=) (:min-resolution :resolution . >=) (:max-resolution :resolution . <=) (:-webkit-min-device-pixel-ratio :resolution . >=) (:-webkit-max-device-pixel-ratio :resolution . <=) (:min-device-width :width . >=) (:max-device-width :width . <=) (:min-device-height :height . >=) (:max-device-height :height . <=) (:min-aspect-ratio :aspect-ratio . >=) (:max-aspect-ratio :aspect-ratio . <=) (:min-color :color . >=) (:min-monochrome :monochrome . >=))))))
	   (cond ((null v) :unknown) (limit (if (realp v) (if (eq (cdr limit) '>=) (>= (media-now (car limit)) v) (<= (media-now (car limit)) v)) :unknown)) (t (let ((now (media-now w))) (cond ((null now) :unknown) ((and (realp now) (realp v)) (= now v)) (t (eq now v)))))))))))

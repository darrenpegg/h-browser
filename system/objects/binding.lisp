;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; From the table of interfaces to objects in an engine: prototypes, constructors, and functions that check and convert what they're given as Web IDL says. What has no function of ours isn't there at all, so a page that looks for it finds out. Written from the Web IDL standard (WHATWG). Ours.
(in-package "WEB-OBJECTS")

;;;; What there is of each kind
(defstruct (iface (:copier nil)) name kind above members (number 0) ready rules callable)	;ABOVE: another. READY: its members as they're to be made
(defvar *ifaces* (make-hash-table :test #'equal))
(defvar *iface-count* 0)
(defun iface (name) (or (gethash name *ifaces*) (error "There's no interface ~A" name)))
(defun iface-p* (name) (gethash name *ifaces*))
(defun is-a (x wanted) (loop (cond ((eq x wanted) (return t)) ((null x) (return nil)) (t (setq x (iface-above x))))))
(clrhash *ifaces*) (setq *iface-count* 0)
(dolist (x *interfaces*) (setf (gethash (first x) *ifaces*) (make-iface :name (first x) :kind (second x) :members (cdddr x) :number (prog1 *iface-count* (incf *iface-count*)))))
(dolist (x *interfaces*) (if (third x) (setf (iface-above (gethash (first x) *ifaces*)) (gethash (third x) *ifaces*))))
(defvar *types-by-name* (make-hash-table :test #'equal))	;what a name in the table means
(clrhash *types-by-name*)
(dolist (x *named-types*) (setf (gethash (car x) *types-by-name*) (cdr x)))
(dolist (x *enums*) (setf (gethash (car x) *types-by-name*) (cons :enum (cdr x))))
(dolist (x *callbacks*) (setf (gethash x *types-by-name*) (if (member x '("EventListener" "NodeFilter" "XPathNSResolver") :test #'string=) :object '(:callback))))
(dolist (x *dictionaries*) (setf (gethash (first x) *types-by-name*) (list :dictionary (first x))))

;;;; A thing: what a guest stands for, and what's kept with it
(defstruct (platform (:copier nil)) (mirror nil))	;what isn't a node, but has an object of its own too
(defstruct (card (:copier nil)) iface (listeners nil) (more nil))	;a guest's MORE. MORE: a plist
(defstruct (realm (:copier nil) (:constructor make-realm-struct)) engine protos makers own document window (host nil) (tasks nil) (timers nil) (clock 0) (version 0) (customs nil) (more nil))	;CUSTOMS: the page's own kinds of elements, once there are any: see custom.lisp. one engine's: PROTOS and MAKERS go by an interface's number
(defstruct (window (:include platform) (:copier nil)) (card nil) (event nil) (more nil))	;what the global object stands for
(defmacro this-realm () '(js:engine-host js:*engine*))
(defun card (x) (if (window-p x) (window-card x) (js:guest-more (mirror x))))
(defun card-now (x) (typecase x (node (if (node-mirror x) (js:guest-more (node-mirror x)) nil)) (window (window-card x)) (t (if (platform-mirror x) (js:guest-more (platform-mirror x)) nil))))	;NIL if it has none yet: then nobody has asked anything of it
(defmacro one-more (list key) `(setf (getf ,list ,key) (1+ (or (getf ,list ,key) 0))))	;counts in a property list. Not (incf (getf .. 0)): Heartwood before 2026-12-31 didn't mind the 0
(defmacro one-less (list key) `(setf (getf ,list ,key) (1- (or (getf ,list ,key) 0))))
(defun in-card (x key) (let ((c (card-now x))) (if c (getf (card-more c) key) nil)))
(defun (setf in-card) (new x key) (setf (getf (card-more (card x)) key) new))
(defmacro kept ((x key) make) (let ((c (gensym)) (v (gensym))) `(let* ((,c (card ,x)) (,v (getf (card-more ,c) ,key))) (or ,v (setf (getf (card-more ,c) ,key) ,make)))))	;the same one each time
(defun proto-for (iface) (svref (realm-protos (this-realm)) (iface-number iface)))
(defgeneric kind-of (x))			;what interface a thing of ours has
(defun new-guest (x iface &optional (proto (proto-for iface)))
  (let ((rules (iface-rules iface)) (shape (js:root-of proto)) (card (make-card :iface iface)))
    (own-members iface (if rules (js:make-exotic :shape shape :value x :more card :rules rules) (js:make-guest :shape shape :value x :more card)))))
(defun mirror (x)				;the object that scripts have for X
  (etypecase x
    (node (or (node-mirror x) (setf (node-mirror x) (new-guest x (iface (kind-of x))))))
    (platform (or (platform-mirror x) (setf (platform-mirror x) (if (eq x (realm-window (this-realm))) (js:our :global) (new-guest x (iface (kind-of x)))))))))
(defun thing-of (v) (cond ((js:guest-p v) (js:guest-value v)) ((eq v (js:our :global)) (realm-window (this-realm))) (t nil)))
(defun iface-of (v) (cond ((and (js:guest-p v) (card-p (js:guest-more v))) (card-iface (js:guest-more v))) ((eq v (js:our :global)) (iface "Window")) (t nil)))
(defun value-for (v iface)			;what V, a script's THIS or an argument, stands for, if it has that interface; else NIL
  (let ((x (iface-of v))) (if (and x (is-a x iface)) (thing-of v) nil)))

;;;; What a page's own kinds of elements are told. That waits until what a script has asked for is done: HTML, 4.13.7
(defvar *queue* nil)				;(elements), the last first, that have been told something in what's being done now; NIL if no script has asked for it
(defmacro with-reactions (&body body) `(call-with-reactions #'(lambda () ,@body)))
(defun call-with-reactions (f)
  (let* ((q (list nil)) (v (js:with-caught (e) (let ((*queue* q)) (funcall (the function f))) (progn (invoke-reactions q) (js:js-throw e))))) (if (car q) (invoke-reactions q)) v))
(defun reacting (f) (if f #'(lambda (&rest l) (if (realm-customs (this-realm)) (call-with-reactions #'(lambda () (apply (the function f) l))) (apply (the function f) l))) nil))
(defvar *reacting* '("Node" "Element" "Document" "DocumentFragment" "ShadowRoot" "CharacterData" "DocumentType" "Attr" "NamedNodeMap" "DOMTokenList" "DOMStringMap" "Range" "Selection" "CSSStyleDeclaration" "HTMLOptionsCollection" "CustomElementRegistry"))
(defun reacts-p (iface name)			;whether that may change the tree. Most names of what only looks say so
  (let ((k (iface-name iface)))
    (and (or (member k *reacting* :test #'string=) (and (> (length k) 7) (string= "Element" k :start2 (- (length k) 7)))) (not (member name '("click" "focus" "blur" "item" "contains" "closest" "matches" "submit" "requestSubmit") :test #'string=))
	 (notany #'(lambda (w) (and (> (length name) (length w)) (string= w name :end2 (length w)) (upper-case-p (char name (length w))))) '("get" "has" "query" "is" "lookup" "compare" "check" "report" "element" "scroll")))))

;;;; What's thrown
(defstruct (dom-exception (:include platform) (:copier nil)) (name "Error") (text ""))
(defmethod kind-of ((x dom-exception)) (declare (ignorable x)) "DOMException")
(defun refuse (name text &rest l) (js:js-throw (mirror (make-dom-exception :name name :text (apply #'format nil text l)))))
(defun bad-type (text &rest l) (js:bad-type "~A" (apply #'format nil text l)))

;;;; Strings. A script's have UTF-16's units, a document's have characters
(defun plain-string (s) (coerce s '(simple-array character (*))))
(defun js-text (s) (js:js-string (if (simple-string-p s) s (coerce s 'simple-string))))
(defun lisp-text (v) (js:lisp-string (js:to-text v)))
(defun key (name) (js:key-of-text (js-text name)))
(defun whole-text (v)				;a USVString: halves without their other half are replaced
  (let ((s (lisp-text v))) (if (some #'(lambda (c) (<= #xD800 (char-code c) #xDFFF)) s) (substitute-if (code-char #xFFFD) #'(lambda (c) (<= #xD800 (char-code c) #xDFFF)) s) s)))

;;;; From a script's values to ours. NIL is what's null, or wasn't given
(defun known-type (x)				;names looked up, all the way down
  (cond ((stringp x) (let ((y (gethash x *types-by-name*))) (cond (y (if (or (keywordp y) (and (consp y) (member (car y) '(:enum :dictionary :callback)))) y (known-type y))) ((gethash x *ifaces*)) (t :any))))
	((keywordp x) x)
	((iface-p x) x)
	(t (case (car x) ((:enum :dictionary :callback) x) (:or (cons :or (flat-union (mapcar #'known-type (cdr x))))) (t (cons (car x) (mapcar #'known-type (cdr x))))))))
(defun flat-union (l) (loop for x in l append (cond ((and (consp x) (eq (car x) :or)) (cdr x)) ((and (consp x) (eq (car x) :null) (consp (second x)) (eq (car (second x)) :or)) (cons '(:null :any) (cdr (second x)))) (t (list x)))))
(defun whole-number (v bits signed)
  (let ((i (js:to-integer v))) (let ((m (mod i (ash 1 bits)))) (if (> (abs i) (ash 1 1050)) 0 (if (and signed (>= m (ash 1 (1- bits)))) (- m (ash 1 bits)) m)))))
(defun number-type (type) (case type (:byte '(8 t)) (:octet '(8 nil)) (:short '(16 t)) (:unsigned-short '(16 nil)) (:long '(32 t)) (:unsigned-long '(32 nil)) (:long-long '(64 t)) (:unsigned-long-long '(64 nil)) (t nil)))
(defun finite-number (v) (let ((x (js:to-number v))) (if (and (floatp x) (or (/= x x) (> (abs x) most-positive-double-float))) (bad-type "That isn't a finite number") x)))
(defun as-number (v) (js:to-number v))
(defun given (v type)				;V as the known TYPE wants it
  (if (keywordp type)
    (case type
      (:any v) (:undefined nil) ((:domstring :cssomstring) (lisp-text v)) (:usvstring (whole-text v)) (:boolean (js:to-boolean v)) (:empty-for-null (if (eq v :null) "" (lisp-text v)))
      (:bytestring (let ((s (lisp-text v))) (if (some #'(lambda (c) (> (char-code c) 255)) s) (bad-type "A character is beyond 255") s)))
      ((:double :float) (finite-number v)) ((:unrestricted-double :unrestricted-float) (as-number v))
      (:object (if (js:obj-p v) v (bad-type "That should be an object")))
      (:uint8array v) (:arraybuffer v) (:symbol v) (:bigint v)
      (t (let ((n (number-type type))) (if n (if (typep v '(integer 0 127)) v (whole-number v (first n) (second n))) (error "What's ~S?" type)))))
    (if (iface-p type) (or (value-for v type) (bad-type "That isn't a ~A" (iface-name type)))
      (case (car type)
	(:null (if (js:nullish-p v) nil (given v (second type))))
	(:enum (let ((s (lisp-text v))) (if (member s (cdr type) :test #'string=) s (bad-type "~S isn't one of ~{~S~^, ~}" s (cdr type)))))
	(:callback (if (js:callable? v) v (bad-type "That should be a function")))
	(:dictionary (given-dictionary v (second type)))
	((:sequence :frozenarray :observablearray) (if (js:obj-p v) (mapcar #'(lambda (x) (given x (second type))) (js:iterator-list v)) (bad-type "That should be a sequence")))
	(:async_sequence v)
	(:record (if (js:obj-p v) (loop for k in (object-keys v) collect (cons (given k (second type)) (given (js:get-value v (js:to-key k)) (third type)))) (bad-type "That should be an object")))
	(:promise (if (js:promise-p v) v (let ((p (js:new-promise))) (js:resolve-promise p v) p)))
	(:clamp (let ((n (number-type (second type))) (x (js:to-number v))) (if (and (floatp x) (/= x x)) 0 (let ((lo (if (second n) (- (ash 1 (1- (first n)))) 0)) (hi (1- (ash 1 (if (second n) (1- (first n)) (first n)))))) (if (floatp x) (if (<= x lo) lo (if (>= x hi) hi (round x))) (max lo (min hi x)))))))
	(:within (let* ((n (number-type (second type))) (x (finite-number v)) (i (if (floatp x) (truncate x) x))) (if (<= (if (second n) (- (ash 1 (1- (first n)))) 0) i (1- (ash 1 (if (second n) (1- (first n)) (first n))))) i (bad-type "~A is out of range" i))))
	(:or (given-one-of v (cdr type)))
	(t (error "What's ~S?" type))))))
(defun object-keys (o) (js:iterator-list (js:js-call (js:get-value (js:get-value (js:our :global) (js:n "Object")) (js:n "keys")) :undefined o)))
(defun has-iterator (v) (and (js:obj-p v) (not (js:nullish-p (js:get-value v (js:sym-of :iterator))))))
(defun kind-in (l &rest kinds) (find-if #'(lambda (x) (and (consp x) (member (car x) kinds))) l))
(defun given-one-of (v l)
  (flet ((number-in () (find-if #'(lambda (x) (or (number-type x) (member x '(:double :float :unrestricted-double :unrestricted-float)) (and (consp x) (member (car x) '(:clamp :within))))) l)) (string-in () (or (find-if #'(lambda (x) (member x '(:domstring :usvstring :bytestring :cssomstring :empty-for-null))) l) (kind-in l :enum))))
    (cond ((and (js:nullish-p v) (kind-in l :null)) nil)
	  ((and (js:nullish-p v) (kind-in l :dictionary)) (given v (kind-in l :dictionary)))
	  ((and (eq v :undefined) (member :undefined l)) nil)
	  ((and (js:obj-p v) (let ((x (iface-of v))) (and x (or (dolist (y l nil) (let ((y (if (and (consp y) (eq (car y) :null)) (second y) y))) (if (and (iface-p y) (is-a x y)) (return (thing-of v))))) (if (and (member :any l) (not (string-in))) v nil))))))	;:ANY is also what's put for a kind that we haven't, such as TrustedScriptURL: then it's the text that's wanted
	  ((and (js:obj-p v) (or (member :arraybuffer l) (member :any l)) (js:bytes-of v)) v)
	  ((and (js:callable? v) (kind-in l :callback)) v)
	  ((and (js:obj-p v) (kind-in l :sequence :frozenarray) (has-iterator v)) (given v (kind-in l :sequence :frozenarray)))
	  ((and (js:obj-p v) (kind-in l :dictionary :record)) (given v (kind-in l :dictionary :record)))
	  ((and (js:obj-p v) (member :object l)) v)
	  ((and (or (eq v t) (null v)) (member :boolean l)) v)
	  ((and (js:js-number-p v) (number-in)) (given v (number-in)))
	  ((string-in) (given v (string-in))) ((number-in) (given v (number-in))) ((member :boolean l) (js:to-boolean v)) ((member :any l) v)
	  ((kind-in l :null) (given v (let ((x (second (kind-in l :null)))) (if (eq x :any) (bad-type "That's of none of the kinds that could be here") x)))) (t (bad-type "That's of none of the kinds that could be here")))))
(defvar *ready-dictionaries* (make-hash-table :test #'equal)) (clrhash *ready-dictionaries*)
(defun ready-dictionary (name)			;(key keyword type default required) .., the upper ones' first
  (or (gethash name *ready-dictionaries*)
      (let* ((x (assoc name *dictionaries* :test #'string=)) (above (if (second x) (ready-dictionary (second x)) nil)))
	(setf (gethash name *ready-dictionaries*)
	  (append above (mapcar #'(lambda (m) (list (first m) (intern (string-upcase (first m)) "KEYWORD") (known-type (second m)) (getf (cddr m) :default :none) (getf (cddr m) :required))) (sort (copy-list (third x)) #'string< :key #'first)))))))
(defun default-value (x type) (cond ((eq x :null) nil) ((eq x :undefined) (if (eq type :any) :undefined nil)) ((eq x :list) nil) ((eq x :empty) (given :undefined type)) (t x)))
(defun given-dictionary (v name)		;a plist with those that are there, or have a default
  (if (or (js:nullish-p v) (js:obj-p v)) nil (bad-type "That should be an object with options"))
  (loop for (name key type default required) in (ready-dictionary name)
	append (let ((x (if (js:nullish-p v) :undefined (js:get-value v (key name)))))
		 (cond ((not (eq x :undefined)) (list key (if (and (eq type :any) nil) x (given x type)))) (required (bad-type "~A is missing" name)) ((eq default :none) nil) (t (list key (if (and (eq type :any) (eq default :null)) :null (default-value default type))))))))

;;;; And back
(defun back (x type)				;X, ours, as a script sees it, TYPE being what it's said to be
  (cond
    ((keywordp type)
     (case type (:any (any-back x)) (:undefined :undefined) ((:domstring :usvstring :cssomstring :bytestring :empty-for-null) (js-text (or x ""))) (:boolean (if x t nil)) ((:object :arraybuffer :uint8array) (any-back x)) (t (cond ((null x) 0) ((integerp x) (if (typep x '(signed-byte 53)) x (float x 1d0))) ((typep x 'ratio) (float x 1d0)) (t (number-back x))))))
    ((iface-p type) (if (null x) :null (any-back x)))
    (t (case (car type) (:null (if (or (null x) (eq x :null)) (if (and (null x) (consp (second type)) (member :boolean (second type))) nil :null) (back x (second type)))) (:enum (js-text x)) ((:sequence :frozenarray :observablearray) (if (js:obj-p x) x (js:new-array (mapcar #'(lambda (y) (back y (second type))) x)))) (:promise x)
	     (:or (cond ((null x) (if (kind-in (cdr type) :null) :null (if (member :undefined (cdr type)) :undefined nil))) (t (any-back x)))) (t (any-back x))))))
(defun number-back (x) (if (and (floatp x) (= x x) (< (abs x) 1d15) (= x (ftruncate x)) (not (and (= x 0) (minusp (float-sign x))))) (values (truncate x)) (if (typep x 'double-float) x (if (floatp x) (float x 1d0) x))))
(defun any-back (x) (cond ((stringp x) (js-text x)) ((or (node-p x) (platform-p x)) (mirror x)) ((consp x) (js:new-array (mapcar #'any-back x))) ((typep x 'ratio) (float x 1d0)) (t x)))

;;;; What we have for each member
(defvar *ours* (make-hash-table :test #'equal))	;("Node" :get "nodeType") -> a function
(eval-when (:compile-toplevel :load-toplevel :execute)
(defun member-function (l)			;(ARGS . BODY): what's left out is NIL, and more than that is dropped
  (destructuring-bind (args &rest body) l
    (let ((rest (member '&rest args)) (more (gensym "MORE"))) `#'(lambda (,(or (car args) more) ,@(if (cdr args) (if (member '&optional args) (cdr args) (if (eq (cadr args) '&rest) (cdr args) (cons '&optional (cdr args)))) nil) ,@(if (or rest (null args)) nil `(&rest ,more))) (declare (ignorable ,(or (car args) more) ,@(if (or rest (null args)) nil (list more)))) ,@body))))
(defmacro define-members (iface &body l)	;(:get name (self) ..), (:set name (self new) ..), (:op name (self args) ..), (:new (args) ..), (:static name (self args) ..), and for what's like a list or a map :item :size :names :named :put-named :drop-named :put-item, :text, :pairs. After a name, more names are the same
  `(progn ,@(mapcar #'(lambda (x)
			(let* ((kind (car x)) (names (if (stringp (cadr x)) (cadr x) nil)) (l (if names (cddr x) (cdr x))))
			  (if (eq kind :new) `(setf (gethash '(,iface :new) *ours*) ,(member-function (cons (cons 'target (car l)) (cons '(declare (ignorable target)) (cdr l)))))
			    `(setf (gethash '(,iface ,kind ,@(if names (list names) nil)) *ours*) ,(member-function l)))))
		    l) ',iface)))
(defun ours (iface kind &optional name) (gethash (if name (list (iface-name iface) kind name) (list (iface-name iface) kind)) *ours*))
(defun ours-above (iface kind) (loop (if (null iface) (return nil)) (let ((f (ours iface kind))) (if f (return f)) (setq iface (iface-above iface)))))

;;;; Functions as the engine calls them
(defun self-for (this iface) (or (value-for (if (js:nullish-p this) (js:our :global) this) iface) (bad-type "Called on something that isn't a ~A" (iface-name iface))))
(defun ready-arguments (l) (mapcar #'(lambda (a) (list* (known-type (second a)) (cddr a))) l))	;(type . plist) ..
(defun least (l) (count-if #'(lambda (a) (not (or (getf (cdr a) :optional) (getf (cdr a) :rest)))) l))
(defun convert-all (l types)			;the arguments, as ours
  (let ((out nil))
    (loop
      (if (null types) (return (nreverse out)))
      (let* ((a (pop types)) (type (car a)))
	(cond ((getf (cdr a) :rest) (dolist (v l) (push (given v type) out)) (return (nreverse out)))
	      ((and (getf (cdr a) :optional) (or (null l) (eq (car l) :undefined)))
	       (if (and (null l) (not (some #'(lambda (a) (or (getf (cdr a) :default) (member :default (cdr a)))) (cons a types)))) (return (nreverse out)))
	       (pop l) (push (if (member :default (cdr a)) (default-value (getf (cdr a) :default) type) (if (eq type :any) :undefined (if (and (consp type) (eq (car type) :dictionary)) (given :undefined type) nil))) out))
	      ((and (eq type :boolean) (getf (cdr a) :optional) (not (member :default (cdr a)))) (push (if (js:to-boolean (pop l)) :yes :no) out))	;NIL is that it wasn't given
	      (t (push (given (pop l) type) out)))))))
(defun suits (v type)				;how well V goes with TYPE, to choose between functions of one name
  (cond ((iface-p type) (if (value-for v type) 3 nil)) ((and (consp type) (eq (car type) :null)) (if (js:nullish-p v) 3 (suits v (second type)))) ((and (consp type) (eq (car type) :or)) (let ((l (remove nil (mapcar #'(lambda (y) (suits v y)) (cdr type))))) (if l (reduce #'max l) nil)))
	((eq type :any) 1) ((eq type :boolean) (if (or (eq v t) (null v)) 3 1)) ((or (number-type type) (member type '(:double :float :unrestricted-double))) (if (js:js-number-p v) 3 1))
	((and (consp type) (eq (car type) :callback)) (if (js:callable? v) 3 nil)) ((and (consp type) (member (car type) '(:dictionary :record))) (if (or (js:obj-p v) (js:nullish-p v)) 2 nil)) ((and (consp type) (eq (car type) :sequence)) (if (has-iterator v) 3 nil)) ((eq type :object) (if (js:obj-p v) 2 nil))
	((js:js-string-p v) 3) (t 1)))
(defun choose (l given)				;of L, ((types least back) ..), the one that goes with GIVEN
  (if (null (cdr l)) (car l)
    (let ((best nil) (score -1) (n (length given)))
      (dolist (x l) (if (>= n (second x)) (let ((s (loop for v in given for a in (first x) sum (or (suits v (car a)) -100)))) (if (<= n (length (first x))) (incf s) nil) (if (> s score) (setq best x score s)))))
      (or best (car (sort (copy-list l) #'< :key #'second))))))
(defun promised (type f)			;what gives a promise doesn't throw
  (if (and (consp type) (eq (car type) :promise)) (js:with-caught (e) (funcall f) (let ((p (js:new-promise))) (js:settle p :rejected e) p)) (funcall f)))
(defun operation-code (iface name f all static)	;ALL: ((types least back) ..)
  (let* ((one (if (null (cdr all)) (car all) nil)) (types (first one)) (need (second one)) (to (third one)) (n (length types)))
    (flet ((few (need got) (bad-type "~A.~A needs ~D argument~:P, but has ~D" (iface-name iface) name need got)) (self (this) (if static nil (self-for this iface))))
      (cond
	((and one (= n 0)) #'(lambda (fn this &rest l) (declare (ignore fn l)) (promised to #'(lambda () (back (funcall (the function f) (self this)) to)))))
	((and one (= n 1) (= need 1) (null (cdar types))) (let ((type (caar types))) #'(lambda (fn this &optional (a nil a?) &rest l) (declare (ignore fn l)) (promised to #'(lambda () (let ((self (self this))) (if a? nil (few 1 0)) (back (funcall (the function f) self (given a type)) to)))))))
	(t #'(lambda (fn this &rest l) (declare (ignore fn))
	       (promised (third (car all)) #'(lambda () (let* ((l (all-given l)) (self (self this)) (x (choose all l))) (if (< (length l) (second x)) (few (second x) (length l))) (back (apply (the function f) self (convert-all l (first x))) (third x)))))))))))
(defun all-given (l) (js::all-given l 0))

;;;; Attributes that only show one of the element's
(defun reflected (iface name type extra)	;the two functions, or NIL if we can't
  (declare (ignore iface))
  (let* ((r (or (assoc :reflect extra) (if (some #'(lambda (k) (assoc k extra)) '(:reflectnonnegative :reflectpositive :reflectpositivewithfallback :reflectrange)) '(:reflect) nil))) (a (or (second r) (string-downcase name))) (url (assoc :reflecturl extra)) (default (second (assoc :reflectdefault extra))) (range (cdr (assoc :reflectrange extra))) (above-0 (or (assoc :reflectpositive extra) (assoc :reflectpositivewithfallback extra))) (not-below (assoc :reflectnonnegative extra)))
    (flet ((parsed (e) (let ((v (attribute e a))) (and v (whole-number-in v)))))
      (cond ((not (or r (assoc :reflectsetter extra) url)) nil)
	    ((and (not r) (not url)) (values nil #'(lambda (e v) (change-attribute e a (cond ((stringp v) v) (t (princ-to-string v)))))))
	    ((eq type :boolean) (values #'(lambda (e) (if (attribute e a) t nil)) #'(lambda (e v) (if v (change-attribute e a "") (drop-attribute e a)))))
	    ((member type '(:domstring :usvstring :empty-for-null)) (if (or url (and (eq type :usvstring) (member a '("href" "src" "cite" "action" "formaction" "data" "poster" "longdesc" "codebase") :test #'string=)))
							     (values #'(lambda (e) (let ((v (attribute e a))) (if v (or (absolute-address e v) v) ""))) #'(lambda (e v) (change-attribute e a v))) (values #'(lambda (e) (or (attribute e a) "")) #'(lambda (e v) (change-attribute e a v)))))
	    ((member type '(:long :unsigned-long))
	     (values #'(lambda (e) (let ((x (parsed e)) (d (or default (cond (above-0 1) (not-below -1) (t 0))))) (cond ((null x) d) (range (if (< x (first range)) (if (and (= x 0) nil) d (if (< x 0) d (first range))) (min x (second range)))) (above-0 (if (< 0 x 2147483648) x d)) ((or not-below (eq type :unsigned-long)) (if (<= 0 x 2147483647) x d)) ((<= -2147483648 x 2147483647) x) (t d))))
		     #'(lambda (e v) (cond ((and not-below (< v 0)) (refuse "IndexSizeError" "~D is below 0" v)) ((and (assoc :reflectpositive extra) (= v 0)) (refuse "IndexSizeError" "0 can't be set"))
					   (t (change-attribute e a (princ-to-string (if (and (eq type :unsigned-long) (or (> v 2147483647) (and above-0 (= v 0)))) (or default (if above-0 1 0)) v))))))))
	    ((equal type '(:null :domstring)) (values #'(lambda (e) (attribute e a)) #'(lambda (e v) (if v (change-attribute e a v) (drop-attribute e a)))))
	    ((and (iface-p type) (string= (iface-name type) "DOMTokenList")) (values #'(lambda (e) (token-list e a)) nil))
	    ((member type '(:double :unrestricted-double)) (values #'(lambda (e) (or default 0)) #'(lambda (e v) (change-attribute e a (lisp-text (js:to-text v))))))
	    (t nil)))))
(defun whole-number-in (s)			;HTML's rules for integers: blanks, a sign, digits, and whatever comes after
  (let ((i 0) (n (length s)) (sign 1))
    (loop (if (and (< i n) (member (char-code (char s i)) '(32 9 10 12 13))) (incf i) (return)))
    (if (and (< i n) (find (char s i) "+-")) (progn (if (char= (char s i) #\-) (setq sign -1)) (incf i)))
    (let ((from i)) (loop (if (and (< i n) (char<= #\0 (char s i) #\9)) (incf i) (return))) (if (= i from) nil (* sign (parse-integer s :start from :end i))))))

;;;; Members, ready to be put into an engine: (kind key-name code code-2 flags length)
(defun handler-type-p (x) (member x '("EventHandler" "OnErrorEventHandler" "OnBeforeUnloadEventHandler") :test #'equal))
(defun ready-members (iface)
  (let ((out nil) (seen nil))
    (dolist (m (iface-members iface))
      (case (first m)
	(:const (push (list :const (second m) (third m)) out))
	(:attribute
	 (destructuring-bind (name type &key only static extra) (cdr m)
	   (let* ((handler (handler-type-p type)) (known (known-type type)) (get (ours iface :get name)) (set (if (and only (not (ours iface :set name))) nil (ours iface :set name))) (free (assoc :legacyunforgeable extra)))
	     (if handler (let ((event (intern (string-upcase (subseq name 2)) "KEYWORD"))) (declare (ignorable event)) (setq get #'(lambda (x) (handler-of x (subseq name 2))) set (or set #'(lambda (x v) (setf (handler-of x (subseq name 2)) v))) known :any)))
	     (multiple-value-bind (g s) (reflected iface name known extra) (if get nil (setq get g)) (if (or set only) nil (setq set s)) (if (and set (not handler) (reacts-p iface name)) (setq set (reacting set))))
	     (let ((put (second (assoc :putforwards extra))))
	       (if get
		 (push (list (if static :static-accessor (if free :own :accessor)) name
			     #'(lambda (fn this &rest l) (declare (ignore fn l)) (back (funcall (the function get) (if static nil (self-for this iface))) known))
			     (cond (set (let ((quiet (and (consp known) (eq (car known) :enum)))) #'(lambda (fn this &optional (v :undefined v?) &rest l) (declare (ignore fn l)) (let ((self (if static nil (self-for this iface)))) (if v? nil (bad-type "A value is needed")) (if (and quiet (not (member (lisp-text v) (cdr known) :test #'string=))) nil (funcall (the function set) self (if handler v (given v known)))) :undefined))))
				   (put #'(lambda (fn this &optional (v :undefined) &rest l) (declare (ignore fn l)) (let ((x (back (funcall (the function get) (self-for this iface)) known))) (js:put-value x (key put) v t) :undefined)))
				   ((assoc :replaceable extra) #'(lambda (fn this &optional (v :undefined) &rest l) (declare (ignore fn l)) (js:put-own (if (js:nullish-p this) (js:our :global) this) (key name) v 7) :undefined)) (t nil)))
		       out))))))
	(:operation
	 (let* ((name (second m)) (static (getf (nthcdr 4 m) :static)) (key (cons name static)))	;Response.json isn't a response's json
	   (if (member key seen :test #'equal) nil
	     (progn (push key seen)
		    (let* ((all (remove-if-not #'(lambda (x) (and (eq (first x) :operation) (string= (second x) name) (eq (getf (nthcdr 4 x) :static) static))) (iface-members iface))) (f (ours iface (if static :static :op) name)) (l (mapcar #'(lambda (x) (let ((a (ready-arguments (fourth x)))) (list a (least a) (known-type (third x))))) all)))
		      (if (and f (not static) (reacts-p iface name)) (setq f (reacting f)))
		      (if f (push (list (if static :static (if (assoc :legacyunforgeable (getf (nthcdr 4 m) :extra)) :own-method :method)) name (operation-code iface name f l static) (reduce #'min (mapcar #'second l))) out)))))))
	(:text (let ((get (or (ours iface :text) (and (second m) (or (ours iface :get (second m)) (reflected iface (second m) :usvstring (getf (cdr (assoc-attribute iface (second m))) :extra))))))) (if get (push (list :method "toString" #'(lambda (fn this &rest l) (declare (ignore fn l)) (js-text (or (funcall (the function get) (self-for this iface)) ""))) 0) out))))
	(:iterable (push (list :iterable) out)) (:pairs (if (ours iface :pairs) (push (list :pairs (known-type (second m)) (known-type (third m))) out))) (:setlike (if (ours iface :pairs) (push (list :pairs (known-type (second m)) (known-type (second m)) t) out)))
	(:getter (if (and (member (car (third (car (last m 1)))) '(nil)) nil) nil))))
    (if (and (ours iface :item) (ours iface :size) (not (find :iterable out :key #'first))) (push (list :list) out))
    (nreverse out)))
(defun assoc-attribute (iface name) (let ((m (find-if #'(lambda (m) (and (eq (first m) :attribute) (string= (second m) name))) (iface-members iface)))) (cddr m)))
(defun type-of-member (iface kind) (loop (if (null iface) (return :any)) (let ((m (find kind (iface-members iface) :key #'first))) (if m (return (known-type (second m)))) (setq iface (iface-above iface)))))

;;; what's like a list or a map
(defun make-rules-for (iface)
  (let* ((item (ours-above iface :item)) (size (ours-above iface :size)) (named (ours-above iface :named)) (names (ours-above iface :names)) (put-item (reacting (ours-above iface :put-item))) (put-named (reacting (ours-above iface :put-named))) (drop-named (reacting (ours-above iface :drop-named))) (over (string= (iface-name iface) "DOMStringMap")) (quiet (or (string= (iface-name iface) "HTMLCollection") (string= (iface-name iface) "HTMLFormControlsCollection") (string= (iface-name iface) "NamedNodeMap") (string= (iface-name iface) "HTMLOptionsCollection"))) (map (or named put-named)))
    (if (not (or item named)) nil
      (labels ((name-of-key (k) (if (js:sym-p k) nil (if (js:index? k) (if item nil (princ-to-string k)) (js:lisp-string (js:name-text k)))))
	       (free (o k) (or over (not (js:has-property (js:proto-of o) k)))))
	(js:make-rules
	  :named (and map t)
	  :own #'(lambda (o k)
		   (let ((x (js:guest-value o)))
		     (cond ((and item (js:index? k)) (if (< k (funcall size x)) (values (if put-item 7 6) (any-back (funcall item x k))) nil))
			   ((and named (not (js:sym-p k))) (let ((name (name-of-key k))) (if (and name (free o k)) (let ((v (funcall named x name))) (if v (values (if put-named 7 (if quiet 4 6)) (any-back v)) nil)) nil))) (t nil))))
	  :put #'(lambda (o k v)
		   (let ((x (js:guest-value o)))
		     (cond ((and item (js:index? k)) (if put-item (progn (funcall put-item x k v) t) nil))
			   ((and named (not (js:sym-p k))) (let ((name (name-of-key k))) (if put-named (if (free o k) (progn (funcall put-named x name (lisp-text v)) t) :no) (if (and (free o k) (funcall named x name)) nil :no)))) (t :no))))
	  :delete #'(lambda (o k)
		      (let ((x (js:guest-value o)))
			(cond ((and item (js:index? k)) (>= k (funcall size x))) ((and named (not (js:sym-p k)) (free o k) (funcall named x (name-of-key k))) (if drop-named (progn (funcall drop-named x (name-of-key k)) t) nil)) (t :no))))
	  :keys #'(lambda (o) (let ((x (js:guest-value o))) (append (if item (loop for i below (funcall size x) collect i) nil) (if names (loop for name in (funcall names x) if (free o (key name)) collect (key name)) nil)))))))))

;;;; One engine's
(defun put-method (o name code length &optional (flags 7)) (js:put-own o (key name) (js:native (js-text name) length code) flags))
(defun put-accessor (o name get set &optional (flags 14)) (js:put-own o (key name) (cons (js:native (js-text (concatenate 'string "get " name)) 0 get) (if set (js:native (js-text (concatenate 'string "set " name)) 1 set) nil)) flags))
(defmacro borrowed (o from name to) `(let ((to ,to)) (js:put-own ,o to (js:get-value (js:our ,from) (key ,name)) (if (js:sym-p to) 5 7))))
(defun install-members (iface proto maker)
  (dolist (m (iface-ready iface))
    (destructuring-bind (kind &optional name code more) m
      (ecase kind
	(:none nil)
	(:const (js:put-own proto (key name) code 2) (if maker (js:put-own maker (key name) code 2)))
	(:accessor (put-accessor proto name code more)) (:static-accessor (put-accessor maker name code more)) (:method (put-method proto name code more)) (:static (put-method maker name code more))
	((:own :own-method) nil)		;each object has it itself: see OWN-MEMBERS
	(:list (borrowed proto :array "values" (js:sym-of :iterator)))
	(:iterable (borrowed proto :array "values" (js:sym-of :iterator)) (dolist (x '("entries" "keys" "values" "forEach")) (borrowed proto :array x (key x))))
	(:pairs (install-pairs iface proto name code) (if more (js:put-own proto (js:sym-of :iterator) (js:get-value proto (key "values")) 5)))))))	;MORE: it's a set
(defun own-members (iface o)			;those that an object has itself, not by its prototype: the same functions for all
  (let ((l (svref (realm-own (this-realm)) (iface-number iface))))
    (if (eq l :not-yet) (setf l (loop for x = iface then (iface-above x) while x append (loop for m in (iface-ready x) if (eq (first m) :own) collect (list (key (second m)) (cons (js:native (js-text (concatenate 'string "get " (second m))) 0 (third m)) (if (fourth m) (js:native (js-text (concatenate 'string "set " (second m))) 1 (fourth m)) nil)) 10) else if (eq (first m) :own-method) collect (list (key (second m)) (js:native (js-text (second m)) (fourth m) (third m)) 2))) (svref (realm-own (this-realm)) (iface-number iface)) l))
    (dolist (x l o) (js:put-own o (first x) (second x) (third x)))))
(defun install-pairs (iface proto a b)
  (let ((pairs (ours iface :pairs)))
    (labels ((made (kind) #'(lambda (fn this &rest l) (declare (ignore fn l))
			      (let ((self (self-for this iface)) (i 0))
				(js:make-guest :shape (js:root-of (steps-proto iface))
				  :value #'(lambda () (let ((x (nth i (funcall pairs self)))) (incf i) (if x (values (ecase kind (:entries (js:new-array (list (back (car x) a) (back (cdr x) b)))) (:keys (back (car x) a)) (:values (back (cdr x) b))) t) (values :undefined nil)))))))))
      (put-method proto "entries" (made :entries) 0) (put-method proto "keys" (made :keys) 0) (put-method proto "values" (made :values) 0) (js:put-own proto (js:sym-of :iterator) (js:get-value proto (key "entries")) 5)
      (put-method proto "forEach" #'(lambda (fn this &optional (f :undefined) (to :undefined) &rest l) (declare (ignore fn l)) (let ((self (self-for this iface)) (i 0)) (if (js:callable? f) nil (bad-type "forEach needs a function")) (loop (let ((x (nth i (funcall pairs self)))) (if (null x) (return :undefined)) (js:js-call f to (back (cdr x) b) (back (car x) a) this) (incf i))))) 1))))
(defun steps-proto (iface)			;what the iterators of a map have above them
  (let ((k (iface-name iface)) (l (getf (realm-more (this-realm)) :pair-steps)))
    (or (cdr (assoc k l :test #'string=))
	(let ((o (js:new-object (js:our :iterator))))
	  (js:put-own o (js:sym-of :to-string-tag) (js-text (concatenate 'string k " Iterator")) 4)
	  (put-method o "next" #'(lambda (fn this &rest l) (declare (ignore fn l)) (if (and (js:guest-p this) (functionp (js:guest-value this))) (multiple-value-bind (v more) (funcall (js:guest-value this)) (let ((r (js:new-object))) (js:put-own r (js:n "value") v) (js:put-own r (js:n "done") (not more)) r)) (bad-type "That isn't an iterator"))) 0)
	  (push (cons k o) (getf (realm-more (this-realm)) :pair-steps)) o))))
(defun html-kind-p (iface) (let ((k (iface-name iface))) (and (> (length k) 10) (string= "HTML" k :end2 4) (string= "Element" k :start2 (- (length k) 7)) (string/= k "HTMLUnknownElement"))))
(defun make-maker (iface proto above)
  (let* ((name (iface-name iface)) (f (ours iface :new)) (all (loop for m in (iface-members iface) if (eq (first m) :constructor) collect (let ((a (ready-arguments (second m)))) (list a (least a) nil))))
	 (making #'(lambda (target &rest l)
		     (if (and (null f) (html-kind-p iface)) (construct-element iface target) (if f (let* ((l (all-given l)) (x (choose all l)))
			     (if (< (length l) (second x)) (bad-type "new ~A needs ~D argument~:P, but has ~D" name (second x) (length l)))
			     (let ((v (apply (the function f) target (convert-all l (first x)))))
			       (if (js:obj-p v) v
				 (let* ((p (js:get-value target (js:n "prototype"))) (g (new-guest v iface (if (js:obj-p p) p proto)))) (if (node-p v) (setf (node-mirror v) g) (setf (platform-mirror v) g)) g))))
		       (bad-type "Illegal constructor")))))
	 (maker (js:native (js-text name) (if all (reduce #'min (mapcar #'second all)) 0) #'(lambda (fn this &rest l) (declare (ignore fn this l)) (bad-type "~A can only be called with new" name)) making)))
    (if above (js:set-proto maker above)) (js:put-own maker (js:n "prototype") proto 0) (js:put-own proto (js:n "constructor") maker 5) maker))
(defun install-interfaces (realm)		;in the realm's engine
  (let ((protos (make-array *iface-count* :initial-element nil)) (makers (make-array *iface-count* :initial-element nil)) (global (js:our :global)))
    (setf (realm-protos realm) protos (realm-makers realm) makers (realm-own realm) (make-array *iface-count* :initial-element :not-yet))
    (labels ((install (x)
	       (or (svref protos (iface-number x))
		   (let* ((above (iface-above x)) (up (if above (install above) nil)) (proto (js:new-object (cond (up up) ((string= (iface-name x) "DOMException") (js:our :error)) (t nil)))))
		     (if (iface-ready x) nil (setf (iface-ready x) (or (ready-members x) '((:none))) (iface-rules x) (make-rules-for x)))
		     (setf (svref protos (iface-number x)) proto)
		     (let ((maker (if (eq (iface-kind x) :interface) (make-maker x proto (if above (svref makers (iface-number above)) nil)) nil)))
		       (setf (svref makers (iface-number x)) maker) (js:put-own proto (js:sym-of :to-string-tag) (js-text (iface-name x)) 4) (install-members x proto maker)
		       (if (and maker (wanted-p x)) (js:put-own global (key (iface-name x)) maker 5)))
		     proto))))
      (maphash #'(lambda (name x) (declare (ignore name)) (install x)) *ifaces*))))
(defvar *shown* (make-hash-table :test #'equal))	;the interfaces that a script can see by name: those of which we have something
(defun wanted-p (x) (or (gethash (iface-name x) *shown*) (ours x :new) (some #'(lambda (m) (not (member (first m) '(:const :none)))) (iface-ready x))))
(defun show-interfaces (&rest l) (dolist (x l) (setf (gethash x *shown*) t)))

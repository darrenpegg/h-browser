;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; Elements of a page's own kinds: how one is defined, made, and told what happens to it, and what it may do inside. Written from the HTML standard, 4.13 and 8.1.9.2, and the DOM standard, 4.9 (WHATWG). Ours.
;;; Scoped registries aren't here: there's one, the window's.
(in-package "WEB-OBJECTS")

(defstruct (kind (:copier nil)) name local maker observed calls (stack nil) form no-internals no-shadow)	;LOCAL: the element's name, which is another than NAME for a <button is="..">. CALLS: a plist of a script's functions. STACK: elements that are being made into this, the last first; :DONE once the script has said super()
(defstruct (registry (:include platform) (:copier nil)) (kinds nil) (names (make-hash-table :test #'equal)) (busy nil) (promises nil)) (defmethod kind-of ((x registry)) (declare (ignorable x)) "CustomElementRegistry")
(defun the-registry () (let ((r (this-realm))) (or (getf (realm-more r) :registry) (setf (getf (realm-more r) :registry) (make-registry)))))
(defun custom-for (e) (or (element-custom e) (setf (element-custom e) (make-custom))))
(defun customized-p (e) (let ((c (element-custom e))) (and c (eq (custom-state c) :custom))))
(defun failed-p (e) (let ((c (element-custom e))) (and c (eq (custom-state c) :failed) (null (custom-is c)))))
(defun meant-for (e)				;the kind that E is, or is to be; or NIL
  (let ((r (realm-customs (this-realm))) (is (and (element-custom e) (custom-is (element-custom e)))))
    (if (and r (html-element-p e) (or is (null (element-tag e))))
      (let ((local (local-name e)))
	(flet ((find-it (name) (let ((k (gethash name (registry-names r)))) (if (and k (string= (kind-local k) local)) k nil)))) (or (find-it local) (and is (find-it is)))))
      nil)))
(defun inert-p (n) (let ((top (node-top n))) (and (fragment-p top) (not (shadow-root-p top)) (fragment-host top) t)))	;in a template's contents
(defun ours-p (e) (and (eq (owner-document e) (realm-document (this-realm))) (not (inert-p e))))

;;;; Telling them
(defvar *moving* nil)				;by moveBefore: it's never out of the page
(defun react (e what)				;WHAT: a kind, to be made into that, or (function argument ..)
  (let ((c (custom-for e)) (more (realm-more (this-realm)))) (declare (ignorable more))
    (setf (custom-queue c) (append (custom-queue c) (list what)))
    (if *queue* (push e (car *queue*))
      (let ((r (this-realm)))			;nobody's script has asked for what happens: it's told when there's time
	(push e (getf (realm-more r) :reacting))
	(if (getf (realm-more r) :reacting-now) nil
	  (progn (setf (getf (realm-more r) :reacting-now) t)
		 (js:add-job #'(lambda () (let ((*running* (1+ *running*))) (loop (let ((l (reverse (getf (realm-more r) :reacting)))) (if (null l) (return)) (setf (getf (realm-more r) :reacting) nil) (mapc #'run-reactions l)))) (setf (getf (realm-more r) :reacting-now) nil)))))))))
(defun invoke-reactions (q) (mapc #'run-reactions (reverse (car q))))
(defun run-reactions (e)
  (let ((c (custom-for e)))
    (loop (let ((x (pop (custom-queue c)))) (cond ((null x) (return)) ((kind-p x) (from-outside (upgrade e x))) (t (from-outside (js:js-apply (car x) (mirror e) (cdr x)))))))))
(defun custom-told (e what &rest l)
  (let* ((c (element-custom e)) (k (and c (custom-definition c))) (f (and k (getf (kind-calls k) what)))) (if f (react e (cons f l)))))
(defun custom-attribute (e n old new)		;it's NEW now
  (if (customized-p e)
    (progn (tell-attribute e n old new)
	   (if (and (form-custom-p e) (null (name-space n))) (let ((s (name-local n))) (cond ((string= s "disabled") (look-at-disabled e)) ((string= s "form") (look-at-form e))))))))
(defun tell-attribute (e n old new)
  (let ((k (custom-definition (element-custom e))))
    (if (and k (getf (kind-calls k) :attribute) (member (name-local n) (kind-observed k) :test #'string=))
      (custom-told e :attribute (js-text (name-local n)) (if old (js-text old) :null) (if new (js-text new) :null) (let ((s (space-text (name-space n)))) (if s (js-text s) :null))))))
(defun try-upgrade (e) (let ((k (meant-for e))) (if (and k (eq (custom-state (custom-for e)) :undefined)) (react e k))))
(defun upgrade-all (n) (dolist (x (nodes-in n)) (if (element-p x) (try-upgrade x))))
(defun customs-came (l)				;L: what has been put somewhere
  (if (and l (connected-p (car l)))
    (let ((here (in-page-p (car l)))) (dolist (n l) (dolist (x (all-nodes-in n)) (if (element-p x) (if (customized-p x) (progn (custom-told x (if (and *moving* (getf (kind-calls (custom-definition (element-custom x))) :moved)) :moved :connected)) (look-at-form x) (look-at-disabled x)) (if here (try-upgrade x)))))))
    (dolist (n l) (dolist (x (all-nodes-in n)) (if (element-p x) (progn (look-at-form x) (look-at-disabled x)))))))
(defun customs-gone (n told) (dolist (x (all-nodes-in n)) (if (and (element-p x) (customized-p x)) (progn (if (and told (not (and *moving* (getf (kind-calls (custom-definition (element-custom x))) :moved)))) (custom-told x :disconnected)) (look-at-form x) (look-at-disabled x)))))
(defun look-at-controls () (let ((r (realm-customs (this-realm)))) (if (and r (some #'kind-form (registry-kinds r))) (dolist (x (all-nodes-in (realm-document (this-realm)))) (if (and (element-p x) (form-custom-p x)) (progn (look-at-form x) (look-at-disabled x)))))))	;a form or a fieldset's legend isn't where it was
(defun customs-adopted (n from to) (dolist (x (all-nodes-in n)) (if (and (element-p x) (customized-p x)) (custom-told x :adopted (mirror from) (mirror to)))))

;;;; Making one
(defun upgrade (e k)				;E, that's there already, into a K
  (let ((c (custom-for e)) (fine nil))
    (if (eq (custom-state c) :undefined)
      (progn
	(setf (custom-definition c) k (custom-state c) :failed)
	(loop for (n v) on (node-attributes e) by #'cddr do (tell-attribute e n nil v))
	(if (connected-p e) (custom-told e :connected))
	(push e (kind-stack k))
	(unwind-protect
	  (progn
	    (if (and (kind-no-shadow k) (element-shadow e)) (refuse "NotSupportedError" "It has a shadow root, and it doesn't want one"))
	    (setf (custom-state c) :precustomized)
	    (if (eq (js:js-construct (kind-maker k) nil) (mirror e)) nil (bad-type "The constructor gave another element"))
	    (setq fine t))
	  (pop (kind-stack k)) (if fine nil (setf (custom-definition c) nil (custom-queue c) nil (custom-state c) :failed)))
	(if (kind-form k) (progn (setf (custom-control c) t) (look-at-form e) (look-at-disabled e)))
	(setf (custom-state c) :custom) (changed :attribute e)))))
(defun html-kind (name) (let ((tag (element-tag (web-document::element-of (plain-name name) :html nil)))) (or (gethash tag *html-ifaces*) (if (member name *plain-tags* :test #'string=) "HTMLElement" "HTMLUnknownElement"))))
(defun construct-element (iface target)		;what super() does: a new element, or the one that's being made into this
  (let* ((r (realm-customs (this-realm))) (k (and r (not (eq target (svref (realm-makers (this-realm)) (iface-number iface)))) (find target (registry-kinds r) :key #'kind-maker))))
    (if (null k) (bad-type "Illegal constructor"))
    (if (string= (iface-name iface) (if (string= (kind-name k) (kind-local k)) "HTMLElement" (html-kind (kind-local k)))) nil (bad-type "~A isn't what ~A should extend" (iface-name iface) (kind-name k)))
    (let* ((p (js:get-value target (js:n "prototype"))) (proto (if (js:obj-p p) p (proto-for iface))) (e (car (kind-stack k))))
      (cond ((null (kind-stack k))
	     (let ((e (web-document::element-of (plain-name (kind-local k)) :html nil)))
	       (setf (element-custom e) (make-custom :state :custom :definition k :control (and (kind-form k) t) :is (if (string= (kind-name k) (kind-local k)) nil (kind-name k))) (node-mirror e) (new-guest e iface proto)) (node-mirror e)))
	    ((eq e :done) (bad-type "It has been made already"))
	    (t (js:set-proto (mirror e) proto) (setf (car (kind-stack k)) :done) (mirror e))))))
(defmacro with-no-writing (&body body) `(let ((r (this-realm))) (unwind-protect (progn (one-more (realm-more r) :no-writing) ,@body) (one-less (realm-more r) :no-writing))))
(defun born (d e is at-once)			;E has just been made in D: it, or what the page's constructor makes instead
  (if is (setf (custom-is (custom-for e)) is))
  (let ((k (if (eq d (realm-document (this-realm))) (meant-for e) nil)))
    (cond ((null k) e)
	  ((not at-once) (react e k) e)
	  ((string/= (kind-name k) (kind-local k)) (js:with-caught (v) (let ((*running* (1+ *running*))) (upgrade e k)) (report-exception v)) e)
	  (t (js:with-caught (v)
	       (let* ((g (let ((*running* (1+ *running*))) (js:js-construct (kind-maker k) nil))) (n (thing-of g)))
		 (if (and n (element-p n) (html-element-p n)) nil (bad-type "The constructor gave something else than an element"))
		 (if (or (node-attributes n) (node-first n) (node-parent n) (not (eq (owner-document n) d)) (string/= (local-name n) (local-name e))) (refuse "NotSupportedError" "A new element has no attributes, children or parent, and its own name"))
		 (if (name-prefix (node-name e)) (setf (web-document::node-name n) (node-name e))) n)
	       (progn (report-exception v) (setf (custom-state (custom-for e)) :failed (custom-definition (custom-for e)) nil (node-mirror e) nil) e))))))
(defun is-given (options) (if (consp options) (getf options :is) nil))
(defun no-shadow-p (e) (let ((k (and (html-element-p e) (meant-for e)))) (and k (kind-no-shadow k))))
;;; the HTML reader has one
(defun element-made (e)				;it isn't in the tree yet
  (if (null (meant-for e)) e
    (let ((given (node-attributes e)))
      (read-on (this-realm)) (after-script) (setf (node-attributes e) nil)
      (with-reactions
	(let ((n (with-no-writing (born (realm-document (this-realm)) e nil t))))
	  (loop for (a v) on given by #'cddr do (put-under n a v)) (if (node-parent n) (take-out n)) n)))))
(defun element-read (e)				;now it is
  (if (and (element-custom e) (realm-customs (this-realm))) (progn (read-on (this-realm)) (with-reactions (customs-came (list e)))))
  (if (member (element-tag e) '(:iframe :frame :object :img :link)) (came-in e)))

;;;; Defining
(defun strings-in (maker name) (let ((v (js:get-value maker (key name)))) (if (eq v :undefined) nil (given v '(:sequence :domstring)))))
(defun functions-in (proto l) (loop for (key name) in l append (let ((f (js:get-value proto (key name)))) (cond ((eq f :undefined) nil) ((js:callable? f) (list key f)) (t (bad-type "~A should be a function" name))))))
(defun define-kind (r name maker extends)
  (if (js::constructor? maker) nil (bad-type "That can't be used with new"))
  (if (element-kind-name-p name) nil (refuse "SyntaxError" "~S can't be an element's name: it needs small letters and a dash" name))
  (if (or (gethash name (registry-names r)) (find maker (registry-kinds r) :key #'kind-maker)) (refuse "NotSupportedError" "~A is defined already" name))
  (if (and extends (or (element-kind-name-p extends) (string= (html-kind extends) "HTMLUnknownElement"))) (refuse "NotSupportedError" "~S can't be extended" extends))
  (if (registry-busy r) (refuse "NotSupportedError" "Another is being defined"))
  (let ((k (make-kind :name name :local (or extends name) :maker maker)))
    (setf (registry-busy r) t)
    (unwind-protect
      (let ((proto (js:get-value maker (js:n "prototype"))))
	(if (js:obj-p proto) nil (bad-type "Its prototype isn't an object"))
	(setf (kind-calls k) (functions-in proto '((:connected "connectedCallback") (:disconnected "disconnectedCallback") (:moved "connectedMoveCallback") (:adopted "adoptedCallback") (:attribute "attributeChangedCallback"))))
	(if (getf (kind-calls k) :attribute) (setf (kind-observed k) (strings-in maker "observedAttributes")))
	(let ((l (strings-in maker "disabledFeatures"))) (setf (kind-no-internals k) (member "internals" l :test #'string=) (kind-no-shadow k) (member "shadow" l :test #'string=)))
	(if (js:to-boolean (js:get-value maker (key "formAssociated"))) (setf (kind-form k) t (kind-calls k) (append (kind-calls k) (functions-in proto '((:form "formAssociatedCallback") (:reset "formResetCallback") (:disabled "formDisabledCallback") (:restore "formStateRestoreCallback")))))))
      (setf (registry-busy r) nil))
    (push k (registry-kinds r)) (setf (gethash name (registry-names r)) k (realm-customs (this-realm)) r)
    (dolist (x (all-nodes-in (realm-document (this-realm)))) (if (and (element-p x) (eq (meant-for x) k)) (react x k)))
    (let ((p (assoc name (registry-promises r) :test #'string=))) (if p (progn (setf (registry-promises r) (remove p (registry-promises r))) (js:resolve-promise (cdr p) maker))))
    nil))
(define-members "CustomElementRegistry" (:op "define" (r name maker options) (with-reactions (define-kind r name maker (getf options :extends)))) (:op "get" (r name) (let ((k (gethash name (registry-names r)))) (if k (kind-maker k) :undefined)))
  (:op "getName" (r maker) (let ((k (find maker (registry-kinds r) :key #'kind-maker))) (if k (kind-name k) nil))) (:op "upgrade" (r n) (declare (ignore r)) (if (ours-p n) (dolist (x (all-nodes-in n)) (if (element-p x) (try-upgrade x)))))
  (:op "whenDefined" (r name)
    (if (element-kind-name-p name) nil (refuse "SyntaxError" "~S can't be an element's name" name))
    (let ((k (gethash name (registry-names r)))) (if k (let ((p (js:new-promise))) (js:resolve-promise p (kind-maker k)) p) (or (cdr (assoc name (registry-promises r) :test #'string=)) (let ((p (js:new-promise))) (push (cons name p) (registry-promises r)) p))))))
(define-members "Window" (:get "customElements" (w) (declare (ignore w)) (the-registry)))

;;;; What one may do inside: ElementInternals
(defstruct (internals (:include platform) (:copier nil)) element (value nil) (flags nil) (message "") (form nil) (disabled nil) (said nil) (shadow nil) states) (defmethod kind-of ((x internals)) (declare (ignorable x)) "ElementInternals")	;SAID: a plist by attributes' names, for those who can't see. SHADOW: the shadow root it had before, which isn't told of. STATES: see below
(defstruct (state-set (:include platform) (:copier nil)) element) (defmethod kind-of ((x state-set)) (declare (ignorable x)) "CustomStateSet")
(defun internals-for (e) (let ((c (custom-for e))) (or (custom-internals c) (setf (custom-internals c) (make-internals :element e :states (make-state-set :element e))))))
(defun form-custom-p (e) (let ((c (element-custom e))) (and c (custom-control c))))
(defun look-at-form (e)				;whether it's another form's now
  (if (form-custom-p e) (let ((i (internals-for e)) (f (form-owner e))) (if (eq f (internals-form i)) nil (progn (setf (internals-form i) f) (custom-told e :form (if f (mirror f) :null)))))))
(defun look-at-disabled (e) (if (form-custom-p e) (let ((i (internals-for e)) (d (disabled-now-p e))) (if (eq d (internals-disabled i)) nil (progn (setf (internals-disabled i) d) (custom-told e :disabled d))))
			      (if (tag= e :fieldset) (dolist (x (all-nodes-in e)) (if (and (element-p x) (form-custom-p x)) (look-at-disabled x))))))
(defun internals-faults (i) (internals-flags i))
(defun custom-entries (e name) (let ((v (internals-value (internals-for e)))) (cond ((form-data-p v) (form-data-list v)) ((or (null v) (null name) (string= name "")) nil) (t (list (cons name v))))))
(defun its-form-element (i) (let* ((e (internals-element i)) (k (custom-definition (custom-for e)))) (if (and k (kind-form k)) e (refuse "NotSupportedError" "It isn't for a form"))))
(defvar *flag-names* '(:valuemissing :missing :typemismatch :type :patternmismatch :pattern :toolong :long :tooshort :short :rangeunderflow :below :rangeoverflow :above :stepmismatch :step :badinput :bad :customerror :custom))
(define-members "HTMLElement"
  (:op "attachInternals" (e)
    (let* ((c (element-custom e)) (k (and (not (and c (custom-is c))) (meant-for e))))
      (if (or (null k) (kind-no-internals k) (getf (card-more (card e)) :attached) (null c) (not (member (custom-state c) '(:custom :precustomized)))) (refuse "NotSupportedError" "A ~A can't have that" (local-name e)))
      (setf (in-card e :attached) t) (let ((i (internals-for e))) (setf (internals-shadow i) (element-shadow e)) i))))
(define-members "ElementInternals" (:get "shadowRoot" (i) (if (internals-shadow i) nil (element-shadow (internals-element i)))) (:get "form" (i) (form-owner (its-form-element i))) (:get "labels" (i) (labels-of (its-form-element i)))
  (:op "setFormValue" (i v) (its-form-element i) (setf (internals-value i) (if (form-data-p v) (make-form-data :list (copy-list (form-data-list v))) v)) nil)
  (:op "setValidity" (i flags message anchor)
    (let ((e (its-form-element i)) (l (loop for (k v) on flags by #'cddr if (and v (getf *flag-names* k)) collect (getf *flag-names* k))))
      (if (and l (or (null message) (string= message ""))) (bad-type "What's wrong has to be said"))
      (if (and anchor (not (inside-with-hosts-p anchor e))) (refuse "NotFoundError" "That isn't in it"))
      (setf (internals-flags i) l (internals-message i) (if l message "")) nil))
  (:get "willValidate" (i) (validates-p (its-form-element i))) (:get "validity" (i) (let ((e (its-form-element i))) (kept (e :validity) (make-validity :element e)))) (:get "validationMessage" (i) (its-form-element i) (internals-message i))
  (:op "checkValidity" (i) (valid-now-p (its-form-element i))) (:op "reportValidity" (i) (valid-now-p (its-form-element i))) (:get "states" (i) (internals-states i)))
(dolist (m (iface-members (iface "ElementInternals")))	;role and aria-...: nobody reads them yet, but they're kept
  (if (and (eq (first m) :attribute) (or (string= (second m) "role") (eql 0 (search "aria" (second m)))))
    (let ((name (second m))) (setf (gethash (list "ElementInternals" :get name) *ours*) #'(lambda (i &rest l) (declare (ignore l)) (getf (internals-said i) name)) (gethash (list "ElementInternals" :set name) *ours*) #'(lambda (i v &rest l) (declare (ignore l)) (setf (internals-said i) (list* name v (loop for (k x) on (internals-said i) by #'cddr if (not (eq k name)) append (list k x)))))))))
(defmacro states-of (x) `(custom-states (custom-for (state-set-element ,x))))
(defun states-changed (x) (changed :attribute (state-set-element x)))
(define-members "CustomStateSet" (:get "size" (x) (length (states-of x))) (:op "has" (x s) (and (member s (states-of x) :test #'string=) t)) (:op "add" (x s) (if (member s (states-of x) :test #'string=) nil (progn (setf (states-of x) (append (states-of x) (list s))) (states-changed x))) x)
  (:op "delete" (x s) (if (member s (states-of x) :test #'string=) (progn (setf (states-of x) (remove s (states-of x) :test #'string=)) (states-changed x) t) nil)) (:op "clear" (x) (if (states-of x) (progn (setf (states-of x) nil) (states-changed x))))
  (:pairs (x) (mapcar #'(lambda (s) (cons s s)) (states-of x))))

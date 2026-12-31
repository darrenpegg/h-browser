;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; Events: who listens, and how one goes down to its target and up again. Written from the DOM standard, 2 and 3, and HTML's 8.1.8 about handlers (WHATWG). Ours.
(in-package "WEB-OBJECTS")

(defvar *old-codes* '("IndexSizeError" nil "HierarchyRequestError" "WrongDocumentError" "InvalidCharacterError" nil "NoModificationAllowedError" "NotFoundError" "NotSupportedError" "InUseAttributeError" "InvalidStateError" "SyntaxError" "InvalidModificationError" "NamespaceError" "InvalidAccessError" nil "TypeMismatchError" "SecurityError" "NetworkError" "AbortError" "URLMismatchError" "QuotaExceededError" "TimeoutError" "InvalidNodeTypeError" "DataCloneError"))
;;;; Calling a page's functions
(defvar *running* 0)				;how many of the page's scripts and functions are under way, each called from the one before
(defvar *failed* nil)				;whether something was thrown in the handler that's being called
(defun host-call (key &rest l)			;a function that whoever made the realm gave, or NIL
  (let ((f (getf (realm-host (this-realm)) key))) (if f (apply f l) nil)))
;what was rejected and has nobody to hear it is told to the window's listeners, then to whoever made the realm
(defun after-script () (if (= *running* 0) (progn (js:jobs-now) (tell-rejected))))
(defun tell-rejected ()
  (let ((l (reverse (shiftf (js:our :rejected) nil))))
    (if l (let ((*running* 1))
	    (dolist (p l)
	      (let ((v (js:promise-value p)))
		(if (fire (realm-window (this-realm)) "unhandledrejection" :kind "PromiseRejectionEvent" :cancelable t :init (list :promise p :reason v))
		  (host-call :console "error" (concatenate 'string "Uncaught (in promise) " (handler-case (js:describe-value v) (error () "something")))))))))
    (if l (js:jobs-now))))
(defmacro from-outside (&body body)		;runs a page's code: what waits is done after it, if nothing of the page's is still under way; what's thrown is reported
  (let ((e (gensym)) (r (gensym))) `(let ((,r (js:with-caught (,e) (let ((*running* (1+ *running*))) ,@body) (progn (report-exception ,e) nil)))) (after-script) ,r)))
(defun call-back (f this &rest l) (from-outside (js:js-apply f this l)))

;;;; An event
(defstruct (event (:include platform) (:copier nil)) (kind "Event") (type "") target current (phase 0) bubbles cancelable composed (stop nil) (stop-now nil) (cancelled nil) (passive nil) (busy nil) (trusted nil) (time 0) (path nil) (init nil) (ready t))
(defmethod kind-of ((x event)) (event-kind x))
(defun new-event (type &key (kind "Event") bubbles cancelable composed trusted init) (make-event :type type :kind kind :bubbles bubbles :cancelable cancelable :composed composed :trusted trusted :init init :time (now)))
(defun now () (or (host-call :now) 0))		;milliseconds since the page began
(defun cancel (e) (if (and (event-cancelable e) (not (event-passive e))) (setf (event-cancelled e) t)))
(defun reset-event (e type bubbles cancelable) (if (event-busy e) nil (setf (event-ready e) t (event-stop e) nil (event-stop-now e) nil (event-cancelled e) nil (event-trusted e) nil (event-target e) nil (event-type e) type (event-bubbles e) bubbles (event-cancelable e) cancelable)))
(defun number-now (x) (if (integerp x) x (float x 1d0)))
(define-members "Event"
  (:get "type" (e) (event-type e)) (:get "target" (e) (target-now e)) (:get "srcElement" (e) (target-now e)) (:get "currentTarget" (e) (event-current e)) (:get "eventPhase" (e) (event-phase e))
  (:get "bubbles" (e) (event-bubbles e)) (:get "cancelable" (e) (event-cancelable e)) (:get "composed" (e) (event-composed e)) (:get "defaultPrevented" (e) (event-cancelled e)) (:get "isTrusted" (e) (event-trusted e)) (:get "timeStamp" (e) (event-time e))
  (:get "cancelBubble" (e) (event-stop e)) (:set "cancelBubble" (e v) (if v (setf (event-stop e) t))) (:get "returnValue" (e) (not (event-cancelled e))) (:set "returnValue" (e v) (if v nil (cancel e)))
  (:op "composedPath" (e) (let ((x (event-current e))) (if x (remove-if #'(lambda (n) (and (node-p n) (not (eq n (seen-from n x))) (string= (shadow-root-mode (node-top n)) "closed"))) (event-path e)) nil))) (:op "stopPropagation" (e) (setf (event-stop e) t)) (:op "stopImmediatePropagation" (e) (setf (event-stop e) t (event-stop-now e) t)) (:op "preventDefault" (e) (cancel e))
  (:op "initEvent" (e type bubbles cancelable) (reset-event e type bubbles cancelable))
  (:new (type init) (event-from-script "Event" type init)))
(defun event-from-script (kind type init) (new-event type :kind kind :bubbles (getf init :bubbles) :cancelable (getf init :cancelable) :composed (getf init :composed) :init init))
;;; the others have what their dictionaries say, so nothing's to be written for each
(defun event-iface-p (x) (let ((e (iface "Event"))) (and (not (eq x e)) (is-a x e))))
(maphash #'(lambda (name x)
	     (if (event-iface-p x)
	       (let ((new (find :constructor (iface-members x) :key #'first)))
		 (if new (setf (gethash (list name :new) *ours*) #'(lambda (target type &optional init &rest l) (declare (ignore target l)) (event-from-script name type init))))
		 (dolist (m (iface-members x))
		   (if (and (eq (first m) :attribute) (not (gethash (list name :get (second m)) *ours*)))
		     (let ((k (intern (string-upcase (second m)) "KEYWORD")) (any (eq (third m) :any))) (setf (gethash (list name :get (second m)) *ours*) #'(lambda (e &rest l) (declare (ignore l)) (let ((v (getf (event-init e) k (if any :null nil)))) v)))))))))
	 *ifaces*)
(defmacro init-of (e key) `(getf (event-init ,e) ,key))
(define-members "CustomEvent" (:op "initCustomEvent" (e type bubbles cancelable detail) (if (event-busy e) nil (progn (reset-event e type bubbles cancelable) (setf (init-of e :detail) detail)))))
(define-members "UIEvent" (:get "which" (e) (or (init-of e :which) 0)) (:op "initUIEvent" (e type bubbles cancelable view detail) (if (event-busy e) nil (progn (reset-event e type bubbles cancelable) (setf (init-of e :view) view (init-of e :detail) detail)))))
(define-members "MouseEvent" (:get "pageX" (e) (+ (or (init-of e :clientx) 0) (or (host-call :scroll-x) 0))) (:get "pageY" (e) (+ (or (init-of e :clienty) 0) (or (host-call :scroll-y) 0))) (:get "x" (e) (init-of e :clientx)) (:get "y" (e) (init-of e :clienty)) (:get "offsetX" (e) (init-of e :clientx)) (:get "offsetY" (e) (init-of e :clienty))
  (:op "getModifierState" (e key) (modifier-of e key))
  (:op "initMouseEvent" (e type bubbles cancelable view detail sx sy cx cy control alt shift meta button related)
    (if (event-busy e) nil (progn (reset-event e type bubbles cancelable) (setf (event-init e) (list :view view :detail detail :screenx sx :screeny sy :clientx cx :clienty cy :ctrlkey control :altkey alt :shiftkey shift :metakey meta :button button :relatedtarget related))))))
(define-members "KeyboardEvent" (:op "getModifierState" (e key) (modifier-of e key))
  (:op "initKeyboardEvent" (e type bubbles cancelable view key location control alt shift meta) (if (event-busy e) nil (progn (reset-event e type bubbles cancelable) (setf (event-init e) (list :view view :key key :location location :ctrlkey control :altkey alt :shiftkey shift :metakey meta))))))
(defun modifier-of (e key) (let ((x (assoc key '(("Control" . :ctrlkey) ("Shift" . :shiftkey) ("Alt" . :altkey) ("Meta" . :metakey)) :test #'string=))) (and x (init-of e (cdr x)))))
(define-members "CompositionEvent" (:op "initCompositionEvent" (e type bubbles cancelable view data) (if (event-busy e) nil (progn (reset-event e type bubbles cancelable) (setf (event-init e) (list :view view :data data))))))
(defun event-by-name (name)			;createEvent's, or NIL
  (let ((x (assoc name '(("beforeunloadevent" . "BeforeUnloadEvent") ("compositionevent" . "CompositionEvent") ("customevent" . "CustomEvent") ("event" . "Event") ("events" . "Event") ("focusevent" . "FocusEvent") ("hashchangeevent" . "HashChangeEvent") ("htmlevents" . "Event") ("keyboardevent" . "KeyboardEvent") ("messageevent" . "MessageEvent")
			 ("mouseevent" . "MouseEvent") ("mouseevents" . "MouseEvent") ("storageevent" . "StorageEvent") ("svgevents" . "Event") ("textevent" . "CompositionEvent") ("uievent" . "UIEvent") ("uievents" . "UIEvent")) :test #'string-equal)))
    (if (and x (iface-p* (cdr x))) (let ((e (event-from-script (cdr x) "" (let ((d (concatenate 'string (cdr x) "Init"))) (if (assoc d *dictionaries* :test #'string=) (given-dictionary :undefined d) nil))))) (setf (event-ready e) nil) e) nil)))

;;;; Listeners
(defstruct (listener (:copier nil)) type callback capture passive once signal (gone nil) handler)	;CALLBACK: an object of the script's. HANDLER: the name, if it's for an onclick or its like
(defun listeners (x) (let ((c (card-now x))) (if c (card-listeners c) nil)))
(defun option-flag (options key) (cond ((eq options t) t) ((null options) nil) ((consp options) (getf options key)) (t nil)))
(defun add-listener (x type callback options)
  (let ((capture (if (consp options) (getf options :capture) (eq options t))) (signal (option-in options :signal)) (c (card x)))
    (cond ((and signal (aborter-aborted signal)) nil) ((null callback) nil)
	  ((find-if #'(lambda (l) (and (string= (listener-type l) type) (eq (listener-callback l) callback) (eq (listener-capture l) capture))) (card-listeners c)) nil)
	  (t (let ((l (make-listener :type type :callback callback :capture capture :once (option-in options :once) :passive (let ((p (if (consp options) (getf options :passive :none) :none))) (if (eq p :none) (passive-by-itself-p x type) p)) :signal signal)))
	       (setf (card-listeners c) (append (card-listeners c) (list l)))
	       (if signal (when-aborted signal #'(lambda () (drop-listener x l)))))))
    nil))
(defun option-in (options key) (if (consp options) (getf options key) nil))
(defun passive-by-itself-p (x type) (and (member type '("touchstart" "touchmove" "wheel" "mousewheel") :test #'string=) (or (window-p x) (and (node-p x) (or (document-p x) (and (element-p x) (member (element-tag x) '(:html :body))))))))
(defun drop-listener (x l) (setf (listener-gone l) t (card-listeners (card x)) (remove l (card-listeners (card x)))))
(defun remove-listener (x type callback capture) (let ((l (find-if #'(lambda (l) (and (string= (listener-type l) type) (eq (listener-callback l) callback) (eq (listener-capture l) capture))) (listeners x)))) (if l (drop-listener x l))))
(define-members "EventTarget"
  (:new () (make-plain-target))
  (:op "addEventListener" (x type callback options) (add-listener x type callback options)) (:op "removeEventListener" (x type callback options) (remove-listener x type callback (if (consp options) (getf options :capture) (eq options t))))
  (:op "dispatchEvent" (x e) (if (or (event-busy e) (not (event-ready e))) (refuse "InvalidStateError" "The event is under way already, or hasn't been given a type")) (setf (event-trusted e) nil) (dispatch e x)))
(defstruct (plain-target (:include platform) (:copier nil))) (defmethod kind-of ((x plain-target)) (declare (ignorable x)) "EventTarget")

;;;; Handlers: onclick and the like, as properties and as attributes
(defvar *for-window* '("blur" "error" "focus" "load" "resize" "scroll" "afterprint" "beforeprint" "beforeunload" "hashchange" "languagechange" "message" "messageerror" "offline" "online" "pagehide" "pageshow" "popstate" "rejectionhandled" "storage" "unhandledrejection" "unload"))	;what BODY's handlers are really the window's
(defun handler-place (x type) (if (and (node-p x) (element-p x) (member (element-tag x) '(:body :frameset)) (member type *for-window* :test #'string=)) (if (eq (node-document x) (realm-document (this-realm))) (realm-window (this-realm)) nil) x))
(defun handler-listener (x type) (find-if #'(lambda (l) (equal (listener-handler l) type)) (listeners x)))
(defun handler-of (x type)			;a function or :NULL
  (let ((at (handler-place x type)))
    (if (null at) :null (progn (if (and (node-p x) (element-p x)) (ready-handler x type)) (let ((l (handler-listener at type))) (if (and l (listener-callback l)) (listener-callback l) :null))))))
(defun (setf handler-of) (v x type)
  (let ((at (handler-place x type)) (f (if (js:obj-p v) v nil)))
    (if at (progn (if (and (node-p x) (element-p x)) (ready-handler x type))
		  (let ((l (handler-listener at type))) (cond (l (if f (setf (listener-callback l) f) (drop-listener at l))) (f (let ((c (card at))) (setf (card-listeners c) (append (card-listeners c) (list (make-listener :type (listened-type type) :callback f :handler type)))))))))) v))
(defun listened-type (type) (let ((x (assoc type '(("webkitanimationend" . "webkitAnimationEnd") ("webkitanimationiteration" . "webkitAnimationIteration") ("webkitanimationstart" . "webkitAnimationStart") ("webkittransitionend" . "webkitTransitionEnd")) :test #'string=))) (if x (cdr x) type)))
(defun ready-handler (x type)			;the element's attribute, made a function if it hasn't been one since it was last changed
  (let* ((text (attribute x (concatenate 'string "on" type))) (made (in-card x :made)) (last (assoc type made :test #'string=)))
    (if (and text (not (and last (eq (cdr last) text))) (or (null (node-document x)) (eq (node-document x) (realm-document (this-realm)))) (not (getf (realm-more (this-realm)) :no-scripts)))
      (progn (setf (in-card x :made) (cons (cons type text) (remove type made :key #'car :test #'string=)))
	     (let ((f (handler-function x type text))) (setf (handler-of x type) (or f :null)))))))
(defun handler-function (x type text)
  (js:with-caught (e)
      (let* ((window (eq (handler-place x type) (realm-window (this-realm)))) (form (form-owner x)) (names (if (and window (string= type "error")) "event, source, lineno, colno, error" "event"))
	     (f (js::evaluate (format nil "(function (d, f, e) { with (d) { with (f) { with (e) { return function on~A(~A) {~%~A~%} } } } })" type names (js:lisp-string (js-text text))))))
	(js:js-call f :undefined (if window (js:new-object) (mirror (or (node-document x) (realm-document (this-realm))))) (if form (mirror form) (js:new-object)) (if window (js:new-object) (mirror x))))
    (progn (report-exception e) nil)))
(defun attribute-handlers (x type) (if (and (node-p x) (element-p x) (attribute x (concatenate 'string "on" type))) (ready-handler x type)))

;;;; On its way
(defun seen-from (n x)				;N, or the element that stands for it to whoever's in the same tree as X
  (if (and (node-p n) (node-p x)) (loop (let ((top (node-top n))) (if (or (not (shadow-root-p top)) (do ((y (node-top x) (if (shadow-root-p y) (node-top (fragment-host y)) nil))) ((null y) nil) (if (eq y top) (return t)))) (return n)) (setq n (fragment-host top)))) (if (node-p n) (loop (let ((top (node-top n))) (if (shadow-root-p top) (setq n (fragment-host top)) (return n)))) n)))
(defun target-now (e) (let ((n (event-target e))) (if n (seen-from n (or (event-current e) (realm-window (this-realm)))) nil)))
(defun path-from (x type &optional composed)	;the target first
  (cond ((node-p x) (let ((l nil) (first (node-top x))) (loop (if (null x) (return)) (push x l) (setq x (or (slot-of* x) (node-parent x) (if (and (shadow-root-p x) (or composed (not (eq x first)))) (fragment-host x) nil)))) (if (and (document-p (car l)) (eq (car l) (realm-document (this-realm))) (not (string= type "load"))) (push (realm-window (this-realm)) l)) (nreverse l)))
	((and (window-p x)) (list x)) (t (cons x (let ((up (getf (card-more (card x)) :up))) (if up (path-from up type) nil))))))
(defun slot-of* (n) (if (or (element-p n) (text-p n)) (slot-of n) nil))
(defun visit (e x phase)			;all of X's listeners that want it
  (if (event-stop e) nil
    (progn
      (attribute-handlers x (event-type e))
      (let ((all (listeners x)) (type (event-type e)))
	(if all
	  (progn
	    (setf (event-current e) x (event-phase e) (if (eq x (seen-from (event-target e) x)) 2 (if (eq phase :down) 1 3)))
	    (dolist (l all)
	      (if (and (not (listener-gone l)) (string= (listener-type l) type) (eq (if (listener-capture l) t nil) (eq phase :down)))
		(progn
		  (if (listener-once l) (drop-listener x l))
		  (let* ((window (realm-window (this-realm))) (was (window-event window)))
		    (setf (window-event window) e (event-passive e) (listener-passive l))
		    (call-listener l e x)
		    (setf (event-passive e) nil (window-event window) was))
		  (if (event-stop-now e) (return)))))))))))
(defun call-listener (l e x)
  (let ((f (listener-callback l)) (this (mirror x)))
    (cond ((null f) nil)
	  ((listener-handler l)
	   (if (js:callable? f)
	     (let* ((*failed* nil) (error (and (window-p x) (string= (event-type e) "error") (string= (event-kind e) "ErrorEvent")))
		    (r (from-outside (if error (js:js-call f this (js-text (or (init-of e :message) "")) (js-text (or (init-of e :filename) "")) (or (init-of e :lineno) 0) (or (init-of e :colno) 0) (init-of e :error)) (js:js-call f this (mirror e))))))
	       (if error (if (eq r t) (cancel e))
		 (if (string= (event-kind e) "BeforeUnloadEvent") (if (js:nullish-p r) nil (cancel e)) (if (and (null r) (not (eq r :undefined))) (if *failed* nil (cancel e))))))))
	  ((js:callable? f) (from-outside (js:js-call f this (mirror e))))
	  (t (from-outside (let ((g (js:get-value f (js:n "handleEvent")))) (if (js:callable? g) (js:js-call g f (mirror e)) (bad-type "handleEvent isn't a function"))))))))
(defun dispatch (e x)				;true unless it was cancelled
  (let ((path (path-from x (event-type e) (event-composed e))) (activate nil) (undo nil))
    (setf (event-busy e) t (event-target e) x (event-path e) path)
    (if (string= (event-type e) "click") (let ((at (find-if #'(lambda (y) (and (node-p y) (element-p y) (activation-p y))) (if (event-bubbles e) path (list x))))) (if at (multiple-value-setq (activate undo) (activation at e)))))
    (dolist (y (reverse path)) (visit e y :down))
    (visit e x :up) (dolist (y (cdr path)) (if (or (event-bubbles e) (eq y (seen-from x y))) (visit e y :up)))
    (setf (event-phase e) 0 (event-current e) nil (event-path e) nil (event-busy e) nil (event-stop e) nil (event-stop-now e) nil)
    (if (event-cancelled e) (if undo (funcall undo)) (if activate (funcall activate)))
    (not (event-cancelled e))))
(defun fire (x type &key (kind "Event") bubbles cancelable composed init (trusted t)) "An event of the page's own, at X." (dispatch (new-event type :kind kind :bubbles bubbles :cancelable cancelable :composed composed :trusted trusted :init init) x))
(defvar *reporting* nil)
(defun report-exception (v)			;to the window's listeners, and if none cancels it to whoever made the realm
  (setq *failed* t)
  (let ((text (handler-case (js:describe-value v) (error () "Something was thrown"))))
    (if (and (not *reporting*) (let ((*reporting* t)) (not (fire (realm-window (this-realm)) "error" :kind "ErrorEvent" :cancelable t :init (list :message (concatenate 'string "Uncaught " text) :filename (or (host-call :script-address) "") :lineno 0 :colno 0 :error v))))) nil
      (host-call :console "error" (concatenate 'string "Uncaught " text)))))

;;;; Giving up: AbortController and AbortSignal
(defstruct (aborter (:include platform) (:copier nil) (:constructor new-aborter)) (aborted nil) (reason :undefined) (waiting nil) (from nil))
(defstruct (controller (:include platform) (:copier nil)) signal)
(defmethod kind-of ((x aborter)) (declare (ignorable x)) "AbortSignal") (defmethod kind-of ((x controller)) (declare (ignorable x)) "AbortController")
(defun when-aborted (s f) (if (aborter-aborted s) (funcall f) (setf (aborter-waiting s) (append (aborter-waiting s) (list f)))))
(defun abort-reason (v name text) (if (eq v :undefined) (mirror (make-dom-exception :name name :text text)) v))
(defun abort-signal (s reason)
  (if (aborter-aborted s) nil
    (let ((l (aborter-waiting s))) (setf (aborter-aborted s) t (aborter-reason s) (abort-reason reason "AbortError" "It was given up")) (setf (aborter-waiting s) nil) (dolist (f l) (funcall f)) (fire s "abort"))))
(define-members "AbortController" (:new () (make-controller :signal (new-aborter))) (:get "signal" (x) (controller-signal x)) (:op "abort" (x reason) (abort-signal (controller-signal x) (or reason :undefined))))
(define-members "AbortSignal" (:get "aborted" (x) (aborter-aborted x)) (:get "reason" (x) (aborter-reason x)) (:op "throwIfAborted" (x) (if (aborter-aborted x) (js:js-throw (aborter-reason x))))
  (:static "abort" (x reason) (new-aborter :aborted t :reason (abort-reason (or reason :undefined) "AbortError" "It was given up")))
  (:static "timeout" (x ms) (let ((s (new-aborter))) (set-timer ms #'(lambda () (abort-signal s (mirror (make-dom-exception :name "TimeoutError" :text "The time is over"))))) s))
  (:static "any" (x l) (let* ((s (new-aborter)) (a (find-if #'aborter-aborted l))) (if a (setf (aborter-aborted s) t (aborter-reason s) (aborter-reason a)) (dolist (y l) (when-aborted y #'(lambda () (abort-signal s (aborter-reason y)))))) s)))
(define-members "DOMException" (:new (text name) (make-dom-exception :name (or name "Error") :text (or text ""))) (:get "name" (x) (dom-exception-name x)) (:get "message" (x) (dom-exception-text x)) (:get "code" (x) (let ((i (position (dom-exception-name x) *old-codes* :test #'equal))) (if i (1+ i) 0))))

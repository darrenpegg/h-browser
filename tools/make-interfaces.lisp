;;; -*- Mode: Lisp; Package: COMMON-LISP-USER -*-
;;; Reads the standards' interface descriptions (Web IDL) and writes system/objects/interfaces.lisp, a table of what scripts may find. From suites/wpt/interfaces, which tests/fetch.sh gets.
;;;   sbcl --script tools/make-interfaces.lisp        from h-browser's folder
;;; Written from the Web IDL standard's grammar (WHATWG). Ours.
(in-package "COMMON-LISP-USER")

(defvar *files* '("dom" "html" "uievents" "pointerevents" "cssom" "cssom-view" "url" "fetch" "xhr" "encoding" "webidl" "storage" "geometry" "resize-observer" "intersection-observer" "hr-time" "performance-timeline" "user-timing" "streams" "FileAPI" "WebCryptoAPI" "clipboard-apis" "selection-api" "requestidlecallback" "touch-events" "web-animations" "SVG" "input-events" "mathml-core" "css-conditional" "css-fonts" "css-font-loading" "css-animations" "css-transitions" "websockets" "wai-aria"))
(defvar *wanted* nil)				;interfaces to keep, NIL for all

;;;; Words
(defvar *l* nil)				;what's left: strings for names and marks, (:string x), (:number x)
(defun letter-p (c) (or (alphanumericp c) (find c "_-")))
(defun words (s)
  (let ((l nil) (i 0) (n (length s)))
    (loop
      (if (>= i n) (return (nreverse l)))
      (let ((c (char s i)))
	(cond ((find c '(#\Space #\Newline #\Tab #\Return)) (incf i))
	      ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\/)) (setq i (or (position #\Newline s :start i) n)))
	      ((and (char= c #\/) (< (1+ i) n) (char= (char s (1+ i)) #\*)) (setq i (+ 2 (or (search "*/" s :start2 (+ i 2)) n))))
	      ((char= c #\") (let ((e (position #\" s :start (1+ i)))) (push (list :string (subseq s (1+ i) e)) l) (setq i (1+ e))))
	      ((or (digit-char-p c) (and (find c "-.") (< (1+ i) n) (digit-char-p (char s (1+ i)))))
	       (let ((e (1+ i))) (loop (if (and (< e n) (or (alphanumericp (char s e)) (char= (char s e) #\.))) (incf e) (return))) (push (list :number (subseq s i e)) l) (setq i e)))
	      ((letter-p c) (let ((e i)) (loop (if (and (< e n) (letter-p (char s e))) (incf e) (return))) (push (string-left-trim "_" (subseq s i e)) l) (setq i e)))
	      ((and (char= c #\.) (< (+ i 2) n) (string= "..." (subseq s i (+ i 3)))) (push "..." l) (incf i 3))
	      (t (push (string c) l) (incf i)))))))
(defun next () (pop *l*))
(defun at (w) (equal (car *l*) w))
(defun take (w) (if (at w) (progn (pop *l*) t) nil))
(defun must (w) (if (take w) t (error "~S expected, but: ~S" w (subseq *l* 0 (min 12 (length *l*))))))

;;;; What's said
(defun key (s) (intern (string-upcase s) "KEYWORD"))
(defun extras ()				;[A, B=c, D=(e, f)] -> ((:a) (:b "c") ...)
  (let ((all nil))
    (loop
      (if (take "[") nil (return all))
      (loop
	(let ((name (next)) (value nil))
	  (if (take "=") (if (take "(") (loop (push (next) value) (if (take ",") nil (progn (must ")") (return)))) (push (next) value)))
	  (if (take "(") (loop (if (take ")") (return)) (next)))	;arguments, of a named constructor and its like
	  (push (cons (key name) (mapcar #'(lambda (v) (if (consp v) (if (eq (car v) :string) (second v) (number-of (second v))) v)) (nreverse value))) all)
	  (if (take ",") nil (progn (must "]") (return))))))))
(defun number-of (s)
  (cond ((and (> (length s) 2) (string= "0x" s :end2 2)) (parse-integer s :start 2 :radix 16)) ((and (> (length s) 3) (string= "-0x" s :end2 3)) (- (parse-integer s :start 3 :radix 16)))
	((every #'(lambda (c) (or (digit-char-p c) (char= c #\-))) s) (parse-integer s)) (t (let ((*read-default-float-format* 'double-float)) (float (read-from-string s) 1d0)))))
(defvar *numbers* '("byte" "octet" "short" "long" "float" "double" "unsigned" "unrestricted"))
(defun a-type ()
  (let ((more (extras)) (x nil))
    (setq x
      (cond ((take "(") (let ((l nil)) (loop (push (a-type) l) (if (take "or") nil (progn (must ")") (return)))) (list* :or (nreverse l))))
	    ((member (car *l*) *numbers* :test #'equal) (let ((l nil)) (loop (if (member (car *l*) *numbers* :test #'equal) (push (next) l) (return))) (key (format nil "~{~A~^-~}" (nreverse l)))))
	    (t (let ((name (next)))
		 (if (consp name) (error "no type: ~S" name))
		 (cond ((take "<") (let ((a (a-type))) (if (take ",") (let ((b (a-type))) (must ">") (list (key name) a b)) (progn (must ">") (list (key name) a)))))
		       ((member name '("any" "undefined" "boolean" "DOMString" "USVString" "ByteString" "CSSOMString" "object" "bigint" "symbol") :test #'string=) (key name)) (t name))))))
    (if (take "?") (setq x (list :null x)))
    (noted more x)))
(defun noted (more x) (cond ((assoc :legacynulltoemptystring more) :empty-for-null) ((assoc :clamp more) (list :clamp x)) ((assoc :enforcerange more) (list :within x)) (t x)))
(defun default ()				;after =
  (let ((v (next)))
    (cond ((consp v) (if (eq (car v) :string) (second v) (number-of (second v)))) ((string= v "true") t) ((string= v "false") nil) ((string= v "null") :null) ((string= v "undefined") :undefined)
	  ((string= v "[") (must "]") :list) ((string= v "{") (must "}") :empty) (t (error "no value: ~S" v)))))
(defun arguments ()				;(name type . more), MORE: :OPTIONAL, :DEFAULT x, :REST
  (let ((l nil))
    (if (take ")") (return-from arguments nil))
    (loop
      (let* ((notes (extras)) (optional (take "optional")) (x (noted notes (a-type))) (rest (take "...")) (name (next)) (more nil))
	(if optional (progn (setq more (list :optional t)) (if (take "=") (setq more (list* :default (default) more))))) (if rest (setq more (list :rest t)))
	(push (list* name x more) l) (if (take ",") nil (progn (must ")") (return (nreverse l))))))))
(defun kept (more) (remove-if-not #'(lambda (x) (member (car x) '(:reflect :reflecturl :reflectnonnegative :reflectpositive :reflectpositivewithfallback :reflectdefault :reflectrange :reflectsetter :putforwards :replaceable :legacyunforgeable :legacylenientthis))) more))
(defun members (kind)
  (let ((l nil))
    (loop
      (if (take "}") (progn (take ";") (return (nreverse l))))
      (let ((more (extras)))
	(cond
	  ((eq kind :dictionary)
	   (let* ((required (take "required")) (x (progn (setq more (append more nil)) (a-type))) (name (next)) (value (if (take "=") (list (default)) nil))) (must ";") (push (list* name x (append (if required '(:required t) nil) (if value (list :default (car value)) nil))) l)))
	  ((take "const") (let ((x (a-type)) (name (next))) (declare (ignore x)) (must "=") (push (list :const name (default)) l) (must ";")))
	  ((take "constructor") (must "(") (push (list :constructor (arguments)) l) (must ";"))
	  ((take "iterable") (must "<") (let* ((a (a-type)) (b (if (take ",") (a-type) nil))) (must ">") (must ";") (push (if b (list :pairs a b) (list :iterable a)) l)))
	  ((and (at "setlike") (equal (second *l*) "<")) (next) (next) (let ((a (a-type))) (skip-to ";") (setq l (append (list (list :setlike a) (list :attribute "size" :unsigned-long :only t) (list :operation "has" :boolean (list (list "value" a)))) (list (list :operation "add" :any (list (list "value" a))) (list :operation "delete" :boolean (list (list "value" a))) (list :operation "clear" :undefined nil)) l))))
	  ((and (or (at "maplike") (at "setlike")) (equal (second *l*) "<")) (skip-to ";"))
	  ((and (at "async") (or (equal (second *l*) "iterable") (equal (second *l*) "_iterable"))) (skip-to ";"))
	  (t
	   (let* ((static (take "static")) (inherit (take "inherit")) (stringifier (take "stringifier")))
	     (declare (ignorable inherit))
	     (if (and stringifier (take ";")) (push (list :text nil) l)
	       (let* ((only (take "readonly")) (special nil))
		 (if (and only (or (at "maplike") (at "setlike"))) (skip-to ";")
		   (if (take "attribute")
		     (let* ((x (a-type)) (name (next))) (must ";") (if stringifier (push (list :text name) l)) (push (list* :attribute name x (append (if only '(:only t) nil) (if static '(:static t) nil) (let ((k (kept more))) (if k (list :extra k) nil)))) l))
		     (progn
		       (loop (if (and (member (car *l*) '("getter" "setter" "deleter") :test #'equal)) (push (key (next)) special) (return)))
		       (let* ((x (a-type)) (name (if (at "(") nil (next)))) (must "(")
			 (let ((a (arguments))) (must ";")
			   (dolist (s special) (push (list s x a) l))
			   (if name (push (list* :operation name x a (append (if static '(:static t) nil) (let ((k (kept more))) (if k (list :extra k) nil)))) l) (if stringifier (push (list :text nil) l)))))))))))))))))
(defun skip-to (w) (loop (if (equal (next) w) (return))))

(defvar *interfaces* nil)			;(name kind above members), the last first
(defvar *mixes* nil) (defvar *dictionaries* nil) (defvar *enums* nil) (defvar *types* nil) (defvar *callbacks* nil)
(defun note-interface (name kind above members)
  (let ((x (assoc name *interfaces* :test #'string=))) (if x (progn (if kind (setf (second x) kind)) (if above (setf (third x) above)) (setf (fourth x) (append (fourth x) members))) (push (list name kind above members) *interfaces*))))
(defun definitions ()
  (loop
    (if (null *l*) (return))
    (let ((more (extras)))
      (let ((partial (take "partial")))
	(cond
	  ((take "callback")
	   (if (take "interface") (let ((name (next))) (must "{") (members :interface) (push name *callbacks*)) (let ((name (next))) (must "=") (let ((x (a-type))) (must "(") (arguments) (must ";") (progn x (push name *callbacks*))))))
	  ((take "interface")
	   (let* ((mixin (take "mixin")) (name (next)) (above (if (take ":") (next) nil))) (must "{")
	     (note-interface name (if partial nil (cond (mixin :mixin) ((assoc :legacynointerfaceobject more) :hidden) (t :interface))) above (members :interface))
	     (let ((a (assoc :legacyfactoryfunction more))) (if a nil))))
	  ((take "namespace") (let ((name (next))) (must "{") (note-interface name (if partial nil :namespace) nil (members :interface))))
	  ((take "dictionary") (let* ((name (next)) (above (if (take ":") (next) nil))) (must "{") (let ((m (members :dictionary)) (x (assoc name *dictionaries* :test #'string=))) (if x (progn (if above (setf (second x) above)) (setf (third x) (append (third x) m))) (push (list name above m) *dictionaries*)))))
	  ((take "enum") (let ((name (next)) (l nil)) (must "{") (loop (if (take "}") (progn (must ";") (return))) (push (second (next)) l) (take ",")) (push (cons name (nreverse l)) *enums*)))
	  ((take "typedef") (let* ((x (a-type)) (name (next))) (must ";") (push (cons name x) *types*)))
	  (t (let ((name (next))) (must "includes") (push (cons name (next)) *mixes*) (must ";"))))))))

(defun whole-file (name) (with-open-file (s name :external-format :utf-8) (let* ((v (make-string (file-length s))) (n (read-sequence v s))) (subseq v 0 n))))
(defun needed ()				;the interfaces of an engine that's for reading pages: what nobody here will make is left out
  (let ((out '("WebGL" "GPU" "Canvas" "Path2D" "OffscreenCanvas" "Worker" "SharedWorker" "Service" "Audio" "Video" "Track" "TextTrack" "Media" "Drag" "Plugin" "MimeType" "ImageData" "ImageBitmap" "Navigation" "Navigate" "Animation" "Keyframe" "Timeline" "Subtle" "CryptoKey" "ReadableStreamBYOB" "Compression" "Performance" "Clipboard" "Origin" "Touch" "XSLT" "SVGAnim" "Sanitizer" "ToggleEvent" "CommandEvent" "PageReveal" "PageSwap" "Worklet" "FontFaceFeatures" "FontFaceVariation" "FontFacePalette" "SVG")))
    (remove-if #'(lambda (x) (and (not (member (first x) '("HTMLAudioElement" "HTMLVideoElement" "HTMLMediaElement" "HTMLCanvasElement" "HTMLTrackElement" "Performance" "PerformanceEntry" "PerformanceMark" "PerformanceMeasure" "MediaQueryList" "MediaQueryListEvent" "MediaList" "TouchEvent" "Touch" "TouchList" "AnimationEvent" "SVGElement" "SVGSVGElement" "SVGGraphicsElement" "HTMLOrSVGElement" "ToggleEvent" "PopoverTargetAttributes") :test #'string=)) (some #'(lambda (o) (search o (first x))) out))) *interfaces*)))
(defun main ()
  (dolist (f *files*)
    (let ((name (concatenate 'string "suites/wpt/interfaces/" f ".idl")))
      (if (probe-file name) (progn (setq *l* (words (whole-file name))) (handler-case (definitions) (error (c) (format t "~A: ~A~%" f c)))) (format t "~A isn't there~%" name))))
  (let* ((l (reverse (needed))) (mixes (reverse *mixes*)))
    (flet ((mixed (x) (loop for (a . b) in mixes if (string= a (first x)) append (fourth (assoc b *interfaces* :test #'string=)))))
      (with-open-file (s "system/objects/interfaces.lisp" :direction :output :if-exists :supersede :external-format :utf-8)
	(let ((*print-right-margin* 230) (*print-pretty* nil) (*print-readably* nil) (*read-default-float-format* 'double-float) (*package* (find-package "COMMON-LISP-USER")))
	  (format s ";;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-~%;;; Made by tools/make-interfaces.lisp from the interface descriptions in the standards: not to be changed by hand. The names and types are those of WHATWG's and W3C's standards: see NOTICE.~%(in-package \"WEB-OBJECTS\")~%")
	  (format s ";;; (name kind above members...). A member: (:attribute name type ..), (:operation name type arguments ..), (:const name value), (:constructor arguments), (:getter type arguments) ..~%(setq *interfaces* '(~%")
	  (dolist (x l) (if (member (second x) '(:mixin nil)) nil (progn (format s " (~S ~S ~S" (first x) (second x) (third x)) (dolist (m (append (fourth x) (mixed x))) (format s "~%  ~S" m)) (format s ")~%"))))
	  (format s "))~%(setq *dictionaries* '(~%") (dolist (x (reverse *dictionaries*)) (format s " ~S~%" x))
	  (format s "))~%(setq *enums* '(~%") (dolist (x (reverse *enums*)) (format s " ~S~%" x))
	  (format s "))~%(setq *named-types* '(~%") (dolist (x (reverse *types*)) (format s " ~S~%" x)) (format s "))~%(setq *callbacks* '~S)~%" (reverse *callbacks*)))))
    (format t "~D interfaces, ~D dictionaries, ~D kinds, ~D types~%" (count-if-not #'(lambda (x) (member (second x) '(:mixin nil))) l) (length *dictionaries*) (length *enums*) (length *types*))))
(main)

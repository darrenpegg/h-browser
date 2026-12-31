;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; The names of tags and attributes. Each is there once, so they're compared with EQ, and none is made anew for every tag that's read.
;;; What a tag means to the parser is in its bits. Written from the HTML standard (WHATWG). Ours.
(in-package "WEB-DOCUMENT")

;;; KEY is a keyword for the ones known here, else NIL. FOREIGN: (prefix local-name namespace) for xlink:href and its like
(defstruct (name (:constructor new-name (text hash key bits &optional foreign)) (:copier nil) (:predicate nil)) (text "" :type simple-string) (hash 0 :type fixnum) key (bits 0 :type fixnum) foreign)
(defmethod print-object ((n name) stream) (print-unreadable-object (n stream) (format stream "NAME ~A" (name-text n))))

(defmacro define-bits (&rest names) `(progn ,@(loop for n in names for i from 0 collect `(defconstant ,n ,(ash 1 i)))))
(define-bits +special+ +formatting+ +scope+ +implied+ +implied-in-tables+ +heading+ +table-part+ +breaks-out+ +void+ +raw+ +math-text+ +html-inside+ +head-part+)
(defmacro bits-p (bits &rest these) `(/= 0 (logand ,bits (logior ,@these))))

;;; ---- a table of names: chains by hash. A chain that has got long isn't added to, so nobody can make it slow on purpose
(defconstant +chains+ 1024)
(defun make-names () (make-array +chains+ :initial-element nil))
(defvar *known* (make-names))			;what's known to everyone. It isn't changed once this file is loaded
(declaim (inline lower mixed blank-p letter-p))
(defun lower (c) (declare (character c)) (if (char<= #\A c #\Z) (code-char (+ (char-code c) 32)) c))
(defun mixed (hash c) (declare (fixnum hash) (character c)) (logand (+ (* hash 31) (char-code c)) #x3FFFFFF))
(defun blank-p (c) (let ((k (char-code c))) (declare (fixnum k)) (and (<= k 32) (or (= k 32) (= k 10) (= k 9) (= k 12) (= k 13)))))
(defun letter-p (c) (let ((k (logior (char-code c) 32))) (declare (fixnum k)) (<= 97 k 122)))
(defun hash-of (text) (let ((h 0)) (declare (fixnum h)) (loop for c across text do (setq h (mixed h c))) h))

(defun find-name (table hash source from to fold)	;the one that's in SOURCE from FROM to TO, in small letters if FOLD
  (declare (simple-vector table) (simple-string source) (fixnum hash from to))
  (dolist (n (svref table (logand hash (1- +chains+))) nil)
    (declare (type name n))
    (if (= (name-hash n) hash)
      (let ((text (name-text n)))
	(if (and (= (length text) (- to from))
		 (do ((i from (1+ i)) (k 0 (1+ k))) ((>= i to) t) (declare (fixnum i k))
		   (let ((c (schar source i))) (if (eql (schar text k) (if fold (if (eql (char-code c) 0) (code-char #xFFFD) (lower c)) c)) nil (return nil)))))
	  (return n))))))
(defun name-in (table hash source from to fold)	;likewise, and made in TABLE if it's nowhere
  (or (find-name *known* hash source from to fold) (find-name table hash source from to fold)
      (let ((text (make-string (- to from))) (chain (logand hash (1- +chains+))))
	(do ((i from (1+ i)) (k 0 (1+ k))) ((>= i to)) (let ((c (schar source i))) (setf (schar text k) (if fold (if (eql (char-code c) 0) (code-char #xFFFD) (lower c)) c))))
	(let ((n (new-name text hash nil 0))) (if (< (length (svref table chain)) 32) (push n (svref table chain))) n))))
(defun name-of (table text) (let ((s (coerce text 'simple-string))) (name-in table (hash-of s) s 0 (length s) nil)))

;;; ---- the known ones
(defun words (string) (let ((l nil) (from nil)) (dotimes (i (length string)) (if (member (char string i) '(#\Space #\Newline #\Tab)) (if from (progn (push (subseq string from i) l) (setq from nil))) (if from nil (setq from i)))) (if from (push (subseq string from) l)) (nreverse l)))
(defun know (text &optional (bits 0) foreign)
  (let* ((s (coerce text 'simple-string)) (h (hash-of s)) (n (find-name *known* h s 0 (length s) nil)))
    (if n (progn (setf (name-bits n) (logior (name-bits n) bits)) n)
      (let ((n (new-name s h (if (or foreign (some #'upper-case-p s)) nil (intern (string-upcase s) "KEYWORD")) bits foreign))) (push n (svref *known* (logand h (1- +chains+)))) n))))
(defun know-all (bits string) (dolist (w (words string)) (know w bits)))

(know-all +special+ "address applet area article aside base basefont bgsound blockquote body br button caption center col colgroup dd details dir div dl dt embed fieldset figcaption figure footer form frame frameset
 h1 h2 h3 h4 h5 h6 head header hgroup hr html iframe img input keygen li link listing main marquee menu meta nav noembed noframes noscript object ol p param plaintext pre script search section select source style summary
 table tbody td template textarea tfoot th thead title tr track ul wbr xmp")
(know-all +formatting+ "a b big code em font i nobr s small strike strong tt u")
(know-all +scope+ "applet caption html table td th marquee object select template")
(know-all (logior +implied+ +implied-in-tables+) "dd dt li optgroup option p rb rp rt rtc")
(know-all +implied-in-tables+ "caption colgroup tbody td tfoot th thead tr")
(know-all +heading+ "h1 h2 h3 h4 h5 h6")
(know-all +table-part+ "table tbody tfoot thead tr")
(know-all +breaks-out+ "b big blockquote body br center code dd div dl dt em embed h1 h2 h3 h4 h5 h6 head hr i img li listing menu meta nobr ol p pre ruby s small span strong strike sub sup table tt u ul var")
(know-all +void+ "area base basefont bgsound br col embed frame hr img input keygen link meta param source track wbr")
(know-all +raw+ "style script xmp iframe noembed noframes plaintext")
(know-all +math-text+ "mi mo mn ms mtext")
(know-all +head-part+ "base basefont bgsound link meta noframes script style template title")
(know-all 0 "abbr acronym audio bdi bdo canvas cite data datalist del dfn dialog image ins kbd label legend map mark math meter output picture progress q ruby samp selectedcontent slot span sub sup svg time var video
 annotation-xml mglyph malignmark foreignobject desc g path circle ellipse line polygon polyline rect use defs symbol marker mask pattern stop filter tspan switch view a11y
 accept accept-charset accesskey action align allow allowfullscreen alt aria-hidden aria-label aria-labelledby aria-describedby aria-controls aria-expanded aria-current aria-haspopup async autocomplete autofocus autoplay
 bgcolor border cellpadding cellspacing charset checked class color cols colspan content contenteditable controls coords crossorigin datetime decoding defer definitionurl dir dirname disabled download draggable
 encoding enctype face fetchpriority fill for formaction headers height hidden href hreflang http-equiv id imagesizes imagesrcset integrity is itemid itemprop itemref itemscope itemtype lang language list loading loop
 max maxlength media method min minlength multiple muted name nomodule nonce novalidate open pattern placeholder poster preload property readonly referrerpolicy rel required reversed role rows rowspan
 sandbox scope selected shape size sizes spellcheck src srcdoc srclang srcset start step stroke stroke-width stroke-linecap stroke-linejoin target tabindex title translate type usemap valign value viewbox width wrap xmlns
 d x y x1 x2 y1 y2 cx cy r rx ry points transform version clip-path clip-rule fill-rule opacity data-id data-src data-type data-target data-toggle")

;;; ---- the names that SVG and MathML have with large letters; the tokenizer has made them small
(defvar *large-in-svg* (make-hash-table :test 'eq)) (defvar *large-attributes* (make-hash-table :test 'eq)) (defvar *foreign-attributes* (make-hash-table :test 'eq))
(dolist (w (words "altGlyph altGlyphDef altGlyphItem animateColor animateMotion animateTransform clipPath feBlend feColorMatrix feComponentTransfer feComposite feConvolveMatrix feDiffuseLighting feDisplacementMap
 feDistantLight feDropShadow feFlood feFuncA feFuncB feFuncG feFuncR feGaussianBlur feImage feMerge feMergeNode feMorphology feOffset fePointLight feSpecularLighting feSpotLight feTile feTurbulence foreignObject glyphRef
 linearGradient radialGradient textPath")) (setf (gethash (know (string-downcase w)) *large-in-svg*) (know w)))
(dolist (w (words "attributeName attributeType baseFrequency baseProfile calcMode clipPathUnits diffuseConstant edgeMode filterUnits glyphRef gradientTransform gradientUnits kernelMatrix kernelUnitLength keyPoints keySplines
 keyTimes lengthAdjust limitingConeAngle markerHeight markerUnits markerWidth maskContentUnits maskUnits numOctaves pathLength patternContentUnits patternTransform patternUnits pointsAtX pointsAtY pointsAtZ preserveAlpha
 preserveAspectRatio primitiveUnits refX refY repeatCount repeatDur requiredExtensions requiredFeatures specularConstant specularExponent spreadMethod startOffset stdDeviation stitchTiles surfaceScale systemLanguage
 tableValues targetX targetY textLength viewBox viewTarget xChannelSelector yChannelSelector zoomAndPan")) (setf (gethash (know (string-downcase w)) *large-attributes*) (know w)))
(defvar *definition-url* (cons (know "definitionurl") (know "definitionURL")))
(dolist (x '(("xlink:actuate" "xlink" "actuate" :xlink) ("xlink:arcrole" "xlink" "arcrole" :xlink) ("xlink:href" "xlink" "href" :xlink) ("xlink:role" "xlink" "role" :xlink) ("xlink:show" "xlink" "show" :xlink)
	     ("xlink:title" "xlink" "title" :xlink) ("xlink:type" "xlink" "type" :xlink) ("xml:lang" "xml" "lang" :xml) ("xml:space" "xml" "space" :xml) ("xmlns" nil "xmlns" :xmlns) ("xmlns:xlink" "xmlns" "xlink" :xmlns)))
  (let ((plain (know (first x)))) (setf (gethash plain *foreign-attributes*) (new-name (first x) (name-hash plain) nil 0 (cdr x)))))
(know "foreignObject" +html-inside+) (know "desc" +html-inside+) (know "title" +html-inside+)

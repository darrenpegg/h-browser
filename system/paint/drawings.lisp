;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; Drawings that stand in the page itself: an <svg> and all that's in it is written out as a file of its own would be, with the styles that the page's sheets give, and with what it uses from elsewhere in the page; Heartwood's formats/vector/ reads that. The same text again is the same drawing, so nothing's read twice. Ours.
(in-package "WEB-PAINT")

(defvar *most-drawings* 2000)			;kept for one page
(defvar *drawn-by-style*			;what's written from the computed style: (name inherited initial)
  (mapcar #'(lambda (n) (let ((p (gethash n web-style::*properties*))) (list n (web-style::property-inherited p) (web-style::property-initial p))))
	  '("color" "fill" "fill-opacity" "fill-rule" "stroke" "stroke-width" "stroke-opacity" "stroke-linecap" "stroke-linejoin" "stroke-miterlimit" "stroke-dasharray" "stroke-dashoffset" "clip-rule" "stop-color" "stop-opacity" "opacity" "visibility" "text-anchor" "dominant-baseline" "font-family" "font-size" "font-weight" "font-style" "letter-spacing" "word-spacing")))
(defun drawn-by-style-p (name) (assoc name *drawn-by-style* :test #'string-equal))
(defun style-as-text (v)
  (flet ((color (c) (format nil "#~8,'0X" c)))
    (cond ((eq v :none) "none") ((symbolp v) (string-downcase (symbol-name v))) ((stringp v) v) ((realp v) (if (integerp v) (princ-to-string v) (format nil "~F" v)))
	  ((eq (car v) :paint) (let ((a (second v))) (if (and (> (length a) 7) (string= "context" a :end2 7)) a (format nil "url(~A) ~A" a (if (integerp (cddr v)) (color (cddr v)) "none"))))) ((eq (car v) :percent) (format nil "~F%" (cdr v)))
	  (t (format nil "~{~A~^,~}" (mapcar #'(lambda (x) (if (and (stringp x) (find #\Space x)) (format nil "'~A'" (remove #\' x)) (style-as-text x))) v))))))
(defun style-differences (style outer top)	;what STYLE has that wouldn't be there without a word: what's inherited is as in OUTER. TOP: of the drawing, whose own opacity the page sees to
  (let ((l nil))
    (dolist (p *drawn-by-style* l)
      (destructuring-bind (name inherited initial) p
	(let ((v (style-value style name)))
	  (if (or (equal v (if (and inherited outer) (style-value outer name) initial)) (and top (string= name "opacity"))) nil
	    (push (format nil "~A:~A" name (if (member name '("color" "fill" "stroke" "stop-color") :test #'string=) (if (integerp v) (format nil "#~8,'0X" v) (style-as-text v)) (if (and (string= name "font-size") (realp v)) (format nil "~Fpx" v) (style-as-text v)))) l)))))))
(defun put-escaped (s out) (loop for c across s do (case c (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out)) (#\" (write-string "&quot;" out)) (t (if (or (>= (char-code c) 32) (member (char-code c) '(9 10 13))) (write-char c out))))))
(defun addresses-in (s)				;the names after # in it: url(#a), or the whole of it
  (let ((l nil) (i 0))
    (loop (let ((p (search "url(" s :start2 i))) (if p (let* ((a (+ p 4)) (e (or (position #\) s :start a) (length s))) (w (string-trim "'\" " (subseq s a e)))) (if (and (> (length w) 1) (char= (char w 0) #\#)) (push (subseq w 1) l)) (setq i e)) (return l))))))
(defun own-declarations (text)			;of a STYLE attribute, those that this browser's styles don't know
  (let ((l nil)) (dolist (d (formats::declarations text) l) (if (drawn-by-style-p (first d)) nil (push (format nil "~A:~A" (first d) (second d)) l)))))
(defun drawing-tree (p)				;(tree . its elements by name) of a picture that's a drawing
  (or (picture-tree p)
      (let* ((root (handler-case (formats:read-xml (picture-source p)) (error () nil))) (all (make-hash-table :test #'equal)))
	(labels ((walk (x) (if (stringp x) nil (let ((id (formats::xml-attribute x "id"))) (if (and id (not (gethash id all))) (setf (gethash id all) x)) (mapc #'walk (formats::xml-children x)))))) (if root (walk root)))
	(setf (picture-tree p) (cons root all)))))
(defun put-other-file (tree name mark out)		;what #NAME, or all of it if that's NIL, is in the tree of another file, in a <defs>, where its names get a MARK before them, so they can't be taken for those of the page
  (let ((count 0) (all (cdr tree)))
    (let ((to (if name (gethash name all) (car tree))))
      (if (null to) (return-from put-other-file nil))
      (labels ((marked (v)			;url(#a) -> url(#other-file-a)
		 (let ((p (search "url(#" v))) (if p (concatenate 'string (subseq v 0 (+ p 5)) mark (marked (subseq v (+ p 5)))) v)))
	       (put (x)
		 (if (stringp x) (put-escaped x out)
		   (let ((n (formats::xml-name x)))
		     (if (or (> (incf count) 20000) (member n '("script" "foreignObject") :test #'string=)) nil
		       (progn
			 (format out "<~A" n)
			 (dolist (a (formats::xml-attributes x))
			   (let ((k (car a)) (v (cdr a)))
			     (if (or (eql 0 (search "xmlns" k)) (eql 0 (search "on" k)) (eql 0 (search "xml:" k))) nil
			       (progn (format out " ~A=\"" k) (put-escaped (cond ((string= k "id") (concatenate 'string mark v)) ((and (member k '("href" "xlink:href") :test #'string=) (> (length v) 1) (char= (char v 0) #\#)) (concatenate 'string "#" mark (subseq v 1))) (t (marked v))) out) (write-char #\" out)))))
			 (write-string ">" out) (mapc #'put (formats::xml-children x)) (format out "</~A>" n)))))))
	(write-string "<defs>" out)
	(if name nil (format out "<g id=\"~Awhole-file\">" mark))
	(if name (maphash #'(lambda (k x) (declare (ignore k)) (if (member (formats::xml-name x) '("linearGradient" "radialGradient" "pattern" "clipPath" "mask" "filter" "marker") :test #'string=) (put x))) all))	;what it may use itself
	(put to) (if name nil (write-string "</g>" out)) (write-string "</defs>" out)))))
(defvar *drawing-at* nil)			;a function of an address, without what's after the #, that gives what DRAWING-TREE has of the drawing there, or NIL if it isn't there yet or can't be had
(defun drawing-text (e room)			;ROOM: (width high), what it's to fill, or NIL
  (let ((asked nil) (others nil) (files nil) (there (make-hash-table :test #'equal)) (count 0))
    (with-output-to-string (out)
      (labels
	  ((mark-for (file) (format nil "other-~D-" (or (position file files :test #'string=) (progn (setq files (append files (list file))) (1- (length files))))))
	   (ask (name) (pushnew name asked :test #'string=))
	   (put-attribute (name v) (format out " ~A=\"" name) (put-escaped v out) (write-char #\" out))
	   (put-element (x top)
	     (let* ((style (element-style x)) (name (element-name x)) (parent (parent-element x)) (words (and style (style-differences style (if top nil (and parent (element-style parent))) top))))
	       (if (or (> (incf count) 50000) (not (eq (element-space x) :svg)) (member name '("script" "title" "desc" "metadata" "foreignObject") :test #'string=) (and style (string= name "style"))) (return-from put-element nil))
	       (format out "<~A" name)
	       (if top (progn (write-string " xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\"" out) (if room (format out " width=\"~F\" height=\"~F\"" (first room) (second room)))))
	       (dolist (a (attributes x))
		 (let ((n (car a)) (v (cdr a)))
		   (cond ((or (string= n "xmlns") (eql 0 (search "xmlns:" n)) (eql 0 (search "on" n)) (and top (member n '("width" "height" "x" "y" "transform") :test #'string=)) (notevery #'(lambda (c) (or (alphanumericp c) (find c "-_:."))) n)))
			 ((and style (drawn-by-style-p n)))
			 ((string= n "style") (if style (setq words (append words (own-declarations v))) (put-attribute n v)))
			 ((and *drawing-at* (string= name "use") (member n '("href" "xlink:href") :test #'string=) (not (eql 0 (position #\# v))) (string/= v "")) (pushnew v others :test #'string=) (put-attribute "href" (let ((p (position #\# v))) (concatenate 'string "#" (mark-for (subseq v 0 p)) (if p (subseq v (1+ p)) "whole-file")))))
			 (t (if (string= n "id") (setf (gethash v there) t)) (if (and (member n '("href" "xlink:href") :test #'string=) (> (length v) 1) (char= (char v 0) #\#)) (ask (subseq v 1))) (mapc #'ask (addresses-in v)) (put-attribute n v)))))
	       (if words (let ((w (format nil "~{~A~^;~}" words))) (mapc #'ask (addresses-in w)) (put-attribute "style" w)))
	       (write-string ">" out)
	       (do-children (c x nil) (cond ((element-p c) (if (and style (null (element-style c))) nil (put-element c nil))) ((text-p c) (put-escaped (node-text c) out))))
	       (if top (dolist (o others) (let* ((p (position #\# o)) (tree (funcall *drawing-at* (subseq o 0 p)))) (if tree (put-other-file tree (if p (subseq o (1+ p)) nil) (mark-for (subseq o 0 p)) out)))))
	       (if top (let ((done nil))
			 (loop (let ((name (find-if #'(lambda (n) (not (or (gethash n there) (member n done :test #'string=)))) asked)))
				 (if (or (null name) (> (length done) 1000)) (return))
				 (push name done) (let ((to (element-by-id (let ((top x)) (loop (let ((p (parent-element top))) (if p (setq top p) (return top))))) name))) (if (and to (eq (element-space to) :svg)) (progn (write-string "<defs>" out) (put-element to nil) (write-string "</defs>" out))))))))
	       (format out "</~A>" name))))
	(put-element e t)))))
(defun drawing-dots (d w h)			;#xRRGGBBAA each
  (let ((out (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)) (o (handler-case (formats:picture-pixels (formats:drawing-picture d w h)) (error () nil))))
    (if o (locally (declare (type (simple-array (unsigned-byte 8) (*)) o) (type (simple-array (unsigned-byte 32) (*)) out)) (dotimes (i (* w h)) (let ((j (* 4 i))) (declare (fixnum i j)) (setf (aref out i) (logior (ash (aref o j) 24) (ash (aref o (+ 1 j)) 16) (ash (aref o (+ 2 j)) 8) (aref o (+ 3 j)))))))) out))
(defun picture-of-drawing (from)		;FROM: octets, or a text. An error if it can't be read
  (let* ((d (formats:read-drawing from)) (told (formats:drawing-told d)) (how (fourth told)) (others nil) (p nil))	;OTHERS: ((proportion or size . picture) ...)
    (flet ((new (d) (make-picture :wide (max 1 (round (formats:drawing-width d))) :high (max 1 (round (formats:drawing-height d))) :drawing d :data #'(lambda (w h) (drawing-dots d w h)))))
      (setq p (new d)) (setf (picture-source p) from)
      (setf (picture-again p)
	    #'(lambda (w h)
		(cond ((null w) told) ((or (null how) (and (eq how :proportion) (< (abs (- (* h (formats:drawing-width d)) (* w (formats:drawing-height d)))) (* 0.02 (min w h) (formats:drawing-width d))))) p)
		      (t (let* ((key (if (eq how :proportion) (round (* 200 (log (/ (float w 1.0f0) h)))) (list (round w) (round h)))) (old (assoc key others :test #'equal)))
			   (if old (cdr old)
			     (let ((q (handler-case (new (formats:read-drawing from :size (list w h))) (error () p)))) (setf (picture-again q) (picture-again p)) (if (> (length others) 20) (setq others (subseq others 0 10))) (push (cons key q) others) q)))))))
      p)))
(defun drawing-in-page (e kept)			;its PICTURE, or NIL if it can't be read. KEPT: a table of those made before
  (let* ((text (drawing-text e *picture-room*)) (p (gethash text kept)))
    (if (null p) (progn (if (> (hash-table-count kept) *most-drawings*) (clrhash kept)) (setq p (handler-case (picture-of-drawing text) (error () :none))) (setf (gethash text kept) p)))
    (if (eq p :none) nil p)))
(defun size-in-page (e)				;as *PICTURE-SIZE* has it: what its box may go by
  (flet ((told (name) (let* ((v (attribute e name)) (v (and v (string-trim " " v))) (n (and v (position-if-not #'(lambda (c) (or (digit-char-p c) (char= c #\.))) v)))) (if (and v (> (length v) 0) (not (eql n 0)) (or (null n) (string-equal (subseq v n) "px"))) (let ((x (formats::scan-number v 0 (length v)))) (if (and x (> x 0)) x nil)) nil))))
    (let* ((v (attribute e "viewBox")) (b (if v (formats::numbers-in v) nil)) (w (told "width")) (h (told "height"))) (values w h (cond ((and w h) (/ (float w) h)) ((and (= (length b) 4) (> (third b) 0) (> (fourth b) 0)) (/ (float (third b)) (fourth b))) (t :none))))))

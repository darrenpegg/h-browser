;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; Octets to characters, and which way: a mark at the start, what the server said, a <meta>, or a guess. Written from the Encoding standard and the HTML standard (WHATWG), 13.2.3. Ours.
;;; Not here yet: the encodings with two octets for a character (GBK, gb18030, Big5, EUC-JP, ISO-2022-JP, Shift_JIS, EUC-KR). Of a page in one of those only the plain ASCII is read.
(in-package "WEB-DOCUMENT")

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(defun trimmed (s) (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s))
(defun find-encoding (label)			;the name of the encoding that LABEL means, "utf8" say; or NIL
  (let ((l (string-downcase (trimmed label)))) (if (equal l "") nil (dolist (e *encodings* nil) (if (member l (words (second e)) :test #'string=) (return (first e)))))))
(defvar *upper-halves* nil)			;(name . vector), made when one's wanted
(defun upper-half (name)
  (or (cdr (assoc name *upper-halves* :test #'string=))
      (let ((places (cddr (assoc name *encodings* :test #'string=))))
	(if places
	  (let ((v (make-array 128 :initial-element #xFFFD)) (i 0))
	    (dolist (p places) (if (consp p) (dotimes (k (second p)) (if (first p) (setf (svref v i) (+ (first p) k))) (incf i)) (progn (setf (svref v i) p) (incf i))))
	    (setq *upper-halves* (acons name v *upper-halves*)) v)
	  nil))))

(defun decode-utf-8 (v from to)
  (declare (type octets v) (fixnum from to))
  (let ((s (make-string (- to from))) (n 0) (i from))
    (declare (simple-string s) (fixnum n i))
    (flet ((out (code) (setf (schar s n) (code-char code)) (incf n)))
      (loop
	(if (>= i to) (return))
	(let ((b (aref v i))) (declare (fixnum b))
	  (incf i)
	  (cond ((< b #x80) (setf (schar s n) (code-char b)) (incf n))
		((or (< b #xC2) (> b #xF4)) (out #xFFFD))
		(t (let* ((more (cond ((< b #xE0) 1) ((< b #xF0) 2) (t 3))) (low (case b (#xE0 #xA0) (#xF0 #x90) (t #x80))) (high (case b (#xED #x9F) (#xF4 #x8F) (t #xBF))) (code (logand b (ash #x3F (- more)))))
		     (declare (fixnum more low high code))
		     (loop (if (= more 0) (return (out code)))
			   (let ((c (if (< i to) (aref v i) -1))) (declare (fixnum c))
			     (if (<= low c high) (progn (incf i) (setq code (logior (ash code 6) (logand c #x3F)) low #x80 high #xBF) (decf more)) (return (out #xFFFD)))))))))))	;what was wrong is read again as the start of the next
    (if (= n (length s)) s (cut s 0 n))))
(defun good-utf-8 (v from to)			;whether it's that without a mistake, and has something beyond ASCII. The last character may be cut off
  (declare (type octets v) (fixnum from to))
  (let ((i from) (some nil)) (declare (fixnum i))
    (loop
      (if (>= i to) (return some))
      (let ((b (aref v i))) (declare (fixnum b)) (incf i)
	(cond ((< b #x80) nil) ((or (< b #xC2) (> b #xF4)) (return nil))
	      (t (setq some t) (dotimes (k (cond ((< b #xE0) 1) ((< b #xF0) 2) (t 3))) (if (< i to) (if (= (logand (aref v i) #xC0) #x80) (incf i) (return-from good-utf-8 nil))))))))))
(defun decode-utf-16 (v from to big)
  (declare (type octets v) (fixnum from to))
  (let ((s (make-string (ceiling (- to from) 2))) (n 0) (i from) (half nil))
    (declare (simple-string s) (fixnum n i))
    (flet ((out (code) (setf (schar s n) (code-char code)) (incf n)))
      (loop
	(if (>= i to) (return))
	(if (= (1+ i) to) (progn (if half nil (out #xFFFD)) (return)))
	(let ((x (if big (+ (* 256 (aref v i)) (aref v (1+ i))) (+ (aref v i) (* 256 (aref v (1+ i)))))))
	  (incf i 2)
	  (if half
	    (if (<= #xDC00 x #xDFFF) (progn (out (+ #x10000 (ash (- half #xD800) 10) (- x #xDC00))) (setq half nil x nil)) (progn (out #xFFFD) (setq half nil))))
	  (cond ((null x) nil) ((<= #xD800 x #xDBFF) (setq half x)) ((<= #xDC00 x #xDFFF) (out #xFFFD)) (t (out x)))))
      (if half (out #xFFFD)))
    (cut s 0 n)))
(defun decode-single (v from to half)		;HALF: what the octets from 128 on are
  (declare (type octets v) (fixnum from to))
  (let ((s (make-string (- to from))) (k 0)) (declare (simple-string s) (fixnum k))
    (do ((i from (1+ i))) ((>= i to) s) (declare (fixnum i)) (let ((b (aref v i))) (setf (schar s k) (if (< b 128) (code-char b) (code-char (if half (svref half (- b 128)) #xFFFD))))) (incf k))))

(defun mark-of (v)				;the encoding that a mark at the start tells, and how long that is
  (let ((n (length v)))
    (flet ((is (&rest l) (and (>= n (length l)) (let ((i -1)) (every #'(lambda (x) (= (aref v (incf i)) x)) l)))))
      (cond ((is #xEF #xBB #xBF) (values "UTF-8" 3)) ((is #xFE #xFF) (values "UTF-16BE" 2)) ((is #xFF #xFE) (values "UTF-16LE" 2)) (t (values nil 0))))))
(defun charset-in (text)			;in a content="text/html; charset=...", as 'extracting a character encoding from a meta element' says
  (declare (simple-string text))
  (let ((i 0) (n (length text)))
    (loop
      (let ((p (search "charset" text :start2 i :test #'char-equal)))
	(if (null p) (return nil))
	(setq i (+ p 7))
	(flet ((skip () (loop (if (and (< i n) (blank-p (schar text i))) (incf i) (return)))))
	  (skip)
	  (if (and (< i n) (eql (schar text i) #\=))
	    (progn (incf i) (skip)
		   (if (>= i n) (return nil))
		   (let ((q (schar text i)))
		     (if (member q '(#\" #\')) (let ((e (position q text :start (1+ i)))) (return (if e (find-encoding (subseq text (1+ i) e)) nil)))
		       (return (find-encoding (subseq text i (or (position-if #'(lambda (c) (or (blank-p c) (eql c #\;))) text :start i) n)))))))))))))
(defun meta-encoding (v)			;what a <meta> near the start says. Tags are looked for as if there were nothing else: also in a script, as the standard has it
  (let* ((n (min (length v) 65536)) (tk (make-tokens :source (decode-single v 0 n nil) :end n)))
    (flet ((as-said (e) (cond ((null e) nil) ((member e '("UTF-16BE" "UTF-16LE") :test #'string=) "UTF-8") ((string= e "x-user-defined") "windows-1252") (t e))))
      (loop
	(let ((kind (next-token tk)))
	  (cond ((null kind) (return nil))
		((eq kind :start)
		 (case (name-key (tk-name tk))
		   (:meta (let* ((a (tk-attributes tk)) (charset (value-of a :charset)) (e (if charset (find-encoding charset) (let ((h (value-of a :http-equiv)) (c (value-of a :content))) (if (and h c (string-equal h "content-type")) (charset-in c) nil)))))
			    (if e (return (as-said e)))))
		   (:body (if (> (tk-at tk) 1024) (return nil)))))))))))
(defun xml-encoding (v)				;<?xml ... encoding="..."?>
  (let* ((s (decode-single v 0 (min (length v) 1024) nil)) (end (if (and (> (length s) 5) (string= "<?xml" s :end2 5)) (position #\> s) nil)) (p (if end (search "encoding" s :end2 end) nil)))
    (if p
      (let* ((a (position-if #'(lambda (c) (> (char-code c) 32)) s :start (+ p 8))) (b (if (and a (eql (char s a) #\=)) (position-if #'(lambda (c) (> (char-code c) 32)) s :start (1+ a)) nil))
	     (c (if (and b (member (char s b) '(#\" #\'))) (position (char s b) s :start (1+ b)) nil)) (e (if c (find-encoding (subseq s (1+ b) c)) nil)))
	(if (member e '("UTF-16BE" "UTF-16LE") :test #'equal) "UTF-8" e))
      nil)))
(defun guess-encoding (octets &optional said)	;SAID: what the server said. Gives the name, and how many octets a mark at the start has
  (multiple-value-bind (mark n) (mark-of octets)
    (if mark (values mark n)
      (values (or (and said (find-encoding said)) (meta-encoding octets) (xml-encoding octets) (if (good-utf-8 octets 0 (length octets)) "UTF-8" "windows-1252")) 0))))
(defun decode (octets &optional said)
  "The characters that OCTETS are, and the name of their encoding, which SAID says if nothing at their start does. What's wrong in them becomes the character U+FFFD."
  (let ((v (if (typep octets 'octets) octets (coerce octets 'octets))))
    (multiple-value-bind (name skip) (guess-encoding v said)
      (values (cond ((string= name "UTF-8") (decode-utf-8 v skip (length v))) ((string= name "UTF-16LE") (decode-utf-16 v skip (length v) nil)) ((string= name "UTF-16BE") (decode-utf-16 v skip (length v) t))
		    ((string= name "replacement") (string +unknown+)) ((string= name "x-user-defined") (decode-single v skip (length v) (let ((h (make-array 128))) (dotimes (i 128 h) (setf (svref h i) (+ #xF780 i))))))
		    (t (decode-single v skip (length v) (upper-half name))))
	      name))))

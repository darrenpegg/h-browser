;;; -*- Mode: Lisp; Package: WEB-ADDRESS -*-
;;; The web's addresses (URLs): read, joined to a page's own, changed and written. Written from the URL standard (WHATWG). It stands alone: plain Common Lisp. Ours.
;;; The standard's states are functions here, each going on from a place in the text to the next character that matters, rather than one character at a time.
(defpackage "WEB-ADDRESS" (:use "COMMON-LISP")
  (:export #:parse-address #:address #:address-p #:address-scheme #:address-user #:address-password #:address-host #:address-port #:address-path #:address-query #:address-fragment
	   #:address-text #:address-origin #:address-part #:change-address #:special-p #:same-address-p
	   #:percent-encode #:percent-decode #:query-values #:query-text #:domain-to-ascii))
(in-package "WEB-ADDRESS")
(defconstant +unknown+ (code-char #xFFFD))	;what stands for what could not be read

(defstruct (address (:copier copy-of) (:constructor new-address))
  (scheme "") (user "") (password "") (host nil) (port nil) (segments nil) (query nil) (fragment nil))	;HOST: NIL, or a text, "" too. SEGMENTS: a list of texts, or one text if the path can't be taken apart (mailto:x)
(defmethod print-object ((a address) stream) (print-unreadable-object (a stream) (format stream "ADDRESS ~A" (address-text a))))
(defun default-port (scheme) (cdr (assoc scheme '(("https" . 443) ("http" . 80) ("wss" . 443) ("ws" . 80) ("ftp" . 21)) :test #'string=)))
(defun special-p (a) "Whether A is of a kind the web knows: http, https, ws, wss, ftp or file." (let ((s (address-scheme a))) (or (string= s "file") (and (default-port s) t))))
(defun opaque-p (a) (stringp (address-segments a)))

;;;; Percent signs. Which characters are written so depends on where they are: each place is a bit
(defconstant +control+ 1) (defconstant +in-fragment+ 2) (defconstant +in-query+ 4) (defconstant +in-special-query+ 8) (defconstant +in-path+ 16) (defconstant +in-user+ 32) (defconstant +in-component+ 64) (defconstant +in-form+ 128)
(defvar *places*
  (let ((v (make-array 128 :initial-element 0)))
    (flet ((put (places characters) (map nil #'(lambda (c) (setf (svref v (char-code c)) (logior (svref v (char-code c)) places))) characters)))
      (dotimes (i 32) (setf (svref v i) 255)) (setf (svref v 127) 255)
      (put +in-fragment+ " \"<>`") (put 252 " \"#<>") (put 8 "'") (put 240 "?^`{}") (put 224 "/:;=@[\\]|") (put 192 "$%&+,") (put 128 "!'()~")) v))
(defun place-bit (place) (ecase place (:control 1) (:fragment 2) (:query 4) (:special-query 8) (:path 16) (:user 32) (:component 64) (:form 128)))
(defun octets-of (code use)			;UTF-8
  (cond ((< code #x80) (funcall use code)) ((< code #x800) (funcall use (logior #xC0 (ash code -6))) (funcall use (logior #x80 (logand code 63))))
	(t (let ((code (if (<= #xD800 code #xDFFF) #xFFFD code)))
	     (if (< code #x10000) (funcall use (logior #xE0 (ash code -12))) (progn (funcall use (logior #xF0 (ash code -18))) (funcall use (logior #x80 (logand (ash code -12) 63)))))
	     (funcall use (logior #x80 (logand (ash code -6) 63))) (funcall use (logior #x80 (logand code 63)))))))
(defun encoded (s from to bit)			;S's characters from FROM to TO as they're written there
  (declare (type simple-string s) (fixnum from to bit))
  (flet ((plain (c) (let ((k (char-code c))) (and (< k 128) (= 0 (logand bit (the fixnum (svref *places* k))))))))
    (if (do ((i from (1+ i))) ((>= i to) t) (declare (fixnum i)) (if (plain (schar s i)) nil (return nil))) (subseq s from to)
      (with-output-to-string (out)
	(do ((i from (1+ i))) ((>= i to)) (declare (fixnum i))
	  (let ((c (schar s i))) (if (plain c) (write-char c out) (if (and (= bit 128) (eql c #\Space)) (write-char #\+ out) (octets-of (char-code c) #'(lambda (o) (write-char #\% out) (write-char (char "0123456789ABCDEF" (ash o -4)) out) (write-char (char "0123456789ABCDEF" (logand o 15)) out)))))))))))
(defun percent-encode (text &optional (place :component)) "TEXT as it's written in an address. PLACE: :COMPONENT (anything that must come back as it was), :PATH, :QUERY, :FRAGMENT, :USER, :FORM ..." (encoded (coerce text 'simple-string) 0 (length text) (place-bit place)))
(defun percent-decode (s &optional plus)	;to characters, read as UTF-8. PLUS: a + is a space
  "The text that S stands for, with its %41s undone."
  (let ((n (length s)) (i 0) (more 0) (code 0) (least 0) (out nil))
    (labels ((put (code) (push (code-char code) out)) (broken () (if (> more 0) (progn (setq more 0) (put #xFFFD))))
	     (octet (o)
	       (cond ((and (> more 0) (= (logand o #xC0) #x80) (or (= least 0) (>= (logior (ash code 6) (logand o 63)) least)) (not (and (= more 2) (= code 13) (>= o #xA0))) (not (and (= more 3) (= code 4) (>= o #x90)))) (setq code (logior (ash code 6) (logand o 63)) least 0 more (1- more)) (if (= more 0) (put code)))
		     (t (broken) (cond ((< o #x80) (put o)) ((<= #xC2 o #xDF) (setq more 1 code (logand o 31) least 0)) ((<= #xE0 o #xEF) (setq more 2 code (logand o 15) least (if (= o #xE0) 32 0))) ((<= #xF0 o #xF4) (setq more 3 code (logand o 7) least (if (= o #xF0) 16 0))) (t (put #xFFFD)))))))
      (if (or (find #\% s) (and plus (find #\+ s)))
	(progn (loop (if (>= i n) (return))
		     (let* ((c (char s i)) (a (and (eql c #\%) (< (+ i 2) n) (digit-char-p (char s (+ i 1)) 16))) (b (and a (digit-char-p (char s (+ i 2)) 16))))
		       (cond (b (octet (+ (* 16 a) b)) (incf i 3)) ((and plus (eql c #\+)) (octet 32) (incf i)) (t (broken) (push c out) (incf i)))))
	       (broken) (coerce (nreverse out) 'simple-string))
	s))))

;;;; Hosts
(defun parts-of (s c) (let ((l nil) (from 0)) (loop (let ((e (position c s :start from))) (push (subseq s from e) l) (if e (setq from (1+ e)) (return (nreverse l)))))))
(defun joined (parts between) (with-output-to-string (out) (let ((first t)) (dolist (p parts) (if first (setq first nil) (write-string between out)) (write-string p out)))))
(defun digits-p (s radix) (every #'(lambda (c) (and (< (char-code c) 128) (digit-char-p c radix))) s))
(defun number-4 (s)				;a part of an IPv4 address: 10, 0x0A, 012. NIL if it's none
  (let* ((n (length s)) (hex (and (>= n 2) (eql (char s 0) #\0) (char-equal (char s 1) #\x))) (octal (and (not hex) (>= n 2) (eql (char s 0) #\0))) (from (cond (hex 2) (octal 1) (t 0))) (radix (cond (hex 16) (octal 8) (t 10))))
    (cond ((= n 0) nil) ((= from n) 0) ((digits-p (subseq s from) radix) (parse-integer s :start from :radix radix)) (t nil))))
(defun ends-in-number-p (s) (let* ((l (parts-of s #\.)) (l (if (and (cdr l) (string= (car (last l)) "")) (butlast l) l)) (e (car (last l)))) (or (and (> (length e) 0) (digits-p e 10)) (and (number-4 e) t))))
(defun ipv4 (s)					;as it's written: 1.2.3.4, or NIL
  (let* ((l (parts-of s #\.)) (l (if (and (cdr l) (string= (car (last l)) "")) (butlast l) l)) (k (length l)) (numbers (mapcar #'number-4 l)))
    (if (or (> k 4) (member nil numbers) (some #'(lambda (x) (> x 255)) (butlast numbers)) (>= (car (last numbers)) (expt 256 (- 5 k)))) nil
      (let ((x (car (last numbers))) (place 3)) (dolist (y (butlast numbers)) (incf x (* y (expt 256 place))) (decf place)) (format nil "~D.~D.~D.~D" (ldb (byte 8 24) x) (ldb (byte 8 16) x) (ldb (byte 8 8) x) (ldb (byte 8 0) x))))))
(defun ipv6 (s)					;what's between the brackets; as it's written, with them, or NIL
  (let ((v (make-array 8 :initial-element 0)) (k 0) (gap nil) (i 0) (n (length s)))
    (labels ((now (&optional (d 0)) (if (< (+ i d) n) (char s (+ i d)) nil)) (digit (radix) (let ((c (now))) (and c (< (char-code c) 128) (digit-char-p c radix)))) (wrong () (return-from ipv6 nil)))
      (if (eql (now) #\:) (progn (if (eql (now 1) #\:) nil (wrong)) (incf i 2) (incf k) (setq gap k)))
      (loop
	(if (null (now)) (return)) (if (= k 8) (wrong))
	(if (eql (now) #\:) (progn (if gap (wrong)) (incf i) (incf k) (setq gap k))
	  (let ((x 0) (many 0))
	    (loop (let ((d (and (< many 4) (digit 16)))) (if d (progn (setq x (+ (* 16 x) d)) (incf i) (incf many)) (return))))
	    (cond ((eql (now) #\.)		;the last two as an IPv4 address
		   (if (or (= many 0) (> k 6)) (wrong)) (decf i many)
		   (let ((seen 0))
		     (loop (if (null (now)) (return))
			   (if (> seen 0) (if (and (eql (now) #\.) (< seen 4)) (incf i) (wrong))) (if (digit 10) nil (wrong))
			   (let ((y nil)) (loop (let ((d (digit 10))) (if (null d) (return)) (cond ((null y) (setq y d)) ((= y 0) (wrong)) (t (setq y (+ (* 10 y) d)))) (if (> y 255) (wrong)) (incf i))) (setf (svref v k) (+ (* 256 (svref v k)) y)))
			   (incf seen) (if (member seen '(2 4)) (incf k)))
		     (if (= seen 4) nil (wrong)) (return)))
		  ((eql (now) #\:) (incf i) (if (now) nil (wrong))) ((now) (wrong)))
	    (setf (svref v k) x) (incf k))))
      (if gap (let ((swaps (- k gap))) (setq k 7) (loop (if (or (= k 0) (<= swaps 0)) (return)) (rotatef (svref v k) (svref v (+ gap swaps -1))) (decf k) (decf swaps))) (if (= k 8) nil (wrong)))
      (let ((best nil) (size 1) (i 0))		;the longest run of zeros is left out
	(loop (if (>= i 8) (return)) (let ((e i)) (loop (if (and (< e 8) (eql 0 (svref v e))) (incf e) (return))) (if (> (- e i) size) (setq best i size (- e i))) (setq i (max e (1+ i)))))
	(with-output-to-string (out)
	  (write-char #\[ out)
	  (let ((i 0)) (loop (if (>= i 8) (return)) (if (eql i best) (progn (write-string (if (= i 0) "::" ":") out) (incf i size)) (progn (format out "~(~X~)" (svref v i)) (if (< i 7) (write-char #\: out)) (incf i)))))
	  (write-char #\] out))))))
(defun forbidden-p (c) (or (< (char-code c) 1) (find c '(#\Tab #\Newline #\Return #\Space #\# #\/ #\: #\< #\> #\? #\@ #\[ #\\ #\] #\^ #\|))))
(defun forbidden-in-domain-p (c) (or (forbidden-p c) (< (char-code c) 32) (eql c #\%) (= (char-code c) 127)))
(defun punycode (s)				;RFC 3492. NIL if the numbers get out of hand
  (let* ((plain (remove-if #'(lambda (c) (> (char-code c) 127)) s)) (b (length plain)) (h b) (n 128) (delta 0) (bias 72) (out (nreverse (coerce plain 'list))))
    (if (> b 0) (push #\- out))
    (flet ((adapt (delta many first) (let ((d (floor delta (if first 700 2))) (k 0)) (incf d (floor d many)) (loop (if (> d 455) (setq d (floor d 35) k (+ k 36)) (return))) (+ k (floor (* 36 d) (+ d 38))))))
      (loop
	(if (>= h (length s)) (return))
	(let ((m (reduce #'min (remove-if #'(lambda (x) (< x n)) (map 'list #'char-code s))))) (incf delta (* (- m n) (1+ h))) (setq n m)
	  (loop for c across s do
	    (if (< (char-code c) n) (incf delta))
	    (if (= (char-code c) n)
	      (let ((q delta) (k 36)) (loop (let ((limit (cond ((<= k bias) 1) ((>= k (+ bias 26)) 26) (t (- k bias))))) (if (< q limit) (return)) (multiple-value-bind (more d) (floor (- q limit) (- 36 limit)) (push (char "abcdefghijklmnopqrstuvwxyz0123456789" (+ limit d)) out) (setq q more k (+ k 36)))))
		(push (char "abcdefghijklmnopqrstuvwxyz0123456789" q) out) (setq bias (adapt delta (1+ h) (= h b)) delta 0) (incf h))))
	  (incf delta) (incf n))))
    (coerce (nreverse out) 'simple-string)))
(defvar *domains* (let ((p (find-package "UNICODE"))) (if p (find-symbol "DOMAIN-TO-ASCII" p) nil)))	;who knows what a domain with letters outside ASCII is to the network: Heartwood's formats/text/. Without it such a domain is only made small and written as xn--
(defun domain-to-ascii (s)
  "The domain S as the network knows it, or NIL if it can't be one."
  (cond ((every #'(lambda (c) (< (char-code c) 128)) s) (string-downcase s)) (*domains* (funcall *domains* s))
	(t (joined (mapcar #'(lambda (l) (if (every #'(lambda (c) (< (char-code c) 128)) l) l (concatenate 'string "xn--" (punycode l)))) (parts-of (substitute-if #\. #'(lambda (c) (member (char-code c) '(#x3002 #xFF0E #xFF61))) (string-downcase s)) #\.)) "."))))
(defun host-of (s opaque)			;as it's written, or NIL
  (let ((n (length s)))
    (cond ((and (> n 0) (eql (char s 0) #\[)) (if (eql (char s (1- n)) #\]) (ipv6 (subseq s 1 (1- n))) nil))
	  (opaque (if (some #'forbidden-p s) nil (encoded s 0 n +control+)))
	  (t (let* ((s (percent-decode s)) (d (if (find +unknown+ s) nil (domain-to-ascii s)))) (cond ((or (null d) (string= d "") (some #'forbidden-in-domain-p d)) nil) ((ends-in-number-p d) (ipv4 d)) (t (coerce d 'simple-string))))))))

;;;; Reading
(defun letter-p (c) (and c (or (char<= #\a c #\z) (char<= #\A c #\Z))))
(defun drive-p (s from to &optional written) (and (= (- to from) 2) (letter-p (char s from)) (or (eql (char s (1+ from)) #\:) (and (not written) (eql (char s (1+ from)) #\|)))))	;C: or C|
(defun drive-there-p (s i) (and (>= (length s) (+ i 2)) (drive-p s i (+ i 2)) (or (= (length s) (+ i 2)) (find (char s (+ i 2)) "/\\?#"))))
(defun one-dot-p (s) (or (string= s ".") (string-equal s "%2e")))
(defun two-dots-p (s) (and (<= 2 (length s) 6) (member s '(".." ".%2e" "%2e." "%2e%2e") :test #'string-equal)))
(defun clean (s ends)				;without tabs and new lines anywhere, nor, with ENDS, spaces and controls around
  (let* ((n (length s)) (a 0))
    (if ends (progn (loop (if (and (< a n) (<= (char-code (char s a)) 32)) (incf a) (return))) (loop (if (and (> n a) (<= (char-code (char s (1- n))) 32)) (decf n) (return)))))
    (let ((s (if (and (= a 0) (= n (length s))) s (subseq s a n)))) (coerce (if (find-if #'(lambda (c) (member (char-code c) '(9 10 13))) s) (remove-if #'(lambda (c) (member (char-code c) '(9 10 13))) s) s) 'simple-string))))
(defun read-into (u s base start)		;START: NIL for a whole address, or which part's being changed. True if it's right; U is changed as far as it was
  (declare (type simple-string s))
  (let ((n (length s)) (path (if (opaque-p u) nil (reverse (address-segments u)))) (special (special-p u)))	;PATH: backwards
    (declare (fixnum n))
    (labels
	((at (i) (if (< i n) (schar s i) nil)) (over () (return-from read-into nil)) (done () (if (opaque-p u) nil (setf (address-segments u) (reverse path))) (return-from read-into t))
	 (slash (c) (or (eql c #\/) (and special (eql c #\\)))) (end (c) (or (null c) (eql c #\/) (eql c #\?) (eql c #\#) (and special (eql c #\\)))) (credentials () (or (string/= (address-user u) "") (string/= (address-password u) "")))
	 (scheme= (x) (string= (address-scheme u) x)) (shorten () (if (and (scheme= "file") path (null (cdr path)) (drive-p (car path) 0 (length (car path)) t)) nil (pop path)))
	 (like-base (&optional query) (setf (address-user u) (address-user base) (address-password u) (address-password base) (address-host u) (address-host base) (address-port u) (address-port base)) (if query (setf path (reverse (address-segments base)) (address-query u) (address-query base))))
	 (scheme (i)
	   (let ((e i)) (loop (let ((c (at e))) (if (and c (or (letter-p c) (and (> e i) (or (char<= #\0 c #\9) (find c "+-."))))) (incf e) (return))))
	     (if (and (> e i) (eql (at e) #\:))
	       (let* ((name (string-downcase (subseq s i e))) (known (or (string= name "file") (default-port name))))
		 (if start (progn (if (or (not (eq (and known t) (and special t))) (and (or (credentials) (address-port u)) (string= name "file")) (and (scheme= "file") (equal (address-host u) ""))) (done))
				  (setf (address-scheme u) name) (if (eql (address-port u) (default-port name)) (setf (address-port u) nil)) (done)))
		 (setf (address-scheme u) name special (and known t)) (incf e)
		 (cond ((string= name "file") (file e))
		       ((and special base (string= (address-scheme base) name)) (if (and (eql (at e) #\/) (eql (at (1+ e)) #\/)) (slashes (+ e 2)) (relative e)))
		       (special (slashes e)) ((eql (at e) #\/) (if (eql (at (1+ e)) #\/) (authority (+ e 2)) (path (1+ e)))) (t (opaque e))))
	       (cond (start (over)) ((or (null base) (and (opaque-p base) (not (eql (at i) #\#)))) (over))
		     ((opaque-p base) (setf (address-scheme u) (address-scheme base) (address-segments u) (address-segments base) (address-query u) (address-query base)) (fragment (1+ i)))
		     (t (setf (address-scheme u) (address-scheme base) special (special-p base)) (if (scheme= "file") (file i) (relative i)))))))
	 (relative (i)
	   (let ((c (at i)))
	     (cond ((slash c) (let ((d (at (1+ i)))) (cond ((and special (slash d)) (slashes (+ i 2))) ((eql d #\/) (authority (+ i 2))) (t (like-base) (path (1+ i))))))
		   (t (like-base t) (cond ((eql c #\?) (query (1+ i))) ((eql c #\#) (fragment (1+ i))) (c (setf (address-query u) nil) (shorten) (path i)) (t (done)))))))
	 (slashes (i) (loop (if (slash (at i)) (incf i) (return))) (authority i))
	 (authority (i)
	   (let* ((e (or (position-if #'end s :start i) n)) (sign (position #\@ s :start i :end e :from-end t)))
	     (if sign (let ((colon (position #\: s :start i :end sign))) (if (= (1+ sign) e) (over)) (setf (address-user u) (encoded s i (or colon sign) +in-user+)) (if colon (setf (address-password u) (encoded s (1+ colon) sign +in-user+)))))
	     (host (if sign (1+ sign) i))))
	 (host (i)
	   (if (and start (scheme= "file")) (file-host i))
	   (let ((e i) (inside nil))
	     (loop (let ((c (at e))) (cond ((or (end c) (and (eql c #\:) (not inside))) (return)) ((eql c #\[) (setq inside t)) ((eql c #\]) (setq inside nil))) (incf e)))
	     (let ((colon (eql (at e) #\:)))
	       (if (and (= e i) (or colon special (and start (or (credentials) (address-port u))))) (over)) (if (and colon (eq start :name)) (over))
	       (setf (address-host u) (if (= e i) "" (or (host-of (subseq s i e) (not special)) (over)))) (cond (colon (port (1+ e))) (start (done)) (t (path-start e))))))
	 (port (i)
	   (let* ((e (or (position-if-not #'(lambda (c) (char<= #\0 c #\9)) s :start i) n)))
	     (if (or start (end (at e))) nil (over))
	     (if (> e i) (let ((p (parse-integer s :start i :end e))) (if (> p 65535) (over)) (setf (address-port u) (if (eql p (default-port (address-scheme u))) nil p)) (if start (done))))
	     (if start (over)) (path-start e)))
	 (file (i)
	   (setf (address-scheme u) "file" (address-host u) "") (setq special t)
	   (let ((c (at i)) (same (and base (string= (address-scheme base) "file"))))
	     (cond ((slash c)
		    (if (slash (at (1+ i))) (file-host (+ i 2))
		      (progn (if same (progn (setf (address-host u) (address-host base)) (let ((first (car (address-segments base)))) (if (and first (not (drive-there-p s (1+ i))) (drive-p first 0 (length first) t)) (push first path))))) (path (1+ i)))))
		   (same (setf (address-host u) (address-host base) path (reverse (address-segments base)) (address-query u) (address-query base))
			 (cond ((eql c #\?) (query (1+ i))) ((eql c #\#) (fragment (1+ i))) (c (setf (address-query u) nil) (if (drive-there-p s i) (setq path nil) (shorten)) (path i)) (t (done))))
		   (t (path i)))))
	 (file-host (i)
	   (let ((e (or (position-if #'(lambda (c) (find c "/\\?#")) s :start i) n)))
	     (cond ((and (not start) (drive-p s i e)) (path i))
		   (t (let ((h (if (= e i) "" (or (host-of (subseq s i e) nil) (over))))) (setf (address-host u) (if (string= h "localhost") "" h)) (if start (done) (path-start e)))))))
	 (path-start (i)
	   (let ((c (at i)))
	     (cond (special (path (if (slash c) (1+ i) i))) ((and (not start) (eql c #\?)) (query (1+ i))) ((and (not start) (eql c #\#)) (fragment (1+ i))) (c (path (if (eql c #\/) (1+ i) i)))
		   (t (if (and start (null (address-host u))) (push "" path)) (done)))))
	 (path (i)
	   (loop
	     (let* ((e (or (position-if #'(lambda (c) (or (eql c #\/) (and special (eql c #\\)) (and (not start) (or (eql c #\?) (eql c #\#))))) s :start i) n)) (c (at e)) (more (slash c)) (part (encoded s i e +in-path+)))
	       (cond ((two-dots-p part) (shorten) (if more nil (push "" path))) ((one-dot-p part) (if more nil (push "" path)))
		     (t (push (if (and (null path) (scheme= "file") (drive-p part 0 (length part))) (concatenate 'string (subseq part 0 1) ":") part) path)))
	       (cond ((null c) (done)) (more (setq i (1+ e))) ((eql c #\?) (query (1+ e))) (t (fragment (1+ e)))))))
	 (opaque (i)
	   (let* ((e (or (position-if #'(lambda (c) (find c "?#")) s :start i) n)) (part (encoded s i e +control+)) (last (1- (length part))))
	     (setf (address-segments u) (if (and (< e n) (>= last 0) (eql (char part last) #\Space)) (concatenate 'string (subseq part 0 last) "%20") part))
	     (cond ((= e n) (done)) ((eql (at e) #\?) (query (1+ e))) (t (fragment (1+ e))))))
	 (query (i) (let ((e (or (and (not start) (position #\# s :start i)) n))) (setf (address-query u) (encoded s i e (if special +in-special-query+ +in-query+))) (if (< e n) (fragment (1+ e)) (done))))
	 (fragment (i) (setf (address-fragment u) (encoded s i n +in-fragment+)) (done)))
      (ecase start ((nil :scheme) (scheme 0)) ((:host :name) (host 0)) (:port (port 0)) (:path (path-start 0)) (:query (query 0)) (:fragment (fragment 0))))))
(defun parse-address (text &optional base)
  "The address that TEXT is, or NIL if it's none. BASE, another address or a text: what it's joined to if it's only a part of one, such as ../a.html."
  (let ((base (if (stringp base) (or (parse-address base) (return-from parse-address nil)) base)) (u (new-address))) (if (read-into u (clean text t) base nil) u nil)))

;;;; Writing
(defun address-path (a) "Its path: /a/b.html" (let ((l (address-segments a))) (if (stringp l) l (with-output-to-string (out) (dolist (p l) (write-char #\/ out) (write-string p out))))))
(defun address-text (a &key (fragment t))
  "The whole address as a text. FRAGMENT NIL: without what's after #."
  (with-output-to-string (out)
    (flet ((put (&rest l) (dolist (x l) (write-string x out))))
      (put (address-scheme a) ":")
      (if (address-host a)
	(progn (put "//") (if (or (string/= (address-user a) "") (string/= (address-password a) "")) (progn (put (address-user a)) (if (string/= (address-password a) "") (put ":" (address-password a))) (put "@"))) (put (address-host a)) (if (address-port a) (format out ":~D" (address-port a))))
	(if (and (consp (address-segments a)) (cdr (address-segments a)) (string= (car (address-segments a)) "")) (put "/.")))
      (put (address-path a)) (if (address-query a) (put "?" (address-query a))) (if (and fragment (address-fragment a)) (put "#" (address-fragment a))))))
(defun same-address-p (a b &key (fragment t)) (string= (address-text a :fragment fragment) (address-text b :fragment fragment)))
(defun host-and-port (a) (if (address-host a) (format nil "~A~@[:~D~]" (address-host a) (address-port a)) ""))
(defun address-origin (a)			;whom a page may trust as itself. NIL if it's like no other
  "Scheme, host and port, as a text; two pages with the same one may see each other. NIL: like no other, not even itself."
  (cond ((string= (address-scheme a) "blob") (let ((b (parse-address (address-path a)))) (if (and b (member (address-scheme b) '("http" "https") :test #'string=)) (address-origin b) nil)))
	((default-port (address-scheme a)) (concatenate 'string (address-scheme a) "://" (host-and-port a)))))

;;;; Its parts by the names that scripts use, and changing them
(defun address-part (a part)
  "One part of A as a script sees it. PART: :HREF :ORIGIN :PROTOCOL :USERNAME :PASSWORD :HOST :HOSTNAME :PORT :PATHNAME :SEARCH or :HASH."
  (flet ((with (mark x) (if (or (null x) (string= x "")) "" (concatenate 'string mark x))))
    (ecase part (:href (address-text a)) (:origin (or (address-origin a) "null")) (:protocol (concatenate 'string (address-scheme a) ":")) (:username (address-user a)) (:password (address-password a)) (:host (host-and-port a)) (:hostname (or (address-host a) ""))
      (:port (if (address-port a) (format nil "~D" (address-port a)) "")) (:pathname (address-path a)) (:search (with "?" (address-query a))) (:hash (with "#" (address-fragment a))))))
(defun change-address (a part value)
  "Changes one part of A, as a script does; what can't be is left as it was. Gives A, or NIL if :HREF isn't an address."
  (let ((value (coerce value 'simple-string)) (closed (or (null (address-host a)) (string= (address-host a) "") (string= (address-scheme a) "file"))))
    (flet ((into (start &optional (s value)) (read-into a (clean s nil) nil start)) (without (mark) (if (and (> (length value) 0) (eql (char value 0) mark)) (subseq value 1) value)))
      (ecase part
	(:href (let ((b (parse-address value))) (if (null b) (return-from change-address nil))
		 (setf (address-scheme a) (address-scheme b) (address-user a) (address-user b) (address-password a) (address-password b) (address-host a) (address-host b) (address-port a) (address-port b) (address-segments a) (address-segments b) (address-query a) (address-query b) (address-fragment a) (address-fragment b))))
	(:protocol (into :scheme (concatenate 'string value ":"))) (:username (if closed nil (setf (address-user a) (percent-encode value :user)))) (:password (if closed nil (setf (address-password a) (percent-encode value :user))))
	(:host (if (opaque-p a) nil (into :host))) (:hostname (if (opaque-p a) nil (into :name))) (:port (cond (closed nil) ((string= value "") (setf (address-port a) nil)) (t (into :port))))
	(:pathname (if (opaque-p a) nil (progn (setf (address-segments a) nil) (into :path)))) (:search (if (string= value "") (setf (address-query a) nil) (into :query (without #\?)))) (:hash (if (string= value "") (setf (address-fragment a) nil) (into :fragment (without #\#)))))
      a)))

;;;; What a form sends: a=1&b=2
(defun query-values (text)
  "The names and values in an address's query, or in what a form sends: ((\"a\" . \"1\") ...)."
  (let ((l nil)) (dolist (p (parts-of text #\&) (nreverse l)) (if (string= p "") nil (let ((e (position #\= p))) (push (cons (percent-decode (subseq p 0 e) t) (if e (percent-decode (subseq p (1+ e)) t) "")) l))))))
(defun query-text (values) "The other way: a text of names and values, as a form sends it." (joined (mapcar #'(lambda (p) (concatenate 'string (percent-encode (car p) :form) "=" (percent-encode (cdr p) :form))) values) "&"))

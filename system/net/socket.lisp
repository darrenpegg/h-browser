;;; -*- Mode: Lisp; Package: WEB-NET -*-
;;; A connection that stays open for messages both ways: ws: and wss:. Written from RFC 6455 (IETF), and FIPS 180-4 for SHA-1, which only shows that the other side knows this protocol. Ours.
;;; It has a process of its own, which alone reads and writes it. What it has to send comes to its mailbox; what has come it tells a function.
(in-package "WEB-NET")
(export '(run-socket socket-address))

(defconstant +most-message+ 100000000)		;octets; more, and the connection's ended
(defun octets (n) (make-array n :element-type '(unsigned-byte 8)))
(defun sha-1 (v)
  (let* ((n (length v)) (whole (* 64 (ceiling (+ n 9) 64))) (m (octets whole)) (h (list #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0)) (w (make-array 80)))
    (fill m 0) (replace m v) (setf (aref m n) 128) (dotimes (i 8) (setf (aref m (- whole 1 i)) (logand 255 (ash (* 8 n) (* -8 i)))))
    (flet ((turn (x k) (logand #xFFFFFFFF (logior (ash x k) (ash x (- k 32))))))
      (loop for from from 0 below whole by 64 do
	(dotimes (i 16) (setf (aref w i) (logior (ash (aref m (+ from (* 4 i))) 24) (ash (aref m (+ from (* 4 i) 1)) 16) (ash (aref m (+ from (* 4 i) 2)) 8) (aref m (+ from (* 4 i) 3)))))
	(loop for i from 16 below 80 do (setf (aref w i) (turn (logxor (aref w (- i 3)) (aref w (- i 8)) (aref w (- i 14)) (aref w (- i 16))) 1)))
	(destructuring-bind (a b c d e) h
	  (dotimes (i 80)
	    (multiple-value-bind (f k) (cond ((< i 20) (values (logior (logand b c) (logand (logxor b #xFFFFFFFF) d)) #x5A827999)) ((< i 40) (values (logxor b c d) #x6ED9EBA1)) ((< i 60) (values (logior (logand b c) (logand b d) (logand c d)) #x8F1BBCDC)) (t (values (logxor b c d) #xCA62C1D6)))
	      (let ((x (logand #xFFFFFFFF (+ (turn a 5) f e k (aref w i))))) (setq e d d c c (turn b 30) b a a x))))
	  (setq h (mapcar #'(lambda (x y) (logand #xFFFFFFFF (+ x y))) h (list a b c d e))))))
    (let ((out (octets 20))) (loop for x in h for i from 0 by 4 do (dotimes (k 4) (setf (aref out (+ i k)) (logand 255 (ash x (- (* 8 k) 24)))))) out)))
(defun base-64 (v)
  (with-output-to-string (o)
    (loop for i from 0 below (length v) by 3 do
      (let* ((left (- (length v) i)) (x (logior (ash (aref v i) 16) (if (> left 1) (ash (aref v (+ i 1)) 8) 0) (if (> left 2) (aref v (+ i 2)) 0))))
	(dotimes (k 4) (write-char (if (> k left) #\= (char "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" (logand 63 (ash x (- (* 6 k) 18))))) o))))))
(defun answer-key (key) (base-64 (sha-1 (map '(vector (unsigned-byte 8)) #'char-code (concatenate 'string key "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))))
(defun socket-address (text)			;the address for http or https that's the same place, or NIL
  (let* ((i (position #\: text)) (kind (and i (string-downcase (subseq text 0 i)))) (x (cdr (assoc kind '(("ws" . "http") ("wss" . "https") ("http" . "http") ("https" . "https")) :test #'equal)))) (if x (concatenate 'string x (subseq text i)) nil)))

(defun frame (kind v mask)			;a whole message of ours, as octets: masked by four octets nobody can guess, as clients' have to be
  (let* ((n (length v)) (head (cond ((< n 126) 2) ((< n 65536) 4) (t 10))) (f (octets (+ head 4 n))))
    (setf (aref f 0) (logior 128 kind) (aref f 1) (logior 128 (cond ((< n 126) n) ((< n 65536) 126) (t 127))))
    (if (> head 2) (dotimes (i (- head 2)) (setf (aref f (- head 1 i)) (logand 255 (ash n (* -8 i))))))
    (replace f mask :start1 head) (dotimes (i n f) (setf (aref f (+ head 4 i)) (logxor (aref v i) (aref mask (logand i 3)))))))

(defun run-socket (address &key origin protocols box tell stop random page)
  "Opens a connection to ADDRESS, one for http or https, and stays with it till it's closed. BOX gets (:text TEXT), (:octets V) or (:close CODE REASON). TELL is called with :OPEN and the protocol that was chosen, :TEXT and a text, :OCTETS and them, and in the end :CLOSED, a code, a reason and whether it was in good order.
STOP: a function that says whether it's to end at once. RANDOM: a function that gives N octets nobody can guess."
  (let ((number nil) (code 1006) (reason "") (clean nil))
    (unwind-protect
	 (handler-case
	   (multiple-value-bind (safe host port path place) (http::parse-url address)
	     (let* ((name (kernel::c-string host)) (key (base-64 (funcall random 16))) (a (parse-address address)) (from (and page (parse-address page))) (cross (and from (address-host from) (not (same-site-p a from)))) (cookies (if (and *cookies-from* (not (and cross (eq *cookies-from* :own)))) (ask-jar 'told-cookies a cross nil) nil)))
	       (setq number (kernel::%hal 80 (kernel::data-address name) port (if safe 1 0))) (if (< number 0) (trouble "There are too many connections"))
	       (let ((line (http::make-line :number number :stop stop :patience 30)) (parts nil) (size 0) (kind nil) (closing nil))
		 (labels ((put (v) (if (= 1 (kernel::%hal 82 number (kernel::data-address v) (length v))) nil (trouble "The connection failed")))
			  (send (kind v) (put (frame kind v (funcall random 4))))
			  (close-it (c why) (if closing nil (progn (setq closing (get-internal-real-time)) (send 8 (if c (concatenate '(simple-array (unsigned-byte 8) (*)) (list (ash c -8) (logand c 255)) (http::text-octets why)) (octets 0))))))
			  (wrong (c why) (setq code 1006 reason why) (close-it c why) (return-from run-socket nil))
			  (bytes (n) (let ((v (octets n)) (at 0)) (http::give-part line n #'(lambda (o i j) (replace v o :start1 at :start2 i :end2 j) (incf at (- j i)))) v))
			  (big (v) (let ((x 0)) (dotimes (i (length v) x) (setq x (+ (* 256 x) (aref v i))))))
			  (one-frame ()
			    (let* ((h (bytes 2)) (last (logtest 128 (aref h 0))) (op (logand 15 (aref h 0))) (n (logand 127 (aref h 1))))
			      (if (or (logtest 112 (aref h 0)) (logtest 128 (aref h 1)) (and (>= op 8) (or (not last) (> n 125)))) (wrong 1002 "The other side doesn't keep to the protocol"))
			      (let ((n (case n (126 (big (bytes 2))) (127 (big (bytes 8))) (t n))))
				(if (> (+ n size) +most-message+) (wrong 1009 "A message is too long"))
				(let ((v (bytes n)))
				  (case op
				    ((0 1 2) (if (eq (= op 0) (null kind)) (wrong 1002 "A message's parts are in disorder")) (if (/= op 0) (setq kind op)) (push v parts) (incf size n)
				     (if last (let ((all (octets size)) (at size)) (dolist (p parts) (decf at (length p)) (replace all p :start1 at)) (let ((k kind)) (setq parts nil size 0 kind nil) (if closing nil (if (= k 1) (funcall tell :text (http::octets-text all)) (funcall tell :octets all)))))))
				    (8 (if (>= n 2) (setq code (big (subseq v 0 2)) reason (http::octets-text v 2)) (setq code 1005)) (setq clean t) (close-it (if (>= n 2) code nil) "") (return-from run-socket nil))
				    (9 (if closing nil (send 10 v))) (10 nil) (t (wrong 1002 "That kind of message isn't known"))))))))
		   (http::await line 0 "to the other side" 20)
		   (put (http::text-octets (let ((end (coerce (list (code-char 13) (code-char 10)) 'string))) (format nil "~{~A~}" (loop for h in (list (format nil "GET ~A HTTP/1.1" path) (concatenate 'string "Host: " place) "Upgrade: websocket" "Connection: Upgrade" "Sec-WebSocket-Version: 13" (concatenate 'string "Sec-WebSocket-Key: " key) (and origin (concatenate 'string "Origin: " origin)) "User-Agent: Mozilla/5.0" (and protocols (format nil "Sec-WebSocket-Protocol: ~{~A~^, ~}" protocols)) (and cookies (concatenate 'string "Cookie: " cookies)) "") if h append (list h end))))))
		   (let* ((first (http::text-line line)) (theirs (http::read-headers line)) (chosen (http::header-in "Sec-WebSocket-Protocol" theirs)))
		     (if (and (> (length first) 11) (string= "101" first :start2 9 :end2 12) (string-equal "websocket" (or (http::header-in "Upgrade" theirs) "")) (equal (answer-key key) (http::header-in "Sec-WebSocket-Accept" theirs)) (or (null chosen) (member chosen protocols :test #'string=)) (null (http::header-in "Sec-WebSocket-Extensions" theirs))) nil
		       (trouble "It doesn't answer as a socket does: ~A" first))
		     (funcall tell :open (or chosen "")))
		   (setf (http::line-patience line) 60)
		   (loop
		     (loop (multiple-value-bind (m there) (kernel:receive-message box 0) (if (null there) (return)) (if closing nil (ecase (first m) (:text (send 1 (http::text-octets (second m)))) (:octets (send 2 (second m))) (:close (close-it (second m) (or (third m) "")))))))
		     (if (and closing (> (- (get-internal-real-time) closing) (* 5 internal-time-units-per-second))) (return))
		     (http::check line)
		     (if (or (< (http::line-at line) (http::line-end line)) (/= 0 (kernel::%hal 81 number 1 50))) (if (http::more-octets line) (one-frame) (return))))))))
	   (error (c) (if (string= reason "") (setq reason (princ-to-string c)))))
      (if number (kernel::%hal 84 number))
      (funcall tell :closed code (if clean reason "") clean reason))))

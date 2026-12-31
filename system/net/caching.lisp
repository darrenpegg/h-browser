;;; -*- Mode: Lisp; Package: WEB-CACHING -*-
;;; What HTTP says of answers that are kept: whether one may be, how long it's good, and how it's asked whether it still is. Only the rules: it neither asks nor keeps. Written from RFC 9111 (caching) and 9110 (validators, Vary). Ours.
;;; A kept answer is its octets, in a WEB-STORE, and these notes: its headers by name; and "status", "url" (where it came from), "asked" and "come" (when), and "vary: NAME" (what was asked with), which no header can be called.
(defpackage "WEB-CACHING" (:use "COMMON-LISP" "WEB-COOKIES") (:export #:may-keep-p #:notes-of #:note #:headers-of #:fits-request-p #:fresh-p #:must-ask-p #:asking-headers #:renewed-notes #:control #:first-header))
(in-package "WEB-CACHING")

(defun trimmed (s) (string-trim '(#\Space #\Tab) s))
(defun first-header (name headers) (cdr (assoc name headers :test #'string-equal)))
(defun all-headers (name headers) (loop for (n . v) in headers when (string-equal n name) collect v))
(defun list-in (texts)				;"a, b=\"x, y\"" -> ("a" "b=\"x, y\"")
  (let ((l nil))
    (dolist (s texts (nreverse l))
      (let ((from 0) (quoted nil) (i 0) (n (length s)))
	(flet ((ends (to) (let ((x (trimmed (subseq s from to)))) (if (string/= x "") (push x l)))))
	  (loop (if (>= i n) (return (ends n)))
		(let ((c (char s i))) (cond (quoted (if (char= c #\\) (incf i) (if (char= c #\") (setq quoted nil)))) ((char= c #\") (setq quoted t)) ((char= c #\,) (ends i) (setq from (1+ i)))))
		(incf i)))))))
(defun control (headers)			;of Cache-Control: (("max-age" . "60") ("no-store"))
  (mapcar #'(lambda (x) (let ((p (position #\= x))) (cons (string-downcase (trimmed (subseq x 0 p))) (if p (string-trim "\"" (trimmed (subseq x (1+ p)))) nil)))) (list-in (all-headers "Cache-Control" headers))))
(defun told (name headers) (assoc name (control headers) :test #'string=))
(defun seconds-in (s) (if (and s (> (length s) 0) (every #'digit-char-p s)) (min (parse-integer s) 2147483648) nil))

(defvar *lasting* '(200 203 204 300 301 308 404 405 410 414 501))	;those that may be kept though they don't say for how long
(defun lifetime (status headers come)		;for how many seconds from when it was made it's good; and true if it says so itself
  (let ((c (control headers)) (made (or (read-date (or (first-header "Date" headers) "")) come)))
    (let ((age (assoc "max-age" c :test #'string=)) (expires (first-header "Expires" headers)) (changed (read-date (or (first-header "Last-Modified" headers) ""))))
      (cond (age (values (or (seconds-in (cdr age)) 0) t))
	    (expires (values (max 0 (- (or (read-date expires) 0) made)) t))	;what isn't a date is long past
	    ((and changed (member status *lasting*) (< changed made)) (values (min (floor (- made changed) 10) 86400) nil))	;a guess that the RFC allows: a tenth of how long it hasn't changed, a day at most
	    (t (values 0 nil))))))
(defun may-keep-p (method status asked headers)	;ASKED: the headers it was asked with
  (and (string= method "GET") (member status '(200 203 300 301 302 303 307 308 404 410)) (not (told "no-store" headers)) (not (told "no-store" asked)) (not (member "*" (list-in (all-headers "Vary" headers)) :test #'string=))
       (or (told "max-age" headers) (told "public" headers) (told "private" headers) (first-header "Expires" headers) (member status *lasting*)) t))
(defvar *not-kept* '("Set-Cookie" "Connection" "Keep-Alive" "Transfer-Encoding" "Content-Encoding" "Content-Length" "Trailer" "Upgrade" "Proxy-Authenticate" "Proxy-Connection" "TE"))	;they were of the way here, or for once. The octets are kept unpacked
(defun kept-headers (headers) (remove-if #'(lambda (h) (or (member (car h) *not-kept* :test #'string-equal) (find #\: (car h)))) headers))
(defun notes-of (status url headers asked-with asked come)
  (append (list (cons ":status" (princ-to-string status)) (cons ":url" url) (cons ":asked" (princ-to-string asked)) (cons ":come" (princ-to-string come)))
	  (mapcar #'(lambda (n) (cons (concatenate 'string ":vary:" (string-downcase n)) (or (first-header n asked-with) ""))) (list-in (all-headers "Vary" headers)))
	  (kept-headers headers)))
(defun note (name notes) (cdr (assoc name notes :test #'string=)))
(defun number-noted (name notes) (or (seconds-long (note name notes)) 0))
(defun seconds-long (s) (if (and s (> (length s) 0) (every #'digit-char-p s)) (parse-integer s) nil))
(defun headers-of (notes) (remove-if #'(lambda (n) (char= (char (car n) 0) #\:)) (remove "" notes :key #'car :test #'string=)))
(defun fits-request-p (notes asked-with)	;would it have been the same answer?
  (every #'(lambda (n) (or (< (length (car n)) 6) (string/= ":vary:" (subseq (car n) 0 6)) (string= (cdr n) (or (first-header (subseq (car n) 6) asked-with) "")))) notes))
(defun age-of (notes now)			;RFC 9111, 4.2.3
  (let* ((h (headers-of notes)) (come (number-noted ":come" notes)) (asked (number-noted ":asked" notes)) (made (or (read-date (or (first-header "Date" h) "")) come)))
    (+ (max 0 (- come made) (+ (or (seconds-in (first-header "Age" h)) 0) (max 0 (- come asked)))) (max 0 (- now come)))))
(defun fresh-p (notes now) (let ((h (headers-of notes))) (and (not (told "no-cache" h)) (<= (number-noted ":come" notes) (+ now 60)) (> (lifetime (number-noted ":status" notes) h (number-noted ":come" notes)) (age-of notes now)))))	;a clock that was set back makes nothing fresh for ever
(defun must-ask-p (notes) (let ((h (headers-of notes))) (and (or (told "must-revalidate" h) (told "no-cache" h)) t)))	;one that's old isn't to be used though nobody answers
(defun asking-headers (notes)			;what's asked besides, for an answer such as "it hasn't changed"; NIL if it can't be
  (let* ((h (headers-of notes)) (tag (first-header "ETag" h)) (changed (first-header "Last-Modified" h))) (append (if tag (list (cons "If-None-Match" tag))) (if changed (list (cons "If-Modified-Since" changed))))))
(defun renewed-notes (notes headers asked come)	;after a 304 with HEADERS
  (let* ((new (kept-headers headers)) (old (remove-if #'(lambda (n) (or (member (car n) '(":asked" ":come") :test #'string=) (find (car n) new :key #'car :test #'string-equal))) notes)))
    (append (list (cons ":asked" (princ-to-string asked)) (cons ":come" (princ-to-string come))) old new)))

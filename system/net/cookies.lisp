;;; -*- Mode: Lisp; Package: WEB-COOKIES -*-
;;; Cookies: what a site asks to be told again. A jar has them; it's told what came with an answer, and says what goes with a request. Written from RFC 6265 and its successor's draft (6265bis: SameSite, prefixes, limits). Uses addresses, and a store to keep them in. Ours.
;;; No list of public suffixes comes with it: which domains belong to many (co.uk, github.io) is told by a rule and a few names, SHARED-DOMAIN-P.
(defpackage "WEB-COOKIES" (:use "COMMON-LISP" "WEB-ADDRESS" "WEB-STORE")
  (:export #:jar #:open-jar #:cookies-for #:take-cookies #:cookie-text #:all-cookies #:forget-cookies #:cookie #:cookie-name #:cookie-value #:cookie-domain #:cookie-path #:cookie-expires #:cookie-secure #:cookie-hidden #:cookie-same-site #:read-date #:site-of #:same-site-p))
(in-package "WEB-COOKIES")

;;;; Dates, however they're written: also those of HTTP's headers
(defvar *months* '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))
(defun digits-at (s i most)			;a number of so many digits at most, and where it ends; NIL if there's none, or it's longer
  (let ((e (or (position-if-not #'(lambda (c) (char<= #\0 c #\9)) s :start i) (length s)))) (if (<= 1 (- e i) most) (values (parse-integer s :start i :end e) e) nil)))
(defun read-date (s)
  "The universal time that S tells, or NIL. RFC 6265, 5.1.1."
  (let ((time nil) (day nil) (month nil) (year nil) (i 0) (n (length s)))
    (flet ((between-p (c) (let ((k (char-code c))) (or (= k 9) (<= 32 k 47) (<= 59 k 64) (<= 91 k 96) (<= 123 k 126)))))
      (loop
	(setq i (or (position-if-not #'between-p s :start i) n)) (if (>= i n) (return))
	(let* ((e (or (position-if #'between-p s :start i) n)) (w (subseq s i e)))
	  (setq i e)
	  (cond ((and (null time) (multiple-value-bind (h p) (digits-at w 0 2) (and h (< p (length w)) (char= (char w p) #\:) (multiple-value-bind (m q) (digits-at w (1+ p) 2) (and m (< q (length w)) (char= (char w q) #\:) (let ((x (digits-at w (1+ q) 2))) (and x (setq time (list h m x))))))))))
		((and (null day) (setq day (digits-at w 0 2))))
		((and (null month) (>= (length w) 3) (let ((p (position (subseq w 0 3) *months* :test #'string-equal))) (and p (setq month (1+ p))))))
		((and (null year) (>= (length w) 2) (setq year (digits-at w 0 4))) (cond ((<= 70 year 99) (incf year 1900)) ((<= 0 year 69) (incf year 2000))))))))
    (if (and time day month year (<= 1 day 31) (>= year 1601) (<= (first time) 23) (<= (second time) 59) (<= (third time) 59)
	     (<= day (if (= month 2) (if (and (zerop (mod year 4)) (or (plusp (mod year 100)) (zerop (mod year 400)))) 29 28) (if (member month '(4 6 9 11)) 30 31))))
      (if (< year 1900) 0 (encode-universal-time (third time) (second time) (first time) day month year 0)) nil)))

;;;; Who belongs together
(defvar *shared-names* '("github.io" "gitlab.io" "pages.dev" "workers.dev" "herokuapp.com" "vercel.app" "netlify.app" "web.app" "firebaseapp.com" "blogspot.com" "cloudfront.net" "amazonaws.com" "azurewebsites.net" "appspot.com" "fly.dev" "onrender.com" "glitch.me" "surge.sh" "readthedocs.io" "eu.org"))
(defvar *shared-seconds* '("co" "com" "net" "org" "edu" "gov" "gob" "gouv" "ac" "or" "ne" "go" "gen" "nom" "mil" "sch" "ltd" "plc" "nhs" "police" "id" "in" "info" "web" "biz" "asn" "ad" "ed" "gr" "lg" "re" "pe" "adm" "art" "blog" "eng" "firm" "ind" "res" "nic" "school" "k12"))
(defun labels-of (host) (let ((l nil) (from 0)) (loop (let ((e (position #\. host :start from))) (push (subseq host from e) l) (if e (setq from (1+ e)) (return l))))))	;the last first
(defun number-host-p (host) (or (string= host "") (char= (char host 0) #\[) (every #'(lambda (c) (or (digit-char-p c) (char= c #\.))) host)))
(defun shared-labels (l) (let ((name (if (cdr l) (concatenate 'string (second l) "." (first l)) nil))) (cond ((null (cdr l)) 1) ((member name *shared-names* :test #'string=) 2) ((and (= (length (first l)) 2) (member (second l) *shared-seconds* :test #'string=)) 2) (t 1))))	;how many of them belong to many
(defun shared-domain-p (host) (and (not (number-host-p host)) (let ((l (labels-of host))) (<= (length l) (shared-labels l)))))
(defun site-of (host)				;example.co.uk for www.example.co.uk
  (let ((host (string-right-trim "." (string-downcase host))))
    (if (number-host-p host) host (let* ((l (labels-of host)) (n (1+ (shared-labels l)))) (if (<= (length l) n) host (format nil "~{~A~^.~}" (reverse (subseq l 0 n))))))))
(defun same-site-p (a b) (and (address-host a) (address-host b) (string= (site-of (address-host a)) (site-of (address-host b)))))	;of two addresses. Whether it's by TLS doesn't count here
(defun within-domain-p (host domain) (or (string= host domain) (and (not (number-host-p host)) (> (length host) (length domain)) (string= domain host :start2 (- (length host) (length domain))) (char= (char host (- (length host) (length domain) 1)) #\.))))
(defun within-path-p (path of) (and (<= (length of) (length path)) (string= of path :end2 (length of)) (or (= (length of) (length path)) (char= (char of (1- (length of))) #\/) (char= (char path (length of)) #\/))))

;;;; One cookie
(defstruct (cookie (:copier nil)) name value domain only path secure hidden same-site expires (made 0) (used 0))	;ONLY: for that very machine. HIDDEN: from scripts. SAME-SITE: :STRICT, :LAX, :NONE; or NIL, it wasn't said, and that's as LAX. EXPIRES: NIL, with the program
(defun trimmed (s) (string-trim '(#\Space #\Tab) s))
(defun parts-of (s) (let ((l nil) (from 0)) (loop (let ((e (position #\; s :start from))) (push (subseq s from e) l) (if e (setq from (1+ e)) (return (nreverse l)))))))
(defun begins-with (s start) (and (>= (length s) (length start)) (string-equal start s :end2 (length start))))
(defun read-cookie (text a now &key script)	;what a Set-Cookie header from the address A says: a COOKIE, or NIL. SCRIPT: it's from a script
  (if (find-if #'(lambda (c) (let ((k (char-code c))) (or (< k 9) (<= 10 k 31) (= k 127)))) text) (return-from read-cookie nil))
  (let* ((l (parts-of text)) (p (position #\= (car l))) (name (if p (trimmed (subseq (car l) 0 p)) "")) (value (trimmed (if p (subseq (car l) (1+ p)) (car l)))) (host (address-host a)) (path (address-path a)) (safe (string= (address-scheme a) "https"))
	 (c (make-cookie :name name :value value :domain host :only t :made now :used now)) (expires nil) (age nil))
    (if (or (and (string= name "") (string= value "")) (> (+ (length name) (length value)) 4096)) (return-from read-cookie nil))
    (dolist (x (cdr l))
      (let* ((p (position #\= x)) (n (trimmed (subseq x 0 p))) (v (if p (trimmed (subseq x (1+ p))) "")))
	(cond ((> (length v) 1024) nil)
	      ((string-equal n "expires") (setq expires (or (read-date v) expires)))
	      ((string-equal n "max-age") (if (and (> (length v) 0) (or (digit-char-p (char v 0)) (char= (char v 0) #\-)) (every #'digit-char-p (subseq v 1)) (string/= v "-")) (setq age (parse-integer v))))
	      ((string-equal n "domain") (let ((d (string-downcase (string-left-trim "." v)))) (setf (cookie-domain c) (if (string= d "") host d) (cookie-only c) (string= d ""))))
	      ((string-equal n "path") (setf (cookie-path c) (if (and (> (length v) 0) (char= (char v 0) #\/)) v nil)))
	      ((string-equal n "secure") (setf (cookie-secure c) t))
	      ((string-equal n "httponly") (setf (cookie-hidden c) t))
	      ((string-equal n "samesite") (setf (cookie-same-site c) (cond ((string-equal v "strict") :strict) ((string-equal v "lax") :lax) ((string-equal v "none") :none) (t nil)))))))
    (let ((until (cond (age (if (<= age 0) 0 (+ now age))) (t expires)))) (setf (cookie-expires c) (if until (min until (+ now (* 400 24 3600))) nil)))
    (let ((given (cookie-path c)))
      (if (null given) (setf (cookie-path c) (let ((e (position #\/ path :from-end t))) (if (or (null e) (= e 0)) "/" (subseq path 0 e)))))
      (if (and (not (cookie-only c)) (or (shared-domain-p (cookie-domain c)) (number-host-p (cookie-domain c)))) (if (string= (cookie-domain c) host) (setf (cookie-only c) t) (return-from read-cookie nil)))
      (cond ((not (within-domain-p host (cookie-domain c))) nil)
	    ((and (cookie-secure c) (not safe)) nil)
	    ((and (eq (cookie-same-site c) :none) (not (cookie-secure c))) nil)
	    ((and script (cookie-hidden c)) nil)
	    ((and (begins-with name "__Secure-") (not (cookie-secure c))) nil)
	    ((and (begins-with name "__Host-") (not (and (cookie-secure c) (cookie-only c) (equal given "/")))) nil)
	    ((and (string= name "") (or (begins-with value "__Secure-") (begins-with value "__Host-"))) nil)
	    (t c)))))

;;;; The jar
(defvar *most-of-one* 180)			;how many a site may have
(defclass jar () ((sites :initform (make-hash-table :test #'equal)) (store :initarg :store :initform nil)))	;by site, a list of cookies. In STORE, by site too, those that outlast the program
(defun cookie-line (c) (pack-fields (list (cookie-name c) (cookie-value c) (cookie-domain c) (if (cookie-only c) "only" "") (cookie-path c) (if (cookie-secure c) "secure" "") (if (cookie-hidden c) "hidden" "") (string-downcase (princ-to-string (or (cookie-same-site c) ""))) (princ-to-string (cookie-expires c)) (princ-to-string (cookie-made c)) (princ-to-string (cookie-used c)))))
(defun cookie-of-line (s)
  (let ((l (unpack-fields s)))
    (if (= (length l) 11)
      (destructuring-bind (name value domain only path secure hidden same expires made used) l
	(flet ((true (x) (string/= x "")) (n (x) (parse-integer x :junk-allowed t)))
	  (if (and (n expires) (n made) (n used)) (make-cookie :name name :value value :domain domain :only (true only) :path path :secure (true secure) :hidden (true hidden) :same-site (cdr (assoc same '(("strict" . :strict) ("lax" . :lax) ("none" . :none)) :test #'string=)) :expires (n expires) :made (n made) :used (n used)) nil))) nil)))
(defun lines-of (s) (let ((l nil) (from 0)) (loop (let ((e (position #\Newline s :start from))) (if (null e) (return (nreverse l))) (push (subseq s from e) l) (setq from (1+ e))))))
(defun open-jar (&optional store)
  (let ((j (make-instance 'jar :store store)))
    (if store (dolist (k (store-keys store)) (let ((v (store-get store k))) (if v (setf (gethash k (slot-value j 'sites)) (remove nil (mapcar #'cookie-of-line (lines-of (text-of v)))))))))
    j))
(defun keep-site (j site)
  (let* ((store (slot-value j 'store)) (l (gethash site (slot-value j 'sites))) (lasting (remove nil l :key #'cookie-expires)))
    (if (null l) (remhash site (slot-value j 'sites)))
    (if store (if lasting (store-put store site (octets-of (format nil "~{~A~%~}" (mapcar #'cookie-line lasting)))) (store-remove store site)))))
(defun live-ones (l now) (remove-if #'(lambda (c) (and (cookie-expires c) (<= (cookie-expires c) now))) l))
(defun take-cookies (jar address texts &key (now (get-universal-time)) script cross)
  "What an answer from ADDRESS brought: TEXTS, its Set-Cookie headers. SCRIPT: it's from a script. CROSS: it was asked for by a page of another site, and isn't a page itself. How many were taken."
  (let* ((site (site-of (or (address-host address) ""))) (l (live-ones (gethash site (slot-value jar 'sites)) now)) (n 0) (lasting nil))
    (dolist (text texts)
      (let ((c (read-cookie text address now :script script)))
	(if (and c (not (and cross (not (eq (cookie-same-site c) :none)))))
	  (let ((old (find-if #'(lambda (o) (and (string= (cookie-name o) (cookie-name c)) (string= (cookie-domain o) (cookie-domain c)) (eq (cookie-only o) (cookie-only c)) (string= (cookie-path o) (cookie-path c)))) l)))
	    (cond ((and old script (cookie-hidden old)) nil)
		  ((and (not (cookie-secure c)) (string/= (address-scheme address) "https") (some #'(lambda (o) (and (cookie-secure o) (string= (cookie-name o) (cookie-name c)) (or (within-domain-p (cookie-domain o) (cookie-domain c)) (within-domain-p (cookie-domain c) (cookie-domain o))) (within-path-p (cookie-path c) (cookie-path o)))) l)) nil)	;one that came by TLS isn't covered by one that didn't
		  (t (if (or (cookie-expires c) (and old (cookie-expires old))) (setq lasting t)) (if old (setf (cookie-made c) (cookie-made old) l (remove old l))) (incf n) (setq l (live-ones (cons c l) now))))))))
    (if (> (length l) *most-of-one*) (setq l (subseq (sort l #'> :key #'cookie-used) 0 *most-of-one*)))
    (setf (gethash site (slot-value jar 'sites)) l) (if lasting (keep-site jar site) (if (null l) (remhash site (slot-value jar 'sites))))
    n))
(defun cookies-for (jar address &key (now (get-universal-time)) script cross page)
  "The cookies that go to ADDRESS, in the order they're told. CROSS: another site asks; with PAGE, by a link to it."
  (let* ((host (or (address-host address) "")) (site (site-of host)) (path (address-path address)) (safe (or (string= (address-scheme address) "https") (string= host "localhost") (string= host "127.0.0.1"))) (l nil))
    (dolist (c (gethash site (slot-value jar 'sites)))
      (if (and (or (null (cookie-expires c)) (> (cookie-expires c) now)) (if (cookie-only c) (string= host (cookie-domain c)) (within-domain-p host (cookie-domain c))) (within-path-p path (cookie-path c)) (or safe (not (cookie-secure c))) (not (and script (cookie-hidden c)))
	       (or (not cross) (eq (cookie-same-site c) :none) (and page (not (eq (cookie-same-site c) :strict)))))
	(progn (setf (cookie-used c) now) (push c l))))
    (stable-sort (stable-sort l #'< :key #'cookie-made) #'> :key #'(lambda (c) (length (cookie-path c))))))
(defun cookie-text (cookies) (format nil "~{~A~^; ~}" (mapcar #'(lambda (c) (if (string= (cookie-name c) "") (cookie-value c) (concatenate 'string (cookie-name c) "=" (cookie-value c)))) cookies)))	;as the header Cookie has them
(defun all-cookies (jar) (let ((l nil)) (maphash #'(lambda (site c) (push (cons site c) l)) (slot-value jar 'sites)) (sort l #'string< :key #'car)))	;(site cookie ...)
(defun forget-cookies (jar &optional site)	;all, or a site's
  (dolist (s (if site (list site) (mapcar #'car (all-cookies jar)))) (setf (gethash s (slot-value jar 'sites)) nil) (keep-site jar s)) (if (and (null site) (slot-value jar 'store)) (store-clear (slot-value jar 'store))) t)

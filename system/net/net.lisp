;;; -*- Mode: Lisp; Package: WEB-NET -*-
;;; What's at an address: its octets, what they are, and where they came from in the end. By Heartwood's HTTP for http and https; file: and data: too. Written from the Fetch standard's sections on data: addresses and MIME types (WHATWG). Ours.
;;; Connections stay open and answers come packed: that's HTTP's own doing. Cookies and the cache are in two stores (system/store), which *OPEN-STORE* opens: so they can be anywhere.
(defpackage "WEB-NET" (:use "COMMON-LISP" "WEB-ADDRESS" "WEB-STORE" "WEB-COOKIES" "WEB-CACHING") (:shadow #:octets-of) (:export #:fetch #:*open-store* #:net-folder #:the-cache #:the-jar #:*cache-size* #:set-cache-size #:*cookies-from* #:clear-cache #:clear-cookies #:found-from #:found #:found-p #:found-octets #:found-type #:found-parameter #:found-address #:found-status #:found-headers #:not-found))
(in-package "WEB-NET")

(defstruct (found (:copier nil)) octets (type "") parameters address (status 200) (from :there) (headers nil))	;HEADERS: ((name . value) ...) as they came. FROM: :THERE, :CACHE, or :RENEWED, when it hadn't changed. TYPE: as "text/html". PARAMETERS: (("charset" . "utf-8")). ADDRESS: a text, where it was in the end
(define-condition not-found (error) ((text :initarg :text :initform "" :reader not-found-text)) (:report (lambda (c s) (write-string (not-found-text c) s))))
(defun trouble (text &rest l) (error 'not-found :text (apply #'format nil text l)))
(defun found-parameter (f name) (cdr (assoc name (found-parameters f) :test #'string-equal)))
(defun trimmed (s) (string-trim '(#\Space #\Tab #\Newline #\Return) s))
(defun read-type (s)				;"text/html; charset=utf-8" -> the type, small, and what's told of it
  (let* ((parts (let ((l nil) (from 0)) (loop (let ((p (position #\; s :start from))) (push (trimmed (subseq s from p)) l) (if p (setq from (1+ p)) (return (nreverse l)))))))
	 (type (string-downcase (car parts))))
    (values (if (find #\/ type) type "")
	    (loop for x in (cdr parts) for p = (position #\= x) when p collect (cons (string-downcase (trimmed (subseq x 0 p))) (string-trim "\"" (trimmed (subseq x (1+ p)))))))))
(defun type-by-name (path)
  (let* ((p (position #\. path :from-end t)) (e (if p (string-downcase (subseq path (1+ p))) "")))
    (or (cdr (assoc e '(("html" . "text/html") ("htm" . "text/html") ("xhtml" . "application/xhtml+xml") ("xht" . "application/xhtml+xml") ("css" . "text/css") ("txt" . "text/plain") ("md" . "text/plain") ("lisp" . "text/plain") ("js" . "text/javascript") ("json" . "application/json") ("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif") ("webp" . "image/webp") ("svg" . "image/svg+xml") ("ico" . "image/x-icon") ("bmp" . "image/bmp")) :test #'string=)) "")))
(defun plain-file-name (name) (with-output-to-string (o) (loop for c across name do (if (find c "*?[\\") (write-char #\\ o)) (write-char c o))))
(defun file-octets (name)
  (let ((f (plain-file-name name)))
    (if (or (null (probe-file f)) (null (pathname-name (probe-file f)))) (trouble "There's no file ~A" name))
    (with-open-file (s f :element-type '(unsigned-byte 8)) (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v))))
(defun from-base-64 (s)
  (let ((out (make-array (floor (* 3 (length s)) 4) :element-type '(unsigned-byte 8))) (n 0) (bits 0) (have 0))
    (loop for c across s do
      (let ((d (position c "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
	(if d (progn (setq bits (logior (ash (logand bits 4095) 6) d) have (+ have 6)) (if (>= have 8) (progn (decf have 8) (setf (aref out n) (logand 255 (ash bits (- have)))) (incf n)))))))
    (subseq out 0 n)))
(defun octets-of (s)				;"%41b" as it's meant
  (let ((l nil) (i 0) (n (length s)))
    (loop (if (>= i n) (return))
	  (let ((c (char s i)) (v nil))
	    (if (and (char= c #\%) (<= (+ i 3) n) (setq v (and (digit-char-p (char s (+ i 1)) 16) (digit-char-p (char s (+ i 2)) 16) (parse-integer s :start (1+ i) :end (+ i 3) :radix 16)))) (progn (push v l) (incf i 3)) (progn (push (logand 255 (char-code c)) l) (incf i)))))
    (coerce (nreverse l) '(simple-array (unsigned-byte 8) (*)))))
(defun read-data (a)				;data:text/plain;base64,xxxx
  (let* ((s (subseq (address-text a :fragment nil) 5)) (comma (position #\, s)))
    (if (null comma) (trouble "That data: address has nothing in it"))
    (let* ((head (trimmed (subseq s 0 comma))) (body (subseq s (1+ comma))) (p (search ";base64" (string-downcase head) :from-end t)) (coded (and p (= (+ p 7) (length head)))) (head (if coded (subseq head 0 p) head)))
      (multiple-value-bind (type more) (read-type (if (or (string= head "") (char= (char head 0) #\;)) (concatenate 'string "text/plain" head) head))
	(make-found :octets (if coded (from-base-64 (map 'string #'code-char (octets-of body))) (octets-of body)) :type type :parameters more :address (address-text a))))))
;;;; What's kept
(defvar *folder* nil)				;where: a text that ends with a slash; NIL, beside the system's settings
(defvar *cache-size* 500000000)			;octets
(defun net-folder () (or *folder* (let ((f (kernel::settings-folder))) (and f (concatenate 'string f "browser/")))))
(defun open-in-folder (name most)		;NAME: "cache" or "cookies". MOST: how many octets, or NIL
  (let ((f (net-folder))) (share-store #'(lambda () (if f (make-instance 'folder-store :folder (concatenate 'string f name "/") :most most) (make-instance 'memory-store :most (and most (min most 100000000))))) (format nil "The browser's ~A" name))))
(defvar *open-store* 'open-in-folder)		;a function of a name and a size that gives a STORE for many processes. Another one here, and all that's kept is elsewhere
(defvar *cache* nil) (defvar *net-lock* (kernel::make-lock "the browser's stores"))
(defun the-cache () (or *cache* (kernel::with-lock (*net-lock*) (or *cache* (setq *cache* (funcall *open-store* "cache" *cache-size*))))))
(defun set-cache-size (octets) (setq *cache-size* octets) (if *cache* (setf (store-most *cache*) octets)))
(defun clear-cache () (store-clear (the-cache)))
;;; The jar has a process of its own, which alone looks into it
(defvar *jar* nil)				;its mailbox
(defvar *cookies-from* :own)			;who may have cookies: :ALL; :OWN, only the page's own site, not others that it has things from; or NIL, nobody
(defun keep-jar (box) (let ((jar (open-jar (funcall *open-store* "cookies" nil)))) (loop (destructuring-bind (what l answer) (kernel:receive-message box nil "Nobody asks") (let ((v (handler-case (apply what jar l) (error () nil)))) (if answer (kernel:send-message answer v)))))))
(defun the-jar () (or *jar* (kernel::with-lock (*net-lock*) (or *jar* (let ((box (kernel:make-mailbox "cookies"))) (kernel:process-run-function "Cookies" 'keep-jar box) (setq *jar* box))))))
(defun ask-jar (what &rest l) (let ((answer (kernel:make-mailbox "cookies"))) (kernel:send-message (the-jar) (list what l answer)) (values (kernel:receive-message answer 5))))
(defun told-cookies (jar address cross page) (let ((l (cookies-for jar address :cross cross :page page))) (if l (cookie-text l) nil)))
(defun jar-for-script (jar a) (cookie-text (cookies-for jar a :script t)))
(defun script-cookies (address) (let ((a (parse-address address))) (if (and a *cookies-from* (member (address-scheme a) '("http" "https") :test #'string=)) (ask-jar 'jar-for-script a) nil)))
(defun set-script-cookie (address text) (let ((a (parse-address address))) (if (and a *cookies-from* (member (address-scheme a) '("http" "https") :test #'string=)) (ask-jar 'take-cookies a (list text) :script t)) nil))
(defun clear-cookies () (ask-jar 'forget-cookies))

;;;; Asking
(defvar *no-cookies* nil)			;for one that's asked for without them
(defvar *kinds* "text/html,application/xhtml+xml,text/css,image/png,image/jpeg,image/gif,image/webp,*/*;q=0.5")
(defun one-answer (a method headers body page from mode stop patience)
  "One step on the way to what's at the address A: its status, headers and octets, and where they're from. PAGE: the address of the page that asks, or NIL if it's a page itself; then FROM is the one whose link it was."
  (let* ((url (address-text a :fragment nil)) (by (or page from)) (cross (and by (address-host by) (not (same-site-p a by)))) (cookies-p (and *cookies-from* (not *no-cookies*) (not (and cross page (eq *cookies-from* :own))))) (key (format nil "~A ~A" (if page (site-of (or (address-host page) "")) "") url)) (get-p (and (string= method "GET") (null body)))	;by who asks: so none can tell from how quick it was what another site had fetched
	 (notes (if (and get-p (not (member mode '(:no-store :reload)))) (store-notes (the-cache) key) nil)) (now (get-universal-time)) (cookies (if cookies-p (ask-jar 'told-cookies a cross (null page)) nil)) (headers (if cookies (append headers (list (cons "Cookie" cookies))) headers)))
    (if (and notes (not (fits-request-p notes headers))) (setq notes nil))
    (flet ((kept (from) (let ((v (store-get (the-cache) key))) (if v (return-from one-answer (values (parse-integer (note ":status" notes)) (headers-of notes) v from)) (setq notes nil)))))
      (if (and notes (or (eq mode :any) (and (not (eq mode :ask)) (fresh-p notes now)))) (kept :cache))
      (let* ((asking (if notes (asking-headers notes) nil))
	     (r (handler-case (http:request url :method method :headers (append headers asking) :body body :stop stop :patience patience :follow nil)
		  (http:connection-error (c) (if (and notes (not (must-ask-p notes))) (kept :cache)) (error c))))	;nobody answers: an old one's better than none
	     (status (http:answer-status r)) (theirs (http:answer-headers r)) (come (get-universal-time)) (new (loop for (n . v) in theirs when (string-equal n "Set-Cookie") collect v)))
	(if (and new cookies-p) (ask-jar 'take-cookies a new :cross (and cross page t)))
	(cond ((and (= status 304) asking) (setq notes (renewed-notes notes theirs now come)) (store-note (the-cache) key notes) (kept :renewed)
	       (one-answer a method headers body page from :reload stop patience))	;it's gone meanwhile
	      (t (if get-p (if (and (not (eq mode :no-store)) (may-keep-p method status headers theirs)) (store-put (the-cache) key (http:answer-body r) (notes-of status url theirs headers now come)) (if notes (store-remove (the-cache) key))) (store-remove (the-cache) key))
		 (values status theirs (http:answer-body r) :there)))))))
(defun fetch (address &key stop (patience 30) page from (mode :usual) (method "GET") headers body (follow t))
  "What's at ADDRESS, a text: a FOUND. NOT-FOUND is signalled if nothing can be got; an answer such as 404 is one. STOP: a function that says whether it's to end. PATIENCE: seconds without a sign from there.
PAGE: the address of the page that asks for it, if it isn't one itself; FROM: of the page whose link it was. MODE: :USUAL; :ANY, what's kept will do however old it is; :ASK, only if there it's said to be the same still; :RELOAD, what's kept isn't used; :NO-STORE, and nothing's kept."
  (let ((a (or (parse-address address) (trouble "~A isn't an address" address))) (page (and page (parse-address page))) (from (and from (parse-address from))))
    (cond
      ((string= (address-scheme a) "file") (let ((name (percent-decode (address-path a)))) (make-found :octets (file-octets name) :type (type-by-name name) :address (address-text a))))
      ((string= (address-scheme a) "data") (read-data a))
      ((string= (address-scheme a) "about") (make-found :octets (make-array 0 :element-type '(unsigned-byte 8)) :type "text/html" :address (address-text a)))
      ((member (address-scheme a) '("http" "https") :test #'string=)
       (handler-case
	 (dotimes (i 20 (trouble "~A sends one round in a circle" address))
	   (multiple-value-bind (status theirs octets kept) (one-answer a method (append headers (list (cons "User-Agent" "Mozilla/5.0")) (if (assoc "Accept" headers :test #'string-equal) nil (list (cons "Accept" *kinds*))) (list (cons "Accept-Language" "en"))) body page from mode stop patience)
	     (let ((to (if (and follow (member status '(301 302 303 307 308))) (first-header "Location" theirs) nil)))
	       (if (null to)
		 (multiple-value-bind (type more) (read-type (or (first-header "Content-Type" theirs) ""))
		   (return (make-found :octets octets :type (if (string= type "") (type-by-name (address-path a)) type) :parameters more :status status :from kept :headers theirs :address (address-text a))))
		 (let ((new (or (parse-address to a) (trouble "~A sends one to ~A, which isn't an address" address to))))
		   (if (member (address-scheme new) '("http" "https") :test #'string=) nil (trouble "~A sends one to ~A" address to))
		   (if (and (string= (address-scheme a) "https") (string= (address-scheme new) "http")) (trouble "~A sends one on to a place without TLS" (address-host a)))
		   (if (or (= status 303) (and (member status '(301 302)) (string= method "POST"))) (setq method "GET" body nil headers (remove "Content-Type" headers :key #'car :test #'string-equal)))
		   (if (equal (address-origin a) (address-origin new)) nil (setq headers (remove "Authorization" headers :key #'car :test #'string-equal)))
		   (if (and (address-fragment a) (null (address-fragment new))) (setf (address-fragment new) (address-fragment a)))
		   (setq a new))))))
	 (http:http-error (c) (trouble "~A" c))))
      (t (trouble "~A: addresses aren't known here" (address-scheme a))))))

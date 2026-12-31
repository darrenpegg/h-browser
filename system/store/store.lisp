;;; -*- Mode: Lisp; Package: WEB-STORE -*-
;;; Where things are kept: octets under a text, with notes, (name . value) texts, beside them. The cache and the cookies only know what's here, STORE-GET and the like, so another kind of store, on another machine say, can take the place of these. It knows nothing of the web. Ours.
;;;   MEMORY-STORE   while the program runs
;;;   FOLDER-STORE   in a folder of its own
;;;   SHARED-STORE   any other one, for many processes at once: it has a process, and is asked by messages
(defpackage "WEB-STORE" (:use "COMMON-LISP")
  (:export #:store #:store-get #:store-notes #:store-put #:store-note #:store-remove #:store-keys #:store-size #:store-clear #:store-close #:store-most #:memory-store #:folder-store #:shared-store #:share-store #:pack-fields #:unpack-fields #:text-of #:octets-of))
(in-package "WEB-STORE")

(defclass store () ((most :initarg :most :initform nil :accessor store-most)) (:documentation "MOST: how many octets altogether, or NIL. Beyond that, what wasn't used for longest goes"))
(defgeneric store-get (store key) (:documentation "The octets under KEY, which mustn't be changed, and its notes; or NIL"))
(defgeneric store-notes (store key) (:documentation "Its notes, and T; or NIL and NIL, if there's nothing under KEY. That's quicker than getting it"))
(defgeneric store-put (store key octets &optional notes) (:documentation "Keeps them, in place of what was there. T; or NIL if they can't be kept: nobody may count on it"))
(defgeneric store-note (store key notes) (:documentation "Other notes for what's there. NIL if there's nothing"))
(defgeneric store-remove (store key))
(defgeneric store-keys (store) (:documentation "All keys, the last used first"))
(defgeneric store-size (store) (:documentation "How many octets, and how many things"))
(defgeneric store-clear (store))
(defgeneric store-close (store) (:documentation "It won't be asked again"))
(defmethod store-close ((s store)) nil)

;;;; Texts in lines
(defun octets-of (text) (let ((v (make-array (length text) :element-type '(unsigned-byte 8)))) (dotimes (i (length text) v) (setf (aref v i) (char-code (char text i))))))	;of ASCII
(defun text-of (octets) (let ((s (make-string (length octets)))) (dotimes (i (length octets) s) (setf (char s i) (let ((c (aref octets i))) (if (< c 128) (code-char c) #\?))))))
(defun pack-fields (l)				;texts as one line of ASCII with spaces between. One that's empty is %
  (with-output-to-string (o)
    (let ((first t))
      (dolist (s l) (if first (setq first nil) (write-char #\Space o))
	(if (string= s "") (write-char #\% o) (loop for c across s do (if (and (< 32 (char-code c) 127) (char/= c #\%)) (write-char c o) (format o "%~X;" (char-code c)))))))))
(defun unpack-fields (line)			;NIL if it isn't such a line
  (let ((l nil) (o (make-string-output-stream)) (i 0) (n (length line)))
    (if (= n 0) (return-from unpack-fields nil))
    (loop
      (let ((c (if (< i n) (char line i) #\Space)))
	(cond ((char= c #\Space) (push (get-output-stream-string o) l) (if (>= i n) (return (nreverse l))) (incf i))
	      ((char/= c #\%) (write-char c o) (incf i))
	      ((or (= (1+ i) n) (char= (char line (1+ i)) #\Space)) (incf i))
	      (t (let* ((e (position #\; line :start i)) (code (and e (< (- e i) 9) (every #'(lambda (c) (digit-char-p c 16)) (subseq line (1+ i) e)) (> e (1+ i)) (parse-integer line :start (1+ i) :end e :radix 16)))) (if (and code (< code #x110000) (not (<= #xD800 code #xDFFF))) (progn (write-char (code-char code) o) (setq i (1+ e))) (return nil)))))))))

;;;; In memory, and what both have
(defstruct (item (:copier nil)) key octets notes (size 0) (used 0) name (sum 0))	;USED: a number that grows. NAME: its file's, and SUM what's in it adds up to, for a folder
(defclass memory-store (store) ((items :initform (make-hash-table :test #'equal)) (size :initform 0) (clock :initform 0)))
(defun find-item (s key) (gethash key (slot-value s 'items)))
(defun use-item (s x) (setf (item-used x) (incf (slot-value s 'clock))) x)
(defgeneric item-gone (store item) (:documentation "What else there's to do when it goes") (:method ((s memory-store) x) (declare (ignore x)) nil))
(defun drop-item (s x) (remhash (item-key x) (slot-value s 'items)) (decf (slot-value s 'size) (item-size x)) (item-gone s x))
(defun items-by-use (s) (let ((l nil)) (maphash #'(lambda (k x) (declare (ignore k)) (push x l)) (slot-value s 'items)) (sort l #'> :key #'item-used)))
(defun make-room (s)				;to nine tenths, so that it isn't at it all the time
  (let ((most (store-most s))) (if (and most (> (slot-value s 'size) most)) (dolist (x (nreverse (items-by-use s))) (if (<= (slot-value s 'size) (* 9/10 most)) (return)) (drop-item s x)))))
(defun fits-p (s octets) (or (null (store-most s)) (<= (* 8 (length octets)) (store-most s))))	;one thing alone doesn't push out all others
(defun put-item (s x) (let ((old (find-item s (item-key x)))) (if old (drop-item s old))) (setf (gethash (item-key x) (slot-value s 'items)) (use-item s x)) (incf (slot-value s 'size) (item-size x)) (make-room s) t)
(defmethod (setf store-most) :after (new (s memory-store)) (declare (ignore new)) (make-room s))
(defmethod store-get ((s memory-store) key) (let ((x (find-item s key))) (if x (progn (use-item s x) (values (item-octets x) (item-notes x))) nil)))
(defmethod store-notes ((s memory-store) key) (let ((x (find-item s key))) (if x (values (item-notes x) t) (values nil nil))))
(defmethod store-put ((s memory-store) key octets &optional notes) (if (fits-p s octets) (put-item s (make-item :key key :octets octets :notes notes :size (length octets))) (progn (store-remove s key) nil)))
(defmethod store-note ((s memory-store) key notes) (let ((x (find-item s key))) (if x (progn (setf (item-notes x) notes) t) nil)))
(defmethod store-remove ((s memory-store) key) (let ((x (find-item s key))) (if x (progn (drop-item s x) t) nil)))
(defmethod store-keys ((s memory-store)) (mapcar #'item-key (items-by-use s)))
(defmethod store-size ((s memory-store)) (values (slot-value s 'size) (hash-table-count (slot-value s 'items))))
(defmethod store-clear ((s memory-store)) (dolist (x (items-by-use s)) (drop-item s x)) t)

;;;; In a folder
;;; Each thing's octets are a file with a number for its name. What's known of them is in the file "list", a line for each change: + number size sum used key, then the notes; - number; = number used. The last line about a number counts; one that can't be read counts for nothing. It's written anew, shorter, when the folder's opened.
;;; A file that's gone, or isn't what the list says, is as if nothing were there. So nothing worse than that happens if the machine stops at any moment, or if two programs have the same folder open.
(defclass folder-store (memory-store) ((folder :initarg :folder :reader store-folder) (chance :initform (make-random-state t))))	;FOLDER: a text that ends with a slash, and nothing else is in it
(defun sum-of (v)				;by which a file is known to be what it was (FNV-1a, 32 bits)
  (let ((h 2166136261)) (declare (type (unsigned-byte 32) h)) (dotimes (i (length v) h) (setq h (logand #xffffffff (* 16777619 (logxor h (aref v i))))))))
(defun name-p (s) (and (<= 1 (length s) 20) (every #'digit-char-p s)))
(defun file-of (s name) (concatenate 'string (store-folder s) name))
(defun file-octets (name) (with-open-file (i name :element-type '(unsigned-byte 8) :if-does-not-exist nil) (if i (let ((v (make-array (file-length i) :element-type '(unsigned-byte 8)))) (if (= (read-sequence v i) (length v)) v nil)) nil)))
(defun write-octets (name octets how) (with-open-file (o name :direction :output :element-type '(unsigned-byte 8) :if-exists how :if-does-not-exist :create) (write-sequence octets o)) t)
(defun add-line (s fields) (ignore-errors (write-octets (file-of s "list") (octets-of (format nil "~A~%" (pack-fields fields))) :append)))
(defun item-line (x) (list* "+" (item-name x) (princ-to-string (item-size x)) (princ-to-string (item-sum x)) (princ-to-string (item-used x)) (item-key x) (loop for (n . v) in (item-notes x) collect n collect v)))
(defun number-in (s) (if (and (<= 1 (length s) 20) (every #'digit-char-p s)) (parse-integer s) nil))
(defun read-list (s)
  (let ((v (ignore-errors (file-octets (file-of s "list")))) (by-name (make-hash-table :test #'equal)) (from 0))
    (if v
      (loop
	(let ((e (position 10 v :start from))) (if (null e) (return))
	  (let* ((l (unpack-fields (text-of (subseq v from e)))) (what (first l)) (name (second l)))
	    (if (and name (name-p name))
	      (cond ((and (string= what "+") (>= (length l) 6) (evenp (length l)))
		     (let ((size (number-in (third l))) (sum (number-in (fourth l))) (used (number-in (fifth l)))) (if (and size sum used) (setf (gethash name by-name) (make-item :key (sixth l) :name name :size size :sum sum :used used :notes (loop for (n v) on (nthcdr 6 l) by #'cddr collect (cons n v)))))))
		    ((string= what "-") (remhash name by-name))
		    ((and (string= what "=") (third l) (number-in (third l)) (gethash name by-name)) (setf (item-used (gethash name by-name)) (number-in (third l)))))))
	  (setq from (1+ e)))))
    (let ((l nil)) (maphash #'(lambda (n x) (declare (ignore n)) (push x l)) by-name) (sort l #'< :key #'item-used))))
(defun files-in (s) (let ((l nil)) (dolist (p (ignore-errors (directory (concatenate 'string (store-folder s) "*"))) l) (let ((n (file-namestring p))) (if (name-p n) (push n l))))))
(defmethod initialize-instance :after ((s folder-store) &key)
  (ignore-errors (ensure-directories-exist (store-folder s)))
  (let ((there (make-hash-table :test #'equal)))
    (dolist (n (files-in s)) (setf (gethash n there) t))
    (dolist (x (read-list s)) (if (gethash (item-name x) there) (let ((old (find-item s (item-key x)))) (if old (decf (slot-value s 'size) (item-size old))) (setf (gethash (item-key x) (slot-value s 'items)) x (slot-value s 'clock) (max (slot-value s 'clock) (item-used x))) (incf (slot-value s 'size) (item-size x)))))
    (maphash #'(lambda (k x) (declare (ignore k)) (remhash (item-name x) there)) (slot-value s 'items))
    (maphash #'(lambda (n x) (declare (ignore x)) (ignore-errors (delete-file (file-of s n)))) there))	;what no line speaks of
  (let ((lines (with-output-to-string (o) (dolist (x (reverse (items-by-use s))) (write-line (pack-fields (item-line x)) o)))))
    (ignore-errors (write-octets (file-of s "list.new") (octets-of lines) :supersede) (rename-file (file-of s "list.new") (file-of s "list"))))
  (make-room s))
(defmethod item-gone ((s folder-store) x) (add-line s (list "-" (item-name x))) (ignore-errors (delete-file (file-of s (item-name x)))))
(defmethod store-get ((s folder-store) key)
  (let ((x (find-item s key)))
    (if (null x) nil
      (let ((v (ignore-errors (file-octets (file-of s (item-name x))))))
	(if (and v (= (length v) (item-size x)) (= (sum-of v) (item-sum x))) (progn (use-item s x) (add-line s (list "=" (item-name x) (princ-to-string (item-used x)))) (values v (item-notes x)))
	  (progn (drop-item s x) nil))))))
(defmethod store-put ((s folder-store) key octets &optional notes)
  (let ((name (princ-to-string (+ 1000000000000 (random 1000000000000 (slot-value s 'chance))))))
    (if (and (fits-p s octets) (ignore-errors (write-octets (file-of s name) octets :supersede)))
      (let ((x (make-item :key key :name name :notes notes :size (length octets) :sum (sum-of octets)))) (put-item s x) (if (find-item s key) (add-line s (item-line x))) t)
      (progn (store-remove s key) (ignore-errors (delete-file (file-of s name))) nil))))
(defmethod store-note ((s folder-store) key notes) (let ((x (find-item s key))) (if x (progn (setf (item-notes x) notes) (add-line s (item-line x)) t) nil)))

;;;; For many processes
;;; Whoever asks sends (function arguments box) and waits for the answer there. If its process has ended, nothing's there and nothing's kept
#-sbcl (progn
(defclass shared-store (store) ((box :initarg :box) (process :initarg :process) (name :initarg :name)))
(defmethod print-object ((s shared-store) o) (print-unreadable-object (s o :type t) (format o "~A" (slot-value s 'name))))
(defun share-store (make name)			;MAKE: a function that opens the store; its process calls it, so nobody waits for that
  (let ((box (kernel:make-mailbox name)))
    (make-instance 'shared-store :box box :name name
      :process (kernel:process-run-function name
		 #'(lambda () (let ((s (funcall make)))
				(loop (destructuring-bind (what l answer) (kernel:receive-message box nil "Nobody asks") (let ((values (handler-case (multiple-value-list (apply what s l)) (error () (list nil))))) (if answer (kernel:send-message answer values))) (if (eq what 'store-close) (return))))))))))
(defun ask-store (s what &rest l) (if (member (kernel:process-state (slot-value s 'process)) '(:finished :aborted :failed)) nil (let ((answer (kernel:make-mailbox "a store's answer"))) (kernel:send-message (slot-value s 'box) (list what l answer)) (values-list (kernel:receive-message answer 10)))))
(defmethod store-get ((s shared-store) key) (ask-store s 'store-get key))
(defmethod store-notes ((s shared-store) key) (ask-store s 'store-notes key))
(defmethod store-put ((s shared-store) key octets &optional notes) (kernel:send-message (slot-value s 'box) (list 'store-put (list key octets notes) nil)) t)	;it isn't waited for
(defmethod store-note ((s shared-store) key notes) (ask-store s 'store-note key notes))
(defmethod store-remove ((s shared-store) key) (ask-store s 'store-remove key))
(defmethod store-keys ((s shared-store)) (ask-store s 'store-keys))
(defmethod store-size ((s shared-store)) (ask-store s 'store-size))
(defmethod store-clear ((s shared-store)) (ask-store s 'store-clear))
(defmethod store-close ((s shared-store)) (ask-store s 'store-close))
(defun set-most (s new) (setf (store-most s) new))
(defmethod store-most ((s shared-store)) (ask-store s 'store-most))
(defmethod (setf store-most) (new (s shared-store)) (ask-store s 'set-most new) new))

;;; Loads what the root shares, in Heartwood or in SBCL, and JSON's reader for the suites. *HERE* is h-browser's folder. Ours.
(in-package "CL-USER")
(defvar *here* (let ((s (namestring (or *load-truename* *load-pathname*)))) (subseq s 0 (search "tests/load.lisp" s))))
(defun root-files () (with-open-file (s (concatenate 'string *here* "root.lisp")) (progn (if (find-package "APPS") nil (make-package "APPS" :use nil)) (export (intern "DEFINE-ROOT" "APPS") "APPS") (getf (cddr (read s)) :files))))
#+sbcl (defvar *heartwood* (concatenate 'string *here* "../heartwood/"))	;whose JSON reader the tests use
#+sbcl (progn (setf sb-impl::*default-external-format* :utf-8) (defpackage "KERNEL" (:use) (:export)))
(defun whole-file (name)
  #-sbcl (kernel::read-whole-file name)
  #+sbcl (with-open-file (s name :external-format :utf-8) (let* ((v (make-string (file-length s))) (n (read-sequence v s))) (subseq v 0 n))))
(defun whole-octets (name)
  #-sbcl (kernel::read-file-octets name)
  #+sbcl (with-open-file (s name :element-type '(unsigned-byte 8)) (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
#+sbcl (handler-bind ((warning #'muffle-warning)) (dolist (f '("unicode" "tables" "normal" "breaks" "dictionary" "order" "domains")) (load (concatenate 'string *heartwood* "formats/text/" f ".lisp"))))	;Heartwood has them in its world
;;; the script engine, that the root needs: in ../h-script
(defun engine-files (folder) (root-files) (with-open-file (s (concatenate 'string folder "root.lisp")) (getf (cddr (read s)) :files)))
#+sbcl (handler-bind ((warning #'muffle-warning)) (dolist (f '("words" "cases")) (load (concatenate 'string *heartwood* "formats/text/" f ".lisp"))))
(if (and (boundp 'cl-user::*without-scripts*) (symbol-value 'cl-user::*without-scripts*)) nil
  (let ((folder (concatenate 'string *here* "../h-script/")) (*compile-print* nil)) (dolist (f (engine-files folder)) (handler-bind ((warning #'muffle-warning)) (load (concatenate 'string folder f))))))
(let ((only (symbol-value (if (boundp 'cl-user::*only*) 'cl-user::*only* (progn (setf (symbol-value 'cl-user::*only*) nil) 'cl-user::*only*)))))
  (dolist (f (root-files)) (if (and #+sbcl (not (member f '("system/paint/drawings.lisp" "system/paint/screen.lisp" "system/paint/changes.lisp" "system/net/net.lisp" "system/net/socket.lisp" "system/page/page.lisp" "system/page/translating.lisp" "system/page/scripts.lisp") :test #'string=)) (or (null only) (search only f))) (let ((*compile-print* nil)) (handler-bind ((warning #'(lambda (c) (if (typep c 'style-warning) nil (format t "~&~A: ~A~%" f c)) (muffle-warning c)))) (load (concatenate 'string *here* f)))))))
#+sbcl (handler-bind ((warning #'muffle-warning)) (load (concatenate 'string *heartwood* "system/json.lisp")))
(defun suite (name) (concatenate 'string *here* "suites/" name))
(defun json-of (name)				;a half of a surrogate pair by itself is what a page's own text would have there: the unknown character
  (let* ((s (whole-file name)) (l nil) (from 0) (i 0))
    (flet ((code (p) (and (<= (+ p 6) (length s)) (char= (char s p) #\\) (char-equal (char s (1+ p)) #\u) (parse-integer s :start (+ p 2) :end (+ p 6) :radix 16 :junk-allowed t))))
      (loop (let ((p (search "\\u" s :start2 i)))
	      (if (null p) (return))
	      (let ((back 0)) (loop (if (and (> p back) (char= (char s (- p back 1)) #\\)) (incf back) (return)))
		(let ((c (if (evenp back) (code p) nil)))
		  (cond ((null c) (setq i (+ p 2)))
			((and (<= #xD800 c #xDBFF) (let ((d (code (+ p 6)))) (and d (<= #xDC00 d #xDFFF)))) (setq i (+ p 12)))
			((<= #xD800 c #xDFFF) (push (subseq s from p) l) (push "\\uFFFD" l) (setq i (+ p 6) from i))
			(t (setq i (+ p 6)))))))))
    (push (subseq s from) l) (json:parse-json (apply #'concatenate 'string (nreverse l)))))

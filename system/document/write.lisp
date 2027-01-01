;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; A tree to HTML again, and to a text that shows how it's built. Written from the HTML standard (WHATWG), 13.3. Ours.
(in-package "WEB-DOCUMENT")

(defun write-escaped (s in-attribute stream)
  (declare (simple-string s))
  (let ((from 0) (n (length s)))
    (dotimes (i n) (let* ((c (schar s i)) (new (case (char-code c) (38 "&amp;") (160 "&nbsp;") (60 "&lt;") (62 "&gt;") (34 (if in-attribute "&quot;" nil)) (t nil)))) (if new (progn (write-string s stream :start from :end i) (write-string new stream) (setq from (1+ i))))))
    (write-string s stream :start from)))
(defun write-start (e stream)
  (write-string "<" stream) (write-string (element-name e) stream)
  (let ((c (node-custom e))) (if (and c (custom-is c) (not (is-in (node-attributes e)))) (progn (write-string " is=\"" stream) (write-escaped (coerce (custom-is c) 'simple-string) t stream) (write-string "\"" stream))))
  (loop for (n v) on (node-attributes e) by #'cddr do (write-string " " stream) (write-string (name-text n) stream) (write-string "=\"" stream) (write-escaped v t stream) (write-string "\"" stream))
  (write-string ">" stream))
(defun write-html (n stream &key inside)
  "Writes N as HTML, or with INSIDE only what's in it."
  (if inside (write-inside n stream)
    (etypecase n
      (element (write-start n stream) (if (and (eq (node-space n) :html) (bits-p (name-bits (node-name n)) +void+)) nil (progn (write-inside n stream) (format stream "</~A>" (element-name n)))))
      (text (let ((p (node-parent n))) (if (and (element-p p) (eq (node-space p) :html) (bits-p (name-bits (node-name p)) +raw+)) (write-string (leaf-data n) stream) (write-escaped (leaf-data n) nil stream))))
      (comment (format stream "<!--~A-->" (leaf-data n))) (processing (format stream "<?~A ~A?>" (processing-target n) (leaf-data n))) (doctype (format stream "<!DOCTYPE ~A>" (doctype-name n))) (branch (write-inside n stream))))
  nil)
(defun write-inside (n stream) (do-children (c (if (and (element-p n) (node-contents n)) (node-contents n) n)) (write-html c stream)))
(defun html-text (n &key inside) (with-output-to-string (s) (write-html n s :inside inside)))

(defun print-tree (n &optional (stream *standard-output*))
  "Shows the tree, a line for each node, as the standard's tests write it."
  (labels ((line (deep what &rest args) (write-string "| " stream) (dotimes (i (* 2 deep)) (write-char #\Space stream)) (apply #'format stream what args) (terpri stream))
	   (named (e) (format nil "~A~A" (case (node-space e) (:svg "svg ") (:math "math ") (t "")) (element-name e)))
	   (attribute-name (n) (let ((f (name-foreign n))) (if (and f (first f)) (format nil "~A ~A" (first f) (second f)) (name-text n))))
	   (show (n deep)
	     (etypecase n
	       (element (line deep "<~A>" (named n))
			(dolist (a (sort (loop for (k v) on (node-attributes n) by #'cddr collect (cons (attribute-name k) v)) #'string< :key #'car)) (line (1+ deep) "~A=\"~A\"" (car a) (cdr a)))
			(if (node-contents n) (progn (line (1+ deep) "content") (all (node-contents n) (+ 2 deep)))) (all n (1+ deep)))
	       (text (line deep "\"~A\"" (leaf-data n))) (comment (line deep "<!-- ~A -->" (leaf-data n))) (processing (line deep "<?~A ~A?>" (processing-target n) (leaf-data n)))
	       (doctype (if (and (equal (doctype-public n) "") (equal (doctype-system n) "")) (line deep "<!DOCTYPE ~A>" (doctype-name n)) (line deep "<!DOCTYPE ~A \"~A\" \"~A\">" (doctype-name n) (doctype-public n) (doctype-system n))))))
	   (all (n deep) (do-children (c n) (show c deep))))
    (if (or (document-p n) (fragment-p n)) (all n 0) (show n 0)) nil))

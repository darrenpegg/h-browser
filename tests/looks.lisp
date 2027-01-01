;;; The web platform tests that compare pictures: a page and another that must look the same, or mustn't. Loaded in SBCL by tests/looks.sh, which splits them among several processes. Pages with scripts are left out. Ours.
;;; Letters are drawn as blocks, each character's own, but for the font Ahem, whose letters are blocks by design. So both pages are drawn with the same wrong letters, which is as good
(in-package "CL-USER")
(handler-bind ((warning #'muffle-warning))
  (load (concatenate 'string *heartwood* "bootstrap/files.lisp"))
  (let ((*error-output* (make-broadcast-stream)) (*standard-output* (make-broadcast-stream))) (dolist (f (append '("formats/bytes" "formats/bits" "formats/deflate") (symbol-value (find-symbol "*FORMATS*" "CL-USER")))) (if (or (search "/3d/" f) (and (search "/text/" f) (not (search "/text/xml" f)))) nil (load (let ((name (concatenate 'string *heartwood* (string-left-trim "./" (format nil "~A.lisp" f))))) (if (probe-file name) name (format nil "~A.lisp" f))))))
    (load (concatenate 'string *here* "system/paint/drawings.lisp"))))
(defpackage "LOOKS" (:use "COMMON-LISP" "WEB-DOCUMENT" "WEB-STYLE" "WEB-LAYOUT" "WEB-PAINT") (:shadow #:text) (:shadowing-import-from "WEB-LAYOUT" #:line))
(in-package "LOOKS")
(defvar *wpt* (cl-user::suite "wpt"))

;;;; Files
(defun plain-name (a)				;/a/b/../c -> /a/c, without what's after ? or #
  (let ((a (subseq a 0 (or (position-if #'(lambda (c) (find c "?#")) a) (length a)))) (out nil) (from 0))
    (loop (let* ((p (position #\/ a :start from)) (s (subseq a from p))) (cond ((or (string= s ".") (string= s ""))) ((string= s "..") (pop out)) (t (push s out))) (if p (setq from (1+ p)) (return))))
    (format nil "~{/~A~}" (reverse out))))
(defun join (base a) (cond ((search ":" (subseq a 0 (min 8 (length a)))) a) ((and (> (length a) 0) (char= (char a 0) #\/)) (plain-name a)) (t (plain-name (concatenate 'string (subseq base 0 (1+ (position #\/ base :from-end t))) a)))))
(defun file-of (a) (if (and (> (length a) 0) (char= (char a 0) #\/)) (let ((f (concatenate 'string *wpt* a))) (if (and (probe-file (escaped f)) (pathname-name (probe-file (escaped f)))) f nil)) nil))
(defun escaped (f) (with-output-to-string (o) (loop for c across f do (if (find c "*?[\\") (write-char #\\ o)) (write-char c o))))
(defun octets-at (a) (let ((f (file-of a))) (if f (cl-user::whole-octets (escaped f)) nil)))
(defun decoded (v) (values (decode v (if (and (> (length v) 1) (= (aref v 0) 255) (= (aref v 1) 254)) "utf-16le" "utf-8"))))
(defun text-at (a) (let ((v (octets-at a))) (if v (decoded v) nil)))
(defvar *voids* '("area" "base" "br" "col" "embed" "hr" "img" "input" "link" "meta" "param" "source" "track" "wbr"))
(defun xml-as-html (s)				;enough of XHTML for these pages: <a/> is <a></a>, and what's in <![CDATA[ ]]> is as it stands
  (let ((s (let ((p (search "<?xml" s))) (if p (subseq s (+ 2 (search "?>" s :start2 p))) s))))
    (with-output-to-string (o)
      (let ((i 0) (n (length s)))
	(loop
	  (if (>= i n) (return))
	  (cond ((and (char= (char s i) #\<) (< (+ i 4) n) (string= (subseq s i (+ i 4)) "<!--")) (let ((e (or (search "-->" s :start2 i) n))) (write-string s o :start i :end (min n (+ e 3))) (setq i (+ e 3))))
		((and (char= (char s i) #\<) (< (+ i 9) n) (string= (subseq s i (+ i 9)) "<![CDATA[")) (setq i (+ i 9)))
		((and (char= (char s i) #\]) (< (+ i 3) n) (string= (subseq s i (+ i 3)) "]]>")) (setq i (+ i 3)))
		((and (char= (char s i) #\<) (< (1+ i) n) (alpha-char-p (char s (1+ i))))
		 (let ((e i) (quote nil)) (loop (incf e) (if (>= e n) (return)) (let ((c (char s e))) (cond (quote (if (char= c quote) (setq quote nil))) ((find c "\"'") (setq quote c)) ((char= c #\>) (return)))))
		   (if (and (< e n) (char= (char s (1- e)) #\/)) (let ((name (subseq s (1+ i) (position-if #'(lambda (c) (find c '(#\Space #\Newline #\Tab #\/ #\> #\Return))) s :start (1+ i))))) (write-string s o :start i :end (1- e)) (write-string ">" o) (if (not (member name *voids* :test #'string=)) (format o "</~A>" name))) (write-string s o :start i :end (min n (1+ e))))
		   (setq i (1+ e))))
		(t (write-char (char s i) o) (incf i))))))))
(defun page-at (a) (let ((v (octets-at a))) (cond ((null v) nil) ((search ".xh" a) (web-document:read-html (xml-as-html (decoded v)))) (t (web-document:read-html v)))))

;;;; Letters
(defvar *fonts* (make-hash-table :test #'equal))
(defun find-test-font (families size weight slanted small &rest more) (declare (ignore more))
  (let ((ahem (some #'(lambda (f) (and (stringp f) (string-equal f "Ahem"))) (if (consp families) families nil))) (mono (some #'(lambda (f) (or (eq f :monospace) (and (stringp f) (string-equal f "monospace")))) (if (listp families) families (list families)))) (u (units size)))
    (let ((key (list ahem size (if ahem nil weight) (if ahem nil slanted) (if ahem nil small) mono)))
      (or (gethash key *fonts*)
	  (setf (gethash key *fonts*)
		(if ahem (make-font :handle key :size size :ascent (round (* u 8) 10) :descent (- u (round (* u 8) 10)) :line u :x-height (round (* u 8) 10) :width #'(lambda (c) (if (or (= c #x200B)) 0 u)))
		  (make-font :handle key :size size :ascent (round (* u 9) 10) :descent (round u 4) :line (round (* u 23) 20) :x-height (round (* u 45) 100) :width #'(lambda (c) (cond (mono (round (* u 6) 10)) ((or (= c 32) (= c 160)) (round u 4)) ((> c #x2E7F) u) ((<= #x300 c #x36F) 0) (t (round (* u (+ 40 (mod (* c 7) 23))) 100)))))))))))
(defvar *shapes* (make-hash-table :test #'equal))
(defun test-letter (font code)
  (let ((key (cons (font-handle font) code)))
    (values-list (or (gethash key *shapes*)
		     (setf (gethash key *shapes*)
			   (let ((size (font-size font)))
			     (flet ((block-of (w top bottom left) (let ((w (round w)) (h (- (round bottom) (round top)))) (if (or (<= w 0) (<= h 0)) (list nil) (list w h (round left) (round top) (make-array (* w h) :element-type '(unsigned-byte 8) :initial-element 255))))))
			       (if (first (font-handle font)) (case code ((32 160 #x3000 #x200B #x200C #x200D) (list nil)) (112 (block-of size 0 (* size 0.2) 0)) (#xC9 (block-of size (* size -0.8) 0 0)) (t (block-of size (* size -0.8) (* size 0.2) 0)))
				 (if (or (member code '(32 160 9 10)) (<= #x2000 code #x200F)) (list nil) (block-of (* 0.8 (dots (funcall (web-layout::font-width font) code))) (* size (- (+ 0.4 (* 0.05 (mod code 7))))) (* size (if (= 0 (mod code 5)) 0.15 0)) (* size (+ 0.03 (if (fourth (font-handle font)) 0.03 0) (if (eql (third (font-handle font)) 700) 0.02 0)))))))))))))
(setq *find-font* #'find-test-font web-paint:*letter-shape* #'test-letter)

;;;; Pictures
(defvar *pictures* (make-hash-table :test #'equal))
(defvar *base* "/")
(setq *drawing-at* #'(lambda (a) (let ((p (picture-at (join *base* a)))) (if (and p (picture-drawing p)) (drawing-tree p) nil))))
(defun picture-at (a)
  (multiple-value-bind (p known) (gethash a *pictures*)
    (if known p (setf (gethash a *pictures*)
		      (let ((v (octets-at a))) (if v (block a-picture (handler-case (let* ((p (if (eq (formats:picture-kind-of v) :svg) (return-from a-picture (picture-of-drawing v)) (formats:read-picture v))) (w (formats:picture-width p)) (h (formats:picture-height p)) (o (formats:picture-pixels p)) (d (make-array (* w h) :element-type '(unsigned-byte 32)))) (dotimes (i (* w h)) (setf (aref d i) (logior (ash (aref o (* 4 i)) 24) (ash (aref o (+ 1 (* 4 i))) 16) (ash (aref o (+ 2 (* 4 i))) 8) (aref o (+ 3 (* 4 i)))))) (make-picture :wide w :high h :data d)) (error () nil))) nil))))))
(defun picture-of (x) (if (stringp x) (picture-at x) (if (eq (element-space x) :svg) (drawing-in-page x *pictures*) (let ((a (or (attribute x "src") (attribute x "data")))) (if a (picture-at (join *base* a)) nil)))))
(setq web-paint:*picture-of* #'picture-of *picture-size* #'(lambda (e) (if (and (not (stringp e)) (eq (element-space e) :svg)) (size-in-page e) (let ((p (picture-of e))) (if p (picture-told p) nil)))))

;;;; One page drawn
(defvar *drawn* (make-hash-table :test #'equal))
(defun draw-page (d a)
  (let* ((*base* a) (*join* #'(lambda (x) (join a x))) (s (make-styler d (sheets-of d #'text-at a #'join) :wide 800 :high 600))) (style-document s)
    (draw-marks (paint-page (lay-out-page d 800 600)) (make-canvas 800 600))))
(defun reference (a) (multiple-value-bind (c known) (gethash a *drawn*) (if known c (setf (gethash a *drawn*) (let ((d (page-at a))) (if d (draw-page d a) nil))))))
(defun apart (a b)				;how many dots differ, and by how much at most
  (let ((n 0) (most 0) (u (canvas-dots a)) (v (canvas-dots b))) (declare (type (simple-array (unsigned-byte 32) (*)) u v) (fixnum n most))
    (dotimes (i (length u)) (let ((x (aref u i)) (y (aref v i))) (if (/= x y) (progn (incf n) (setq most (max most (abs (- (logand 255 (ash x -16)) (logand 255 (ash y -16)))) (abs (- (logand 255 (ash x -8)) (logand 255 (ash y -8)))) (abs (- (logand 255 x) (logand 255 y))))))))) (values n most)))
(defun allowed (d)				;<meta name=fuzzy>: how many dots, and by how much
  (let ((most 2) (many 60)) (dolist (m (select "meta[name=fuzzy]" d)) (let* ((s (or (attribute m "content") "")) (l nil) (i 0)) (loop (let ((p (position-if #'digit-char-p s :start i))) (if (null p) (return)) (multiple-value-bind (n e) (parse-integer s :start p :junk-allowed t) (push n l) (setq i e)))) (setq l (nreverse l)) (if (>= (length l) 4) (setq l (last l 4))) (case (length l) (4 (setq most (max most (second l)) many (max many (fourth l)))) (2 (setq most (max most (first l)) many (max many (second l))))))) (values most many)))
(defun look-at (a)				;:RIGHT, :WRONG, or NIL if it isn't a test that's for us
  (let* ((s (text-at a)))
    (if (or (null s) (not (search "match" s)) (search "<script" s) (search "reftest-wait" s) (search "-moz-" s)) nil
      (let* ((d (page-at a)) (links (remove-if-not #'(lambda (l) (member (string-downcase (or (attribute l "rel") "")) '("match" "mismatch") :test #'string=)) (select "link" d))))
	(if (null links) nil
	  (let ((mine (draw-page d a)) (same nil) (matches nil) (bad nil))
	    (multiple-value-bind (most many) (allowed d)
	      (dolist (l links) (let* ((r (reference (join a (attribute l "href")))) (match (string-equal (attribute l "rel") "match"))) (if (null r) (return-from look-at nil)) (multiple-value-bind (n by) (apart mine r) (let ((equal (or (= n 0) (and (<= n many) (or (<= by most))) (<= by 2)))) (if match (progn (setq matches t) (if equal (setq same t))) (if (= n 0) (setq bad t)))))))
	      (if (and (not bad) (or same (not matches))) :right :wrong))))))))
(defun run (files name)				;the results, a line for each
  (with-open-file (o name :direction :output :if-exists :supersede)
    (dolist (a files) (let ((r (handler-case (sb-ext:with-timeout 20 (look-at a)) (sb-ext:timeout () :slow) (sb-sys:interactive-interrupt () (sb-ext:exit :code 1 :abort t)) (error (c) (let ((*print-length* 5) (*print-level* 3)) (format nil "ERROR ~A" (substitute #\Space #\Newline (let ((s (princ-to-string c))) (subseq s 0 (min 160 (length s)))))))) (sb-sys:memory-fault-error () :memory) (sb-kernel::control-stack-exhausted () :deep)))) (if r (progn (format o "~A ~A~%" (if (symbolp r) (string r) r) a) (finish-output o)))) (if (> (hash-table-count *drawn*) 60) (clrhash *drawn*)))))

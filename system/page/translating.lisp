;;; -*- Mode: Lisp; Package: WEB-PAGE -*-
;;; Pages in the reader's own language. A page is taken apart into passages, a paragraph's text or a button's, and each is translated by a model on this machine: Heartwood's TRANSLATE-PASSAGES. Links and words that look different go along as numbered marks, so that a sentence may have another order. Ours.
;;; The document stays what it was: the translation only takes its place while the page is laid out (WEB-LAYOUT:*INSTEAD*). So a page's scripts never meet it, a site isn't told of it, and the text as it was written is back at once.
;;; What somebody has written in a field is never sent anywhere, nor is a page's program text
(in-package "WEB-PAGE")

(defvar *translate-all* nil)			;whether every page in another language is translated; one page by itself always can be
(defun home-language () (kernel::language-code (or kernel:*language* "English")))
(defun can-translate-p () (and (fboundp 'kernel::translate-passages) (boundp 'kernel::*passage-translator*) (symbol-value 'kernel::*passage-translator*) t))
(defstruct (rendering (:conc-name r-) (:copier nil)) into from (known (make-hash-table :test #'equal)) (asked (make-hash-table :test #'equal)) (count 0) (wanted nil) (busy nil) (trouble nil) (key nil) (instead nil))
;;; INTO, FROM: languages' codes. KNOWN: from a passage to its translation. ASKED: how often it was asked for. COUNT: goes up when something's known anew. WANTED: ((passage . element) ...) that the page has and aren't known. KEY: what INSTEAD was made for
(defun rendering-of (l) (getf (living-more l) :rendering))
(defun way-of (l) (getf (living-more l) :way))	;:YES or :NO, when the reader has said so for this page

;;;; What was translated before, by any page. A lock, as it's held only for a look
(defvar *rendered* (make-hash-table :test #'equal)) (defvar *rendered-lock* (kernel:make-lock "translated passages")) (defvar *most-rendered* 30000)
(defun rendered-key (r text) (concatenate 'string (r-from r) ">" (r-into r) ":" text))
(defun rendered-before (r text) (kernel:with-lock-held (*rendered-lock*) (values (gethash (rendered-key r text) *rendered*))))
(defun remember-rendered (r text new) (kernel:with-lock-held (*rendered-lock*) (if (> (hash-table-count *rendered*) *most-rendered*) (clrhash *rendered*)) (setf (gethash (rendered-key r text) *rendered*) new)))

;;;; Marks: <3>words</3> and <4/>
(defun mark-at (s i)				;the number, :OPEN, :CLOSE or :ALONE, and where it ends; or NIL
  (let* ((n (length s)) (close (and (< (1+ i) n) (char= (char s (1+ i)) #\/))) (a (if close (+ i 2) (1+ i))) (e (position-if-not #'digit-char-p s :start (min a n))))
    (if (or (null e) (= e a) (> (- e a) 4)) nil
      (cond ((char= (char s e) #\>) (values (parse-integer s :start a :end e) (if close :close :open) (1+ e))) ((and (not close) (char= (char s e) #\/) (< (1+ e) n) (char= (char s (1+ e)) #\>)) (values (parse-integer s :start a :end e) :alone (+ e 2))) (t nil)))))
(defun marks-tree (s)				;(part ...): a string, or (number kind part ...). NIL, and T, if a mark isn't closed as it should be
  (let ((open (list (list nil nil))) (from 0) (i 0) (n (length s)))	;each: (number kind . parts), these backwards
    (flet ((text (to) (if (> to from) (push (subseq s from to) (cddr (car open))))))
      (loop
	(let ((p (position #\< s :start i)))
	  (if (null p) (progn (text n) (return (if (cdr open) (values nil t) (values (reverse (cddr (car open))) nil)))))
	  (multiple-value-bind (number kind end) (mark-at s p)
	    (if (null number) (setq i (1+ p))
	      (progn (text p) (setq from end i end)
		(ecase kind
		  (:alone (push (list number :alone) (cddr (car open)))) (:open (push (list number :open) open))
		  (:close (let ((x (pop open))) (if (or (null open) (not (eql (first x) number))) (return (values nil t))) (push (list* (first x) :open (reverse (cddr x))) (cddr (car open))))))))))))))
(defun marks-in (tree)				;((number kind around) ...), by number
  (let ((l nil)) (labels ((walk (parts around) (dolist (x parts) (if (consp x) (progn (push (list (first x) (second x) around) l) (walk (cddr x) (first x))))))) (walk tree nil)) (sort l #'< :key #'first)))
(defun rendering-fits-p (text new)		;is NEW a translation that can take its place?
  (and (stringp new) (find-if #'alpha-char-p new) (<= (length new) (+ 60 (* 4 (length text)))) (>= (* 12 (length new)) (length text))
       (multiple-value-bind (a wrong) (marks-tree text) (and (not wrong) (multiple-value-bind (b wrong) (marks-tree new) (and (not wrong) (equal (marks-in a) (marks-in b))))))))

;;;; Taking a page apart
(defvar *longest-passage* 6000)
(defun blank-p* (c) (member c '(#\Space #\Newline #\Tab #\Return #\Page)))
(defun one-spaced (s)				;as it's shown: any blanks are one
  (let ((out (make-string-output-stream)) (blank nil)) (loop for c across s do (if (blank-p* c) (setq blank t) (progn (if blank (write-char #\Space out)) (setq blank nil) (write-char c out)))) (if blank (write-char #\Space out)) (get-output-stream-string out)))
(defun unseen-p (n) (if (element-p n) (let ((s (element-style n))) (or (null s) (eq (style-value s "display") :none))) (not (text-p n))))
(defun program-text-p (e)			;what isn't to be translated at all
  (or (member (element-tag e) '(:code :pre :kbd :samp :var :script :style :textarea :math :svg)) (member (element-space e) '(:svg :math)) (equalp (attribute e "translate") "no") (let ((c (attribute e "class"))) (and c (search "notranslate" c) t)) (let ((c (attribute e "contenteditable"))) (and c (not (equalp c "false"))))))
(defun in-line-p (e) (let ((s (element-style e))) (or (member (style-value s "display") '(:inline :inline-block :inline-flex :inline-grid :inline-table :contents :ruby)) (member (style-value s "position") '(:absolute :fixed)) (not (eq (style-value s "float") :none)))))
(defun field-label (e)				;what's written on a button, or a field's hint while it's empty. Never what's been written in it
  (let ((type (string-downcase (or (attribute e "type") "text"))))
    (case (element-tag e)
      (:input (cond ((member type '("submit" "reset" "button") :test #'string=) (attribute e "value")) ((member type '("checkbox" "radio" "range" "color" "hidden" "file" "image") :test #'string=) nil) (t (attribute e "placeholder"))))
      (:textarea (attribute e "placeholder")) (t nil))))
(defun shown-text (top most)			;the first MOST characters that a reader sees
  (let ((l nil) (n 0))
    (block enough (labels ((walk (e) (dolist (c (shown-children e)) (cond ((text-p c) (if (find-if #'alpha-char-p (data c)) (progn (push (data c) l) (push " " l) (incf n (length (data c))) (if (> n most) (return-from enough))))) ((or (unseen-p c) (program-text-p c)) nil) (t (walk c))))))
		    (if (and top (not (unseen-p top))) (walk top))))
    (apply-strings (nreverse l))))
(defun apply-strings (l) (let ((out (make-string-output-stream))) (dolist (x l) (write-string x out)) (get-output-stream-string out)))
(defun take-apart (top from known want)
  "A table from an element of the page to what's shown in place of its children, a list, or of its label, a string. KNOWN gives a passage's translation, or NIL; WANT is called with each passage, and its element, that has none."
  (let ((instead (make-hash-table :test #'eq)) (lettered (make-hash-table :test #'eq)) (clear (make-hash-table :test #'eq)))
    (labels ((letters-p (n)
	       (cond ((text-p n) (find-if #'alpha-char-p (data n))) ((unseen-p n) nil)
		     (t (multiple-value-bind (v there) (gethash n lettered) (if there v (setf (gethash n lettered) (and (some #'letters-p (shown-children n)) t)))))))
	     (left-alone-p (e) (or (program-text-p e) (let ((said (kernel::language-part (attribute e "lang")))) (and said (string/= said "") (not (string= said from)) (not (equal from (kernel::language-of-text (shown-text e 2000) said)))))))
	     (clear-p (n)			;can its words go along within a mark?
	       (multiple-value-bind (v there) (gethash n clear)
		 (if there v (setf (gethash n clear) (and (eq (style-value (element-style n) "display") :inline) (in-text-p n) (not (left-alone-p n)) (letters-p n) (every #'(lambda (c) (or (text-p c) (unseen-p c) (in-line-p c))) (shown-children n)) t)))))
	     (in-text-p (e) (not (or (member (element-tag e) '(:br :wbr :img :input :select :textarea :button :meter :progress :video :audio :canvas :iframe :embed :object)) (web-document:element-shadow e))))
	     (walk (e)
	       (cond
		 ((unseen-p e) nil) ((program-text-p e) (if (eq (element-tag e) :textarea) (label e)))
		 ((member (element-tag e) '(:input :select)) (label e)) ((left-alone-p e) nil)
		 (t (let ((run nil) (out nil) (changed nil))
		      (flet ((end () (if run (multiple-value-bind (new other) (translate-run (nreverse (shiftf run nil)) e) (if other (setq changed t)) (dolist (x new) (push x out))))))
			(dolist (c (shown-children e)) (cond ((or (text-p c) (unseen-p c) (in-line-p c)) (push c run)) (t (end) (walk c) (push c out))))
			(end))
		      (if changed (setf (gethash e instead) (nreverse out)))))))
	     (label (e) (let ((s (field-label e))) (if (and s (find-if #'alpha-char-p s)) (let* ((s (string-trim " " (one-spaced s))) (new (funcall known s))) (if new (setf (gethash e instead) new) (funcall want s e))))))
	     (worthless-p (n) (if (text-p n) (every #'blank-p* (data n)) (or (unseen-p n) (not (clear-p n)))))
	     (translate-run (nodes e)		;what's shown for them, and T if that's something else
	       (if (notany #'(lambda (n) (and (text-p n) (letters-p n))) nodes) (progn (dolist (n nodes) (if (element-p n) (walk n))) nodes)	;links beside each other: each by itself
		 (let* ((a (position-if-not #'worthless-p nodes)) (b (1+ (position-if-not #'worthless-p nodes :from-end t))) (some (subseq nodes a b)) (marked (make-array 8 :adjustable t :fill-pointer 0)) (out (make-string-output-stream)))
		   (labels ((put (l) (dolist (n l) (cond ((text-p n) (write-string (data n) out)) ((unseen-p n) nil)
							 (t (vector-push-extend n marked) (let ((k (length marked))) (if (clear-p n) (progn (format out "<~D>" k) (put (shown-children n)) (format out "</~D>" k)) (format out "<~D/>" k)))))))
			    (nodes-of (tree) (mapcar #'(lambda (x) (if (stringp x) (make-text x) (let ((n (aref marked (1- (first x))))) (if (eq (second x) :open) (setf (gethash n instead) (nodes-of (cddr x)))) n))) tree)))
		     (put some)
		     (let* ((all (one-spaced (get-output-stream-string out))) (text (string-trim " " all)) (n (length marked)))
		       (dolist (x nodes) (if (and (element-p x) (not (unseen-p x)) (not (clear-p x))) (walk x))) (loop for x across marked do (if (or (clear-p x) (member x nodes)) nil (walk x)))	;what stands in it for itself, as a button does
		       (if (or (> (length text) *longest-passage*) (/= n (length (marks-in (or (marks-tree text) nil))))) nodes	;a text that has such marks itself stays
			 (let ((new (funcall known text)))
			   (if (null new) (progn (funcall want text e) nodes)
			     (values (append (subseq nodes 0 a) (if (char= (char all 0) #\Space) (list (make-text " "))) (nodes-of (marks-tree new)) (if (char= (char all (1- (length all))) #\Space) (list (make-text " "))) (subseq nodes b)) t))))))))))
      (if top (walk top)))
    instead))

;;;; A page's own
(defun page-top (l) (let ((d (living-document l))) (if d (root-element d) nil)))
(defun known-in (r text) (or (gethash text (r-known r)) (let ((new (rendered-before r text))) (if new (setf (gethash text (r-known r)) new) nil))))
(defun version-of (l) (let ((r (realm-of l))) (if r (web-objects::realm-version r) 0)))
(defun instead-now (l)				;for the layout: NIL if the page is shown as it was written
  (if (or (eq (way-of l) :no) (null (or *translate-all* (eq (way-of l) :yes))) (living-trouble l) (not (can-translate-p)) (null (page-top l))) (progn (setf (getf (living-more l) :rendering) nil) nil)
    (let* ((r (rendering-of l)) (into (home-language)) (key (list (version-of l) (living-styler l) (getf (living-more l) :styles) into (if r (r-count r) 0))))
      (if (and r (equal key (r-key r))) (r-instead r)
	(let* ((top (page-top l)) (from (kernel::language-of-text (shown-text top 6000) (attribute top "lang"))))
	  (if (and r (equal (r-from r) from) (equal (r-into r) into)) nil (setq r (make-rendering :from from :into into) key (list (first key) (second key) (third key) into 0)))
	  (setf (getf (living-more l) :rendering) r (r-key r) key (r-wanted r) nil)
	  (setf (r-instead r) (if (or (null from) (equal from into)) nil
				(take-apart top from #'(lambda (text) (known-in r text)) #'(lambda (text e) (if (< (gethash text (r-asked r) 0) 2) (push (cons text e) (r-wanted r)))))))
	  (setf (r-wanted r) (nreverse (r-wanted r)))
	  (let ((title (own-title l))) (if (and (r-instead r) (find-if #'alpha-char-p title) (null (known-in r title)) (< (gethash title (r-asked r) 0) 2)) (push (cons title nil) (r-wanted r))))
	  (r-instead r))))))
(defun own-title (l) (one-spaced (string-trim " " (if (realm-of l) (title-now l) (or (getf (living-more l) :title) "")))))
(defun title-as-shown (l) (let ((r (rendering-of l)) (own (own-title l))) (or (and r (r-from r) (known-in r own)) own)))
(defun translated-from (l) (let ((r (rendering-of l))) (if (and r (r-instead r) (> (hash-table-count (r-known r)) 0)) (kernel::language-name (r-from r)) nil)))	;"French", or NIL if it's shown as it was written
(defun instead-shown-p (l) (let ((r (rendering-of l))) (and r (r-instead r) t)))
(defun language-of-page (l) (let ((top (page-top l))) (if top (kernel::language-of-text (shown-text top 6000) (attribute top "lang")) nil)))
(defun translating-said (l)			;for the window's line
  (let ((r (rendering-of l))) (cond ((null r) nil) ((r-trouble r) (format nil (kernel:tr "It can't be translated: ~A" :format) (r-trouble r))) ((r-busy r) (format nil (kernel:tr "Translating from ~A" :format) (kernel:tr (or (kernel::language-name (r-from r)) (r-from r)) :label))) (t nil))))
(defun near-first (l wanted)			;what's in the window, then what's below it, then what's above; what can't be seen, as a closed menu, comes last
  (let* ((places (if (living-page l) (find-places (living-page l)) nil)) (top (or (getf (living-more l) :y) 0)))
    (flet ((far (e) (let* ((p (if (and e places) (car (gethash e places)) nil)) (y (if p (/ (second p) 64) nil)) (bottom (if p (+ y (/ (fourth p) 64)) nil))) (cond ((null e) -1) ((or (null p) (<= (third p) 64) (<= (fourth p) 64) (< (+ (first p) (third p)) 0) (eq (style-value (element-style e) "visibility") :hidden)) 1000000000) ((> bottom top) (max 0 (- y top))) (t (+ 100000000 (- top y)))))))
      (mapcar #'cdr (stable-sort (mapcar #'(lambda (w) (cons (far (cdr w)) w)) wanted) #'< :key #'car)))))
(defvar *at-a-time* 1000)			;characters: few enough that the first are soon seen
(defvar *between-looks* 0.6)			;seconds: the page is laid out anew for what's come
(defun ask-more (l)				;after the page has been shown
  (let ((r (rendering-of l)))
    (if (or (null r) (r-busy r) (r-trouble r) (null (r-wanted r)) (eq (living-teller l) :stopped)) nil
      (let ((some nil) (n 0))
	(dolist (w (near-first l (r-wanted r)))
	  (let* ((text (car w)) (again (> (gethash text (r-asked r) 0) 0)))	;one that didn't fit is tried once more, by itself
	    (cond ((member text some :test #'string=) nil) ((or (and some again) (and some (> (+ n (length text)) *at-a-time*)) (>= (length some) 40)) (return)) (t (push text some) (incf n (length text)) (if again (return))))))
	(setq some (nreverse some)) (dolist (x some) (incf (gethash x (r-asked r) 0))) (setf (r-wanted r) nil (r-busy r) t)
	(let ((box (living-box l)) (title (own-title l)))
	  (kernel:process-run-function "Translating a Page"
	    #'(lambda ()
		(let ((got nil) (last (get-internal-real-time)) (trouble "It was stopped"))
		  (flet ((send () (if got (kernel:send-message box (list :words r (shiftf got nil) nil nil))) (setq last (get-internal-real-time))))
		    (unwind-protect
			 (setq trouble (handler-case (progn (kernel::translate-passages some (kernel::language-name (r-into r)) :from (kernel::language-name (r-from r)) :about title
									      :tell #'(lambda (l) (setq got (append got l)) (if (> (- (get-internal-real-time) last) (* *between-looks* internal-time-units-per-second)) (send)))
									      :stop #'(lambda () (or (eq (living-teller l) :stopped) (not (eq r (rendering-of l)))))) nil)
					 (error (c) (princ-to-string c))))
		      (kernel:send-message box (list :words r got t trouble)))))))))))
  nil)
(defun words-came (l r pairs over trouble)	;a message of that process's. Gives T if the page has to be shown anew
  (dolist (p pairs) (if (and (stringp (second p)) (rendering-fits-p (first p) (second p))) (progn (remember-rendered r (first p) (second p)) (setf (gethash (first p) (r-known r)) (second p)) (incf (r-count r)))))
  (if over (setf (r-busy r) nil (r-trouble r) trouble (r-key r) nil))
  (and (eq r (rendering-of l)) (or pairs over) t))

;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; CSS's syntax: a text to parts, and parts to rules and declarations. Written from CSS Syntax, level 3 (W3C's draft). Ours.
;;; A text is taken to parts once. Each opening bracket then knows where it's closed, so a block can be passed over at once: what's tried as a declaration and turns out to be a rule costs nothing, however deep blocks are in one another.
(in-package "WEB-STYLE")

(defconstant +deepest+ 200)			;brackets in brackets; what's deeper is empty
(defstruct (part (:copier nil) (:constructor new-part (kind text number word from to)))
  kind						;:IDENT :FUNCTION :AT :HASH :STRING :URL :NUMBER :PERCENTAGE :DIMENSION :MARK :SPACE :CDO :CDC :PAREN :BRACKET :BRACE :CLOSE :BAD-STRING :BAD-URL
  text						;a name as it's written; a string; a unit
  number					;the number; for a hash T if it's an ID; for a bracket where it's closed
  word						;for a name or a unit: a keyword if it's one that's known, in small letters. For a mark, its character
  from to					;where it is in the text
  content)					;what's in a bracket or a function, once it's asked for
(defmethod print-object ((p part) stream) (print-unreadable-object (p stream) (format stream "~A ~S ~S" (part-kind p) (or (part-text p) (part-word p)) (part-number p))))

;;;; Names that mean something. Only those that our own sources mention are symbols: a sheet can't make new ones
(defvar *words* (make-hash-table :test 'equal))	;in small letters -> keyword
(defmacro know (&rest names) `(dolist (n ',names) (setf (gethash (string-downcase (symbol-name n)) *words*) n)))
(defun small (s) (if (every #'(lambda (c) (char= c (char-downcase c))) s) s (string-downcase s)))
(defun word-of (s) (values (gethash (small s) *words*)))

;;;; Characters
(declaim (inline digit-p))
;; where */ is, from FROM on, or NIL. SEARCH may make a list of all that follows, and there may be thousands of comments
(defun comment-end (s from) (let ((i from)) (loop (let ((p (position #\/ s :start (min i (length s))))) (if (null p) (return nil)) (if (and (> p from) (char= (char s (1- p)) #\*)) (return (1- p))) (setq i (1+ p))))))
(defun digit-p (c) (and c (char<= #\0 c #\9)))
(defun begins-name-p (c) (and c (or (char<= #\a c #\z) (char<= #\A c #\Z) (eql c #\_) (and (> (char-code c) 127) (other-letter-p (char-code c))))))
(defun other-letter-p (n) (or (= n #xB7) (<= #xC0 n #xD6) (<= #xD8 n #xF6) (<= #xF8 n #x37D) (<= #x37F n #x1FFF) (= n #x200C) (= n #x200D) (= n #x203F) (= n #x2040) (<= #x2070 n #x218F) (<= #x2C00 n #x2FEF) (<= #x3001 n #xD7FF) (<= #xF900 n #xFDCF) (<= #xFDF0 n #xFFFD) (>= n #x10000)))
(defun in-name-p (c) (or (begins-name-p c) (digit-p c) (eql c #\-)))
(defun clean (s)				;one kind of new line, no zeros
  (if (find-if #'(lambda (c) (let ((n (char-code c))) (or (= n 13) (= n 12) (= n 0) (<= #xD800 n #xDFFF)))) s)
    (let ((l nil) (before nil)) (loop for c across s do (let ((n (char-code c))) (if (and (= n 10) (eql before 13)) nil (push (cond ((or (= n 13) (= n 12)) #\Newline) ((or (= n 0) (<= #xD800 n #xDFFF)) (code-char #xFFFD)) (t c)) l)) (setq before n))) (coerce (nreverse l) 'simple-string))
    (coerce s 'simple-string)))

(defun power (n e) (cond ((> e 60) 0) ((< e -60) 0) ((>= e 0) (* n (expt 10 e))) (t (/ n (expt 10 (- e))))))
(defun number-of (whole digits-after exponent negative)	;an integer, or a single float; nothing's too large
  (let* ((x (if (and (= whole 0)) 0 (if (> exponent 60) (expt 10 38) (power whole (- exponent digits-after))))) (x (if negative (- x) x))) (cond ((integerp x) (max (min x (expt 10 37)) (- (expt 10 37)))) (t (float (max (min x (expt 10 37)) (- (expt 10 37))) 1.0f0)))))

(defun parts-of (s)				;the vector of S's parts; S is clean already
  (declare (type simple-string s))
  (let ((n (length s)) (i 0) (out (make-array 64 :adjustable t :fill-pointer 0)) (open nil))
    (declare (fixnum n i))
    (labels
	((at (d) (let ((k (+ i d))) (if (< k n) (schar s k) nil))) (escape-p (d) (and (eql (at d) #\\) (not (eql (at (1+ d)) #\Newline)) (at (1+ d)) t))
	 (name-p (d) (let ((c (at d))) (cond ((eql c #\-) (or (begins-name-p (at (1+ d))) (eql (at (1+ d)) #\-) (escape-p-end (1+ d)))) ((begins-name-p c) t) (t (escape-p-end d)))))
	 (escape-p-end (d) (and (eql (at d) #\\) (not (eql (at (1+ d)) #\Newline))))	;at the end too: it stands for an unknown character
	 (number-p (d) (let ((c (at d))) (cond ((digit-p c) t) ((eql c #\.) (digit-p (at (1+ d)))) ((or (eql c #\+) (eql c #\-)) (or (digit-p (at (1+ d))) (and (eql (at (1+ d)) #\.) (digit-p (at (+ d 2)))))) (t nil))))
	 (escaped ()				;after the backslash
	   (let ((c (at 0)))
	     (if (null c) (code-char #xFFFD)
	       (let ((d (digit-char-p c 16)))
		 (if (and d (< (char-code c) 128))
		   (let ((x 0)) (dotimes (k 6) (let ((d (and (at 0) (< (char-code (at 0)) 128) (digit-char-p (at 0) 16)))) (if d (progn (setq x (+ (* 16 x) d)) (incf i)) (return)))) (if (and (at 0) (blank-p (at 0))) (incf i)) (if (or (= x 0) (<= #xD800 x #xDFFF) (> x #x10FFFF)) (code-char #xFFFD) (code-char x)))
		   (progn (incf i) c))))))
	 (name ()
	   (let ((from i)) (loop (if (in-name-p (at 0)) (incf i) (return)))
	     (if (not (escape-p-end 0)) (subseq s from i)
	       (let ((l (nreverse (coerce (subseq s from i) 'list)))) (loop (cond ((in-name-p (at 0)) (push (at 0) l) (incf i)) ((escape-p-end 0) (incf i) (push (escaped) l)) (t (return)))) (coerce (nreverse l) 'simple-string)))))
	 (put (kind text number word from) (let ((p (new-part kind text number word from i))) (vector-push-extend p out) p))
	 (numeric (from)
	   (let ((minus (eql (at 0) #\-)) (x 0) (after 0) (e 0) (whole t))
	     (declare (fixnum after))
	     (if (or minus (eql (at 0) #\+)) (incf i))
	     (loop (let ((c (at 0))) (if (digit-p c) (progn (if (< x 100000000000000000) (setq x (+ (* 10 x) (- (char-code c) 48))) (decf after)) (incf i)) (return))))
	     (if (and (eql (at 0) #\.) (digit-p (at 1))) (progn (setq whole nil) (incf i) (loop (let ((c (at 0))) (if (digit-p c) (progn (if (< x 100000000000000000) (progn (setq x (+ (* 10 x) (- (char-code c) 48))) (incf after))) (incf i)) (return))))))
	     (if (and (member (at 0) '(#\e #\E)) (or (digit-p (at 1)) (and (member (at 1) '(#\+ #\-)) (digit-p (at 2)))))
	       (let ((down (eql (at 1) #\-))) (setq whole nil) (incf i (if (digit-p (at 1)) 1 2)) (loop (let ((c (at 0))) (if (digit-p c) (progn (if (< e 1000) (setq e (+ (* 10 e) (- (char-code c) 48)))) (incf i)) (return)))) (if down (setq e (- e)))))
	     (let* ((v (number-of x after e minus)) (v (if whole v (float v 1.0f0))))
	       (cond ((name-p 0) (let ((u (name))) (put :dimension u v (word-of u) from))) ((eql (at 0) #\%) (incf i) (put :percentage nil v nil from)) (t (put :number nil v nil from))))))
	 (text (end from)
	   (let ((a i))
	     (loop (let ((c (at 0))) (if (or (null c) (eql c end) (eql c #\Newline) (eql c #\\)) (return) (incf i))))
	     (if (eql (at 0) end) (progn (incf i) (put :string (subseq s a (1- i)) nil nil from))
	       (let ((l (nreverse (coerce (subseq s a i) 'list))))
		 (loop (let ((c (at 0))) (cond ((null c) (return (put :string (coerce (nreverse l) 'simple-string) nil nil from))) ((eql c end) (incf i) (return (put :string (coerce (nreverse l) 'simple-string) nil nil from))) ((eql c #\Newline) (return (put :bad-string nil nil nil from)))
					       ((eql c #\\) (incf i) (cond ((null (at 0))) ((eql (at 0) #\Newline) (incf i)) (t (push (escaped) l)))) (t (push c l) (incf i)))))))))
	 (url (from)
	   (let ((l nil))
	     (flet ((spaces () (loop (if (and (at 0) (blank-p (at 0))) (incf i) (return)))) (good () (return-from url (put :url (coerce (nreverse l) 'simple-string) nil nil from)))
		    (bad () (loop (let ((c (at 0))) (cond ((null c) (return)) ((eql c #\)) (incf i) (return)) ((escape-p 0) (incf i) (escaped)) (t (incf i))))) (return-from url (put :bad-url nil nil nil from))))
	       (spaces)
	       (loop (let ((c (at 0))) (cond ((null c) (good)) ((eql c #\)) (incf i) (good)) ((blank-p c) (spaces) (if (or (null (at 0)) (eql (at 0) #\))) nil (bad))) ((or (find c "\"'(") (< (char-code c) 32) (= (char-code c) 127)) (bad)) ((eql c #\\) (if (escape-p-end 0) (progn (incf i) (push (escaped) l)) (bad))) (t (push c l) (incf i))))))))
	 (named (from)
	   (let ((w (name)))
	     (cond ((not (eql (at 0) #\()) (put :ident w nil (word-of w) from))
		   ((and (string-equal w "url") (let ((k 1)) (loop (if (and (at k) (blank-p (at k))) (incf k) (return))) (not (member (at k) '(#\" #\'))))) (incf i) (url from))
		   (t (incf i) (let ((p (put :function w nil (word-of w) from))) (push (cons #\) p) open)))))))
      (loop
	(let ((c (at 0)) (from i))
	  (cond ((null c) (return))
		((blank-p c) (loop (if (and (at 0) (blank-p (at 0))) (incf i) (return))) (put :space nil nil nil from))
		((and (eql c #\/) (eql (at 1) #\*)) (let ((e (comment-end s (+ i 2)))) (setq i (if e (+ e 2) n))))
		((or (eql c #\") (eql c #\')) (incf i) (text c from))
		((and (eql c #\#) (or (in-name-p (at 1)) (escape-p-end 1))) (incf i) (let ((id (name-p 0))) (put :hash (name) id nil from)))
		((and (or (digit-p c) (eql c #\+) (eql c #\-) (eql c #\.)) (number-p 0)) (numeric from))
		((and (eql c #\-) (eql (at 1) #\-) (eql (at 2) #\>)) (incf i 3) (put :cdc nil nil nil from)) ((and (eql c #\<) (eql (at 1) #\!) (eql (at 2) #\-) (eql (at 3) #\-)) (incf i 4) (put :cdo nil nil nil from))
		((and (eql c #\@) (name-p 1)) (incf i) (let ((w (name))) (put :at w nil (word-of w) from)))
		((name-p 0) (named from))
		((find c "([{") (incf i) (push (cons (ecase c (#\( #\)) (#\[ #\]) (#\{ #\})) (put (ecase c (#\( :paren) (#\[ :bracket) (#\{ :brace)) nil nil c from)) open))
		((find c ")]}") (incf i) (let ((k (length out))) (put :close nil nil c from) (if (and open (eql (car (car open)) c)) (setf (part-number (cdr (pop open))) k))))
		(t (incf i) (put :mark nil nil c from)))))
      (dolist (o open) (setf (part-number (cdr o)) (length out)))	;never closed: at the end
      out)))

;;;; From the vector: lists of values, declarations, rules. A range is from A up to, not with, B
(defstruct (source (:copier nil)) text parts)
(defun source-of (text) (let ((s (clean text))) (make-source :text s :parts (parts-of s))))
(defun opens-p (p) (member (part-kind p) '(:paren :bracket :brace :function)))
(defun after (p i) (if (opens-p p) (1+ (part-number p)) (1+ i)))	;the place after the part at I, with all that's in it
(defun values-between (source a b &optional (depth 0))
  (let ((v (source-parts source)) (l nil) (i a))
    (loop (if (>= i b) (return (nreverse l)))
	  (let ((p (aref v i))) (if (and (opens-p p) (null (part-content p))) (setf (part-content p) (if (> depth +deepest+) nil (values-between source (1+ i) (min b (part-number p)) (1+ depth))))) (push p l) (setq i (after p i))))))
(defstruct (setting (:copier nil)) name word value important text)	;NAME in small letters unless it begins with --; TEXT: how the value's written, if it does
(defstruct (rule (:copier nil)) name word prelude source from to start end)	;NAME: of an @ rule, or NIL. FROM TO: the prelude's place; START END: the block's, or NIL
(defun kind-at (source i b) (if (< i b) (part-kind (aref (source-parts source) i)) nil))
(defun mark-at (source i b c) (and (< i b) (let ((p (aref (source-parts source) i))) (and (eq (part-kind p) :mark) (eql (part-word p) c)))))
(defun past-spaces (source i b) (loop (if (eq (kind-at source i b) :space) (incf i) (return i))))
(defun text-between (source a b) (let ((v (source-parts source))) (if (>= a b) "" (subseq (source-text source) (part-from (aref v a)) (let ((last (aref v (1- b)))) (part-to last))))))
(defun custom-p (name) (and (> (length name) 1) (char= (char name 0) #\-) (char= (char name 1) #\-)))

(defun declaration-at (source i b nested)	;a declaration or NIL, and the place after its semicolon. NESTED: as soon as it can't be one it's given up
  (let* ((v (source-parts source)) (p (aref v i)) (name (if (eq (part-kind p) :ident) (part-text p) nil)) (at (if name (past-spaces source (1+ i) b) i)))
    (if (or (null name) (not (mark-at source at b #\:))) (values nil (if nested i (past-semicolon source i b)))
      (let* ((custom (custom-p name)) (a (past-spaces source (1+ at) b)) (e a) (brace nil) (some nil))
	(loop (if (or (>= e b) (mark-at source e b #\;)) (return)) (let ((p (aref v e))) (case (part-kind p) (:brace (if (and some nested (not custom)) (return-from declaration-at (values nil i))) (setq brace t some t)) (:space nil) (t (setq some t))) (if (and brace (not custom) nested (not (member (part-kind p) '(:brace :space))) (not (mark-at source e b #\!)) (not (eq (part-word p) :important))) (return-from declaration-at (values nil i))) (setq e (min b (after p e)))))
	(let* ((next (min b (1+ e))) (end e) (important nil))
	  (flet ((back () (loop (if (and (> end a) (eq (kind-at source (1- end) b) :space)) (decf end) (return)))))
	    (back)
	    (if (and (> end a) (let ((p (aref v (1- end)))) (and (eq (part-kind p) :ident) (string-equal (part-text p) "important"))))
	      (let ((k (- end 2))) (loop (if (and (>= k a) (eq (kind-at source k b) :space)) (decf k) (return))) (if (and (>= k a) (mark-at source k b #\!)) (progn (setq important t end k) (back)))))
	    (let ((l (values-between source a end)))
	      (if (and (not custom) (find :brace l :key #'part-kind) (> (count :space l :key #'part-kind :test-not #'eq) 1)) (values nil (if nested i next))
		(values (make-setting :name (if custom name (small name)) :word (if custom nil (part-word p)) :value l :important important :text (if custom (text-between source a end) nil)) next)))))))))
(defun past-semicolon (source i b) (let ((v (source-parts source))) (loop (if (>= i b) (return b)) (if (mark-at source i b #\;) (return (1+ i))) (setq i (min b (after (aref v i) i))))))
(defun rule-at (source i b nested)		;a rule or NIL, and the place after it
  (let* ((v (source-parts source)) (p (aref v i)) (name (if (eq (part-kind p) :at) (part-text p) nil)) (a (if name (1+ i) i)) (e a))
    (loop
      (cond ((>= e b) (return (values (if name (make-rule :name (small name) :word (part-word p) :source source :from a :to e) nil) b)))
	    ((and (or name nested) (mark-at source e b #\;)) (return (values (if name (make-rule :name (small name) :word (part-word p) :source source :from a :to e) nil) (1+ e))))
	    ((eq (kind-at source e b) :brace)
	     (let* ((end (min b (part-number (aref v e)))) (first (past-spaces source a e)) (q (if (< first e) (aref v first) nil)))
	       (if (and (null name) q (eq (part-kind q) :ident) (custom-p (part-text q)) (mark-at source (past-spaces source (1+ first) e) e #\:)) (return (values nil (if nested (past-semicolon source i b) (min b (1+ end))))))
	       (return (values (make-rule :name (if name (small name) nil) :word (if name (part-word p) nil) :source source :from a :to e :start (1+ e) :end end) (min b (1+ end))))))
	    (t (setq e (min b (after (aref v e) e))))))))
(defun rule-values (r) "What's in a rule's block, as values. A second value's NIL if it has none." (if (rule-start r) (values (values-between (rule-source r) (rule-start r) (rule-end r)) t) (values nil nil)))
(defun rule-prelude-values (r) (or (rule-prelude r) (setf (rule-prelude r) (values-between (rule-source r) (rule-from r) (rule-to r)))))
(defun rule-prelude-text (r) "What's before a rule's block, as it's written, without comments." (let ((s (text-between (rule-source r) (rule-from r) (rule-to r)))) (loop (let* ((a (search "/*" s)) (e (if a (comment-end s (+ a 2)) nil))) (if (null a) (return s)) (setq s (concatenate 'string (subseq s 0 a) (if e (subseq s (+ e 2)) "")))))))

(defun rules-between (source a b)
  (let ((l nil) (i a))
    (loop (if (>= i b) (return (nreverse l)))
	  (if (member (kind-at source i b) '(:space :cdo :cdc)) (incf i) (multiple-value-bind (r next) (rule-at source i b nil) (if r (push r l)) (setq i (max next (1+ i))))))))
(defun contents-between (source a b)
  (let ((l nil) (i a))
    (loop (if (>= i b) (return (nreverse l)))
	  (cond ((or (eq (kind-at source i b) :space) (mark-at source i b #\;)) (incf i))
		((eq (kind-at source i b) :at) (multiple-value-bind (r next) (rule-at source i b t) (if r (push r l)) (setq i (max next (1+ i)))))
		(t (multiple-value-bind (d next) (declaration-at source i b t) (if d (progn (push d l) (setq i next)) (multiple-value-bind (r next) (rule-at source i b t) (if r (push r l)) (setq i (max next (1+ i)))))))))))
(defun parse-sheet (text) "A style sheet's rules, in order. What's in a rule's block is read when PARSE-CONTENTS or PARSE-RULES is asked for it." (let ((s (source-of text))) (rules-between s 0 (length (source-parts s)))))
(defun parse-rule (text)
  "The one rule that TEXT is, or NIL if it's anything else."
  (let* ((s (source-of text)) (b (length (source-parts s))) (i (past-spaces s 0 b))) (if (>= i b) nil (multiple-value-bind (r next) (rule-at s i b nil) (if (and r (>= (past-spaces s next b) b)) r nil)))))
(defun parse-rules (r) "The rules in the block of an @ rule such as @media." (if (rule-start r) (rules-between (rule-source r) (rule-start r) (rule-end r)) nil))
(defun parse-contents (x) "The declarations and rules in a rule's block, or in a text, in order." (if (rule-p x) (if (rule-start x) (contents-between (rule-source x) (rule-start x) (rule-end x)) nil) (let ((s (source-of x))) (contents-between s 0 (length (source-parts s))))))
(defun parse-declarations (text)
  "The declarations of a style attribute."
  (let* ((s (source-of text)) (b (length (source-parts s))) (l nil) (i 0))
    (loop (if (>= i b) (return (nreverse l)))
	  (cond ((or (eq (kind-at s i b) :space) (mark-at s i b #\;)) (incf i)) ((eq (kind-at s i b) :at) (setq i (max (1+ i) (nth-value 1 (rule-at s i b nil)))))
		(t (multiple-value-bind (d next) (declaration-at s i b nil) (if d (push d l)) (setq i (max next (1+ i)))))))))
(defun parse-values (text) "A text's values." (let ((s (source-of text))) (values-between s 0 (length (source-parts s)))))
(defun commas (l)				;L without spaces at each one's ends, in lists as the commas divide it
  "The list of values L, as lists, divided where its commas are."
  (let ((all nil) (one nil)) (flet ((over () (loop (if (and one (eq (part-kind (car one)) :space)) (pop one) (return))) (push (nreverse one) all) (setq one nil))) (dolist (p l) (cond ((and (eq (part-kind p) :mark) (eql (part-word p) #\,)) (over)) ((and (null one) (eq (part-kind p) :space))) (t (push p one)))) (over) (nreverse all))))

(defun an+b (text)				;by its characters, as the parts of -n+3 fall in odd places
  "A and B of a text such as 2n+1, odd or -n+3; NIL if it's none."
  (let* ((parts (remove :space (parse-values text) :key #'part-kind)) (s (string-trim " 	
" (clean text))) (n (length s)) (i 0))
    (labels ((c () (if (< i n) (char s i) nil)) (spaces () (loop (if (and (c) (blank-p (c))) (incf i) (return)))) (digits () (let ((x nil)) (loop (if (digit-p (c)) (progn (setq x (+ (* 10 (or x 0)) (- (char-code (c)) 48))) (incf i)) (return))) x)) (no () (return-from an+b nil)))
      (if (null parts) (no)) (setq s (string-downcase s))
      (if (search "/*" s) (let ((out s)) (loop (let* ((a (search "/*" out)) (e (if a (or (comment-end out (+ a 2)) (length out)) nil))) (if a (setq out (concatenate 'string (subseq out 0 a) (subseq out (min (length out) (+ e 2))))) (return)))) (setq s (string-trim " 	
" out) n (length s))))
      (if (find #\\ s) (setq s (format nil "~{~A~}" (mapcar #'(lambda (p) (case (part-kind p) (:ident (small (part-text p))) (:dimension (format nil "~D~A" (part-number p) (small (part-text p)))) (t (no)))) parts)) n (length s)))
      (cond ((string= s "odd") (values 2 1)) ((string= s "even") (values 2 0))
	    (t (let* ((sign (case (c) (#\+ (incf i) 1) (#\- (incf i) -1) (t 1))) (x (digits)))
		 (if (eql (c) #\n)
		   (let ((a (* sign (or x 1)))) (incf i) (spaces)
		     (if (null (c)) (values a 0) (let ((sign (case (c) (#\+ 1) (#\- -1) (t (no))))) (incf i) (spaces) (let ((b (digits))) (if (and b (null (c))) (values a (* sign b)) (no))))))
		   (if (and x (null (c))) (values 0 (* sign x)) (no)))))))))

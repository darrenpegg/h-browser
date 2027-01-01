;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; Fonts that come with a page: what @font-face says of each, and which of a family's are nearest to what an element asks for. Written from CSS Fonts 4 (4.1 to 4.5, 5.2). Ours.
(in-package "WEB-STYLE")
(know :local :format :tech :auto :normal :bold :italic :oblique :none :swap)
(defstruct (web-face (:copier nil)) family sources (light 400) (heavy 400) (slanted nil) (narrow 100) (broad 100) ranges ascent descent gap)
;;; SOURCES: (:URL address) and (:LOCAL name), to be tried in turn. LIGHT, HEAVY: from which weight to which it goes. NARROW, BROAD: the same of its width, in percent. RANGES: ((from . to) ...), the characters it's for, or NIL for all. ASCENT, DESCENT, GAP: of the letters' size, or NIL for what the font says
(defun read-web-face (settings text)		;TEXT: a function that gives the text of a value's parts
  (let ((f (make-web-face)))
    (dolist (s settings (if (and (web-face-family f) (web-face-sources f)) f nil))
      (let* ((name (setting-name s)) (v (trimmed (setting-value s))) (l (no-spaces v)))
	(flet ((is (x) (string= name x)) (share () (let ((p (only l #'a-length-or-percent))) (if (and (amount-p p) (eq (car p) :percent) (>= (cdr p) 0)) (/ (cdr p) 100) nil))))
	  (cond ((is "font-family") (let ((n (read-families l))) (if (and n (null (cdr n))) (setf (web-face-family f) (string (car n))))))
		((is "src") (let ((x (loop for one in (commas v) for source = (read-source (no-spaces one)) if source collect source))) (if x (setf (web-face-sources f) x))))
		((is "font-weight") (let ((n (mapcar #'(lambda (p) (cond ((word-in p '(:normal :auto)) 400) ((word-in p '(:bold)) 700) (t (let ((n (a-number p))) (if (and n (<= 1 n 1000)) n nil))))) l))) (if (and n (null (cddr n)) (not (member nil n))) (setf (web-face-light f) (reduce #'min n) (web-face-heavy f) (reduce #'max n)))))
		((is "font-style") (if l (setf (web-face-slanted f) (if (word-in (car l) '(:italic :oblique)) t nil))))
		((is "font-stretch") (let ((n (mapcar #'(lambda (p) (read-stretch (list p))) l))) (if (and n (null (cddr n)) (not (member nil n))) (setf (web-face-narrow f) (reduce #'min n) (web-face-broad f) (reduce #'max n)))))
		((is "unicode-range") (let ((x (read-ranges (funcall text (setting-value s))))) (if x (setf (web-face-ranges f) x))))
		((is "ascent-override") (setf (web-face-ascent f) (share))) ((is "descent-override") (setf (web-face-descent f) (share))) ((is "line-gap-override") (setf (web-face-gap f) (share)))))))))
(defun read-source (l)				;of SRC, or NIL if it's of a kind that can't be used here
  (let ((p (car l)) (good t))
    (if (null p) (return-from read-source nil))
    (dolist (x (cdr l)) (if (eq (part-kind x) :function)
			  (let ((words (loop for y in (part-content x) if (part-text y) collect (string-downcase (part-text y)))))
			    (case (part-word x) (:format (if (notany #'(lambda (w) (member w '("woff2" "woff" "truetype" "opentype" "woff2-variations" "woff-variations" "truetype-variations" "opentype-variations") :test #'string=)) words) (setq good nil)))
			      (:tech (if (notevery #'(lambda (w) (member w '("variations" "features-opentype" "features-aat") :test #'string=)) words) (setq good nil)))))
			  (setq good nil)))
    (cond ((not good) nil) ((an-address p) (if (string= (an-address p) "") nil (list :url (whole-address (an-address p)))))
	  ((and (eq (part-kind p) :function) (eq (part-word p) :local)) (list :local (format nil "~{~A~^ ~}" (loop for x in (part-content p) if (part-text x) collect (part-text x))))) (t nil))))
(defun read-ranges (s)				;U+26, U+0-7F, U+4??, ...; NIL if it's wrong
  (let ((all nil) (a 0) (s (remove-if #'(lambda (c) (member c '(#\Space #\Newline #\Tab #\Return #\Page))) s)))
    (loop
      (let* ((e (or (position #\, s :start a) (length s))) (one (subseq s a e)) (n (length one)) (dash (position #\- one)) (any (position #\? one)))
	(flet ((number (from to) (if (and (< from to) (<= (- to from) 6)) (handler-case (parse-integer one :start from :end to :radix 16) (error () nil)) nil)))
	  (if (not (and (> n 2) (char-equal (char one 0) #\U) (char= (char one 1) #\+))) (return nil))
	  (let ((low (cond (any (if (= any 2) 0 (number 2 any))) (t (number 2 (or dash n))))) (high (cond (any nil) (dash (number (1+ dash) n)) (t (number 2 n)))))
	    (if any (let ((k (- n any))) (if (or (null low) (> (- n 2) 6) (find #\? one :start any :test-not #'char=)) (return nil)) (setq low (ash low (* 4 k)) high (+ low (1- (ash 1 (* 4 k)))))))
	    (if (or (null low) (null high) (> low high) (> low #x10FFFF)) (return nil)) (push (cons low (min high #x10FFFF)) all)))
	(if (>= e (length s)) (return (nreverse all))) (setq a (1+ e))))))
(defun in-ranges-p (code ranges) (or (null ranges) (dolist (r ranges nil) (if (<= (car r) code (cdr r)) (return t)))))

;;;; The nearest
(defun how-far (want low high first)		;from WANT to what goes from LOW to HIGH. FIRST: :BELOW if what's less is looked at before what's more, or :ABOVE; what's on the other side is farther than all on this one
  (cond ((<= low want high) 0) ((> want high) (+ (- want high) (if (eq first :below) 0 10000))) (t (+ (- low want) (if (eq first :above) 0 10000)))))
(defun weight-far (want low high)		;from 400 to 500, what's up to 500 is first, then what's less, then what's more
  (cond ((<= low want high) 0) ((< want 400) (how-far want low high :below)) ((> want 500) (how-far want low high :above))
	((and (> low want) (<= low 500)) (- low want)) ((< high want) (+ 10000 (- want high))) (t (+ 20000 (- low want)))))
(defun nearest-faces (faces family weight slanted stretch)
  "Of FACES those that stand for FAMILY in that weight, slant and width: several, if each has characters of its own. NIL if there's no such family."
  (let ((l (remove-if-not #'(lambda (f) (string-equal (web-face-family f) family)) faces)))
    (flet ((keep (far) (if l (let ((least (reduce #'min (mapcar far l)))) (setq l (remove-if-not #'(lambda (f) (= (funcall far f) least)) l))))))
      (keep #'(lambda (f) (how-far stretch (web-face-narrow f) (web-face-broad f) (if (<= stretch 100) :below :above))))
      (keep #'(lambda (f) (if (eq (and slanted t) (web-face-slanted f)) 0 1)))
      (keep #'(lambda (f) (weight-far weight (web-face-light f) (web-face-heavy f))))
      l)))

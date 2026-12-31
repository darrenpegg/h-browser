;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; Who's told that an element is another size, or has come in sight: ResizeObserver and IntersectionObserver. And the CSS object.
;;; Written from Resize Observer, Intersection Observer (W3C), and CSSOM's "The CSS.escape() Method" and css-conditional's supports(). Ours.
(in-package "WEB-OBJECTS")

(defstruct (watcher (:include platform) (:copier nil)) kind callback (targets nil) (records nil) root (margins '((0) (0) (0) (0))) (margin-text "0px 0px 0px 0px") (thresholds '(0)))	;TARGETS: lists (element what-it-was-last options)
(defmethod kind-of ((x watcher)) (if (eq (watcher-kind x) :size) "ResizeObserver" "IntersectionObserver"))
(defun watchers () (getf (realm-more (this-realm)) :watchers))
(defun watch (o e &optional options)
  (setf (watcher-targets o) (append (remove e (watcher-targets o) :key #'car) (list (list e nil options))))
  (let ((r (this-realm))) (if (member o (getf (realm-more r) :watchers)) nil (setf (getf (realm-more r) :watchers) (append (getf (realm-more r) :watchers) (list o)))))
  (host-call :look))				;they're told of how it is at first, too
(defun unwatch (o e)				;E: NIL for all
  (setf (watcher-targets o) (if e (remove e (watcher-targets o) :key #'car) nil))
  (if (null (watcher-targets o)) (setf (getf (realm-more (this-realm)) :watchers) (remove o (watchers)))))

;;;; Sizes
(defun pixels-of (style name) (let ((v (style-value* style name))) (if (realp v) v 0)))
(defun style-value* (style name) (if style (web-style:style-value style name) nil))
(defun inner-size (e)				;(left top width height) of the content, in the padding's box
  (let* ((s (host-call :style e)) (l (pixels-of s "padding-left")) (tp (pixels-of s "padding-top")) (v (host-call :view-box e)))
    (if (or (null v) (null s)) (list 0 0 0 0) (list l tp (max 0 (- (nth 2 v) l (pixels-of s "padding-right"))) (max 0 (- (nth 3 v) tp (pixels-of s "padding-bottom")))))))
(defun size-entry (e)
  (let* ((in (inner-size e)) (box (around-all (host-call :boxes e))) (scale (or (third (host-call :size)) 1)))
    (flet ((size (w h) (fixed-list (list (make-plain :kind "ResizeObserverSize" :value (cons w h))))))
      (make-plain :kind "ResizeObserverEntry" :value (list :target e :rect (make-rect :x (first in) :y (second in) :w (third in) :h (fourth in) :fixed nil) :border (size (rect-w box) (rect-h box)) :content (size (third in) (fourth in)) :dots (size (round (* scale (third in))) (round (* scale (fourth in)))))))))
(defun size-watched (e options) (let ((how (getf options :box))) (if (equal how "border-box") (let ((b (around-all (host-call :boxes e)))) (list (rect-w b) (rect-h b))) (cddr (inner-size e)))))
(define-members "ResizeObserver" (:new (f) (make-watcher :kind :size :callback f)) (:op "observe" (o e options) (watch o e options)) (:op "unobserve" (o e) (unwatch o e)) (:op "disconnect" (o) (unwatch o nil)))
(define-members "ResizeObserverEntry" (:get "target" (x) (getf (plain-value x) :target)) (:get "contentRect" (x) (getf (plain-value x) :rect)) (:get "borderBoxSize" (x) (entry-sizes x :border)) (:get "contentBoxSize" (x) (entry-sizes x :content)) (:get "devicePixelContentBoxSize" (x) (entry-sizes x :dots)))
(defun entry-sizes (x k) (coerce (node-list-now (getf (plain-value x) k)) 'list))
(define-members "ResizeObserverSize" (:get "inlineSize" (x) (d (car (plain-value x)))) (:get "blockSize" (x) (d (cdr (plain-value x)))))

;;;; What's in sight
(defun read-margins (text)			;four of (pixels) or (nil . share), as for the margin property
  (let ((l (mapcar #'(lambda (p) (let* ((n (length p)) (px (and (> n 2) (string-equal (subseq p (- n 2)) "px"))) (share (and (> n 1) (char= (char p (1- n)) #\%))) (v (if (or px share) (plain-number (subseq p 0 (- n (if px 2 1)))) (let ((v (plain-number p))) (if (and v (zerop v)) v nil))))) (cond ((null v) (refuse "SyntaxError" "~S isn't a margin" text)) (share (cons nil (/ v 100))) (t (list v))))) (split-words text))))
    (if (> (length l) 4) (refuse "SyntaxError" "~S isn't a margin" text))
    (let* ((a (or (first l) (list 0))) (b (or (second l) a)) (c (or (third l) a)) (d (or (fourth l) b))) (list a b c d))))
(defun split-words (s) (let ((l nil) (from nil)) (dotimes (i (1+ (length s)) (nreverse l)) (if (or (= i (length s)) (blank-p (char s i))) (if from (progn (push (subseq s from i) l) (setq from nil))) (if from nil (setq from i))))))
(defun plain-number (s)				;such as -12.5, exactly; or NIL
  (let* ((minus (and (> (length s) 0) (char= (char s 0) #\-))) (s (if (and (> (length s) 0) (find (char s 0) "+-")) (subseq s 1) s)) (dot (position #\. s)) (whole (subseq s 0 dot)) (part (if dot (subseq s (1+ dot)) "")))
    (if (and (every #'digit-char-p whole) (every #'digit-char-p part) (< 0 (+ (length whole) (length part)) 30)) (* (if minus -1 1) (+ (if (string= whole "") 0 (parse-integer whole)) (if (string= part "") 0 (/ (parse-integer part) (expt 10 (length part)))))) nil)))
(defun margin-text (l) (format nil "~{~A~^ ~}" (mapcar #'(lambda (m) (if (car m) (format nil "~Apx" (number-word (car m))) (format nil "~A%" (number-word (* 100 (cdr m)))))) l)))
(defun number-word (n) (if (integerp n) n (string-right-trim "." (string-right-trim "0" (format nil "~,4F" n)))))
(define-members "IntersectionObserver"
  (:new (f options)
    (let* ((l (getf options :threshold)) (l (if (listp l) l (list l))) (l (or (sort (copy-list l) #'<) (list 0))) (margins (read-margins (or (getf options :rootmargin) ""))) (root (getf options :root)))
      (if (notevery #'(lambda (x) (<= 0 x 1)) l) (js:range-error "A threshold is from 0 to 1"))
      (make-watcher :kind :sight :callback f :root (if (eq root :null) nil root) :margins margins :margin-text (margin-text margins) :thresholds l)))
  (:get "root" (o) (watcher-root o)) (:get "rootMargin" (o) (watcher-margin-text o)) (:get "thresholds" (o) (mapcar #'d (watcher-thresholds o)))
  (:op "observe" (o e) (if (find e (watcher-targets o) :key #'car) nil (watch o e))) (:op "unobserve" (o e) (unwatch o e)) (:op "disconnect" (o) (unwatch o nil)) (:op "takeRecords" (o) (prog1 (reverse (watcher-records o)) (setf (watcher-records o) nil))))
(define-members "IntersectionObserverEntry" (:get "time" (x) (d (getf (plain-value x) :time))) (:get "rootBounds" (x) (getf (plain-value x) :root)) (:get "boundingClientRect" (x) (getf (plain-value x) :box)) (:get "intersectionRect" (x) (getf (plain-value x) :seen)) (:get "isIntersecting" (x) (getf (plain-value x) :in)) (:get "intersectionRatio" (x) (d (getf (plain-value x) :ratio))) (:get "target" (x) (getf (plain-value x) :target)))
(defun edges (r) (list (rect-x r) (rect-y r) (+ (rect-x r) (rect-w r)) (+ (rect-y r) (rect-h r))))
(defun both-in (a b)				;of two (left top right bottom): NIL if they don't even touch
  (if (and a b) (let ((l (max (first a) (first b))) (tp (max (second a) (second b))) (r (min (third a) (third b))) (bt (min (fourth a) (fourth b)))) (if (and (<= l r) (<= tp bt)) (list l tp r bt) nil)) nil))
(defun rect-of (e) (if e (make-rect :x (first e) :y (second e) :w (- (third e) (first e)) :h (- (fourth e) (second e)) :fixed nil) (make-rect :fixed nil)))
(defun root-edges (o)
  (let* ((root (watcher-root o)) (size (host-call :size)) (e (if (and root (element-p root)) (edges (around-all (host-call :boxes root))) (list 0 0 (or (first size) 0) (or (second size) 0)))) (w (- (third e) (first e))) (h (- (fourth e) (second e))))
    (destructuring-bind (a b c d) (mapcar #'(lambda (m of) (if (car m) (car m) (* (cdr m) of))) (watcher-margins o) (list h w h w)) (list (- (first e) d) (- (second e) a) (+ (third e) b) (+ (fourth e) c)))))
(defun seen-part (o e root)			;of E, after what cuts it off on the way up
  (let ((part (edges (around-all (host-call :boxes e)))) (top (watcher-root o)))
    (do ((p (node-parent e) (node-parent p))) ((or (null p) (not (element-p p)) (eq p top)))
      (let ((s (host-call :style p))) (if (and s (not (member (element-tag p) '(:html :body))) (member (style-value* s "overflow-x") '(:hidden :scroll :auto :clip))) (setq part (both-in part (edges (around-all (host-call :boxes p))))))))
    (both-in part root)))
(defun sight-now (o e root)			;(values which-threshold in entry)
  (let* ((there (and (in-page-p e) (host-call :boxes e) (or (null (watcher-root o)) (not (element-p (watcher-root o))) (and (not (eq e (watcher-root o))) (inside-p e (watcher-root o)))))) (box (if there (around-all (host-call :boxes e)) (make-rect))) (seen (if there (seen-part o e root) nil)) (area (* (rect-w box) (rect-h box)))
	 (ratio (cond ((null seen) 0) ((zerop area) 1) (t (min 1 (/ (* (- (third seen) (first seen)) (- (fourth seen) (second seen))) area))))) (which (if seen (or (position-if #'(lambda (x) (> x ratio)) (watcher-thresholds o)) (length (watcher-thresholds o))) 0)))
    (values which (and seen t) (make-plain :kind "IntersectionObserverEntry" :value (list :time (now) :target e :ratio ratio :in (and seen t) :root (rect-of root) :seen (rect-of seen) :box (make-rect :x (rect-x box) :y (rect-y box) :w (rect-w box) :h (rect-h box) :fixed nil))))))

(defun look-around ()				;the page has been laid out, or scrolled: tells the watchers what's another way than it was
  (dolist (o (copy-list (watchers)))
    (let ((root (if (eq (watcher-kind o) :sight) (root-edges o) nil)))
      (dolist (x (copy-list (watcher-targets o)))
	(if root (multiple-value-bind (which in entry) (sight-now o (first x) root) (let ((new (list which in))) (if (equal new (second x)) nil (progn (setf (second x) new) (push entry (watcher-records o))))))
	  (let ((new (if (in-page-p (first x)) (size-watched (first x) (third x)) (list 0 0)))) (if (equal new (or (second x) '(0 0))) nil (progn (setf (second x) new) (push (size-entry (first x)) (watcher-records o)))))))
      (let ((records (reverse (watcher-records o)))) (if records (progn (setf (watcher-records o) nil) (from-outside (inner-call (watcher-callback o) (mirror o) (js:new-array (mapcar #'mirror records)) (mirror o)))))))))

;;;; CSS
(defun css-escape (s)
  (with-output-to-string (o)
    (dotimes (i (length s))
      (let* ((c (char s i)) (n (char-code c)))
	(cond ((= n 0) (write-char (code-char #xFFFD) o))
	      ((or (<= 1 n 31) (= n 127) (and (<= 48 n 57) (or (= i 0) (and (= i 1) (char= (char s 0) #\-))))) (format o "\\~(~X~) " n))
	      ((and (= i 0) (= (length s) 1) (char= c #\-)) (write-string "\\-" o))
	      ((or (>= n 128) (find c "-_") (<= 48 n 57) (<= 65 n 90) (<= 97 n 122)) (write-char c o))
	      (t (write-char #\\ o) (write-char c o)))))))
(defun css-supports (l)				;a property and a value, or a condition
  (flet ((ok (s) (handler-case (and (web-style::supported-p (web-style:parse-values s)) t) (error () nil))))
    (if (cdr l) (and (not (find #\; (second l))) (ok (format nil "(~A: ~A)" (first l) (second l)))) (or (ok (first l)) (ok (format nil "(~A)" (first l)))))))
(defvar *old-makers*				;new Image() and its like: HTML's legacy factory functions
  '(("Image" "HTMLImageElement" "(function(){'use strict'; const d=document; return function Image(width,height){ if(!new.target) throw new TypeError('Image needs new'); const e=d.createElement('img'); if(width!==undefined) e.width=width; if(height!==undefined) e.height=height; return e }})()")
    ("Audio" "HTMLAudioElement" "(function(){'use strict'; const d=document; return function Audio(src){ if(!new.target) throw new TypeError('Audio needs new'); const e=d.createElement('audio'); e.setAttribute('preload','auto'); if(src!==undefined) e.setAttribute('src',src); return e }})()")
    ("Option" "HTMLOptionElement" "(function(){'use strict'; const d=document; return function Option(text='',value,defaultSelected=false,selected=false){ if(!new.target) throw new TypeError('Option needs new'); const e=d.createElement('option'); if((text=String(text))!=='') e.append(text); if(value!==undefined) e.setAttribute('value',value); if(defaultSelected) e.setAttribute('selected',''); e.selected=!!selected; return e }})()")))
(defun install-more ()				;CSS, and an old name of Document
  (let ((o (js:new-object)) (global (js:our :global)))
    (put-method o "escape" #'(lambda (fn this &rest l) (declare (ignore fn this)) (if l (js-text (css-escape (lisp-text (js:to-text (car l))))) (bad-type "What's to be escaped?"))) 1)
    (put-method o "supports" #'(lambda (fn this &rest l) (declare (ignore fn this)) (if l (if (css-supports (mapcar #'(lambda (x) (lisp-text (js:to-text x))) (all-given l))) t nil) (bad-type "What's to be supported?"))) 1)
    (js:put-own global (js:n "CSS") o 5)
    (dolist (x *old-makers*)
      (destructuring-bind (called class-name text) x (let ((class (js:get-value global (key class-name))) (f (js::evaluate text))) (if (js:nullish-p class) nil (progn (js:put-own f (js:n "prototype") (js:get-value class (js:n "prototype")) 0) (js:put-own global (key called) f 5))))))
    (let ((d (js:get-value global (js:n "Document")))) (if (js:nullish-p d) nil (js:put-own global (js:n "HTMLDocument") d 5)))))

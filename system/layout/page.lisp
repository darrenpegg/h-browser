;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; A whole page. Ours.
(in-package "WEB-LAYOUT")

(defstruct (page (:copier nil)) root (wide 0) (high 0) document fonts)	;ROOT: the box of the document's element. WIDE, HIGH: in units, all that can be scrolled to
(defun lay-out-page (document wide high &optional stamp)
  "Boxes with places for DOCUMENT, whose elements have their styles, in a window of WIDE by HIGH pixels. STAMP: (nil . 0) at first, or NIL. With the same one again, what's as it was then is taken over, so all else must be the same: the window, the fonts, and what's asked about pictures."
  (let* ((*document* document) (*stamp* stamp) (*letter-apart* nil) (*cut* nil) (*fonts* (or (and stamp (car stamp)) (make-hash-table :test #'eq))) (*plain-styles* (make-hash-table :test #'eq)) (*counters* nil) (*quote-depth* 0) (*wants-high* nil) (*view-w* (units wide)) (*view-h* (units high)) (*mode* (if (eq (document-mode document) :quirks) :quirks :standard))
	 (e (root-element document)) (style (if e (element-style e) nil)))
    (if stamp (progn (setf (car stamp) *fonts*) (incf (cdr stamp)) (if e (look-at-kept e))))
    (if (or (null style) (eq (style-value style "display") :none)) (make-page :document document :wide *view-w* :high *view-h*)
      (let* ((top (make-box :style (web-style::bare-style style) :kind :block :part :page :apart t)) (inner (make-builder :box top)))
	(gather-element inner e style 0) (finish-box inner) (mend-loose top)
	(lay-again top document wide high)))))
(defun lay-again (top document wide high)
  (let ((*view-w* (units wide)) (*view-h* (units high)))
    (set-edges top *view-w*)
    (lay-inside top *view-w* *view-h* nil 0 0 nil nil)
    (setf (box-high top) (max (box-high top) *view-h*))
    (let ((f (make-frame :wide *view-w* :high *view-h*))) (place-all top 0 0 f f *view-w* *view-h*))
    (multiple-value-bind (w h) (reach-of top) (make-page :root top :document document :wide (max w *view-w*) :high (max h *view-h*) :fonts *fonts*))))
(defun reach-of (b)				;how far to the right and down what's in it goes, from its corner; kept in those that can be scrolled
  (let ((w (box-wide b)) (h (box-high b)))
    (dolist (l (box-lines b)) (setq h (max h (+ (line-y l) (line-high l)))) (dolist (p (line-pieces l)) (setq w (max w (+ (piece-x p) (piece-wide p))))))
    (flet ((look (c) (multiple-value-bind (cw ch) (reach-of c) (if (not (eq (prop c "position") :fixed)) (setq w (max w (+ (box-x c) (box-shift-x c) cw)) h (max h (+ (box-y c) (box-shift-y c) ch)))))))
      (dolist (c (box-children b)) (look c)) (if (box-inside b) (loop for i across (inside-items (box-inside b)) do (if (item-box i) (look (item-box i))))))
    (setf (box-scroll-wide b) w (box-scroll-high b) h)
    (if (eq (prop b "overflow-x") :visible) (values w h) (values (box-wide b) (box-high b)))))
(defun print-boxes (b &optional (stream *standard-output*) (deep 0) (most 30))	;for looking at
  (if (< deep most)
    (progn
      (format stream "~&~v@T~A~@[#~A~]~@[.~A~] ~A  ~,1F,~,1F  ~,1F x ~,1F" deep (if (box-element b) (element-name (box-element b)) "-") (and (box-element b) (attribute (box-element b) "id")) (and (box-element b) (let ((c (attribute (box-element b) "class"))) (and c (subseq c 0 (min 30 (length c)))))) (or (box-part b) (box-kind b)) (dots (box-x b)) (dots (box-y b)) (dots (box-wide b)) (dots (box-high b)))
      (dolist (l (box-lines b)) (format stream "~&~v@T| ~,1F,~,1F ~,1F x ~,1F ~{~A~^ ~}" (+ deep 1) (dots (line-x l)) (dots (line-y l)) (dots (line-wide l)) (dots (line-high l)) (mapcar #'(lambda (p) (case (piece-kind p) (:text (format nil "~,1F:~S" (dots (piece-x p)) (subseq (piece-text p) (piece-start p) (min (piece-end p) (+ (piece-start p) 50))))) (t (format nil "~A~,1F+~,1F" (piece-kind p) (dots (piece-x p)) (dots (piece-wide p)))))) (line-pieces l))))
      (dolist (c (box-children b)) (print-boxes c stream (1+ deep) most))
      (if (box-inside b) (loop for i across (inside-items (box-inside b)) do (if (item-box i) (print-boxes (item-box i) stream (1+ deep) most)))))))
(defun with-page-fonts (page f) (let ((*fonts* (or (page-fonts page) (make-hash-table :test #'eq)))) (funcall f)))
(defun font-of-now (style) (font-of style))

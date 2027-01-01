;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; What scripts may know and ask of the page's fonts: document.fonts, and FontFace for one that a script brings. Written from CSS Font Loading 3. Ours.
;;; Whoever made the realm says by :FONT-STATE how far a font is (:UNLOADED :LOADING :LOADED :ERROR), and fetches it when told :FONT-LOAD; it calls FONTS-LOOK when something may have changed
(in-package "WEB-OBJECTS")
(defstruct (font-object (:include platform) (:copier nil)) web (told nil) (source nil) (failed nil) (last :unloaded) (promise nil) (own nil))	;TOLD: ((name . text) ...) as a script gave it. OWN: a script's, not a sheet's
(defstruct (font-set (:include plain-target) (:copier nil)) (known nil) (added nil) (ready nil) (settled nil) (busy nil) (came nil) (lost nil))	;KNOWN: the sheets', as they were asked for last
(defmethod kind-of ((x font-object)) (declare (ignorable x)) "FontFace") (defmethod kind-of ((x font-set)) (declare (ignorable x)) "FontFaceSet")
(defvar *font-parts* '(("style" . "font-style") ("weight" . "font-weight") ("width" . "font-stretch") ("unicodeRange" . "unicode-range") ("variant" . "font-variant") ("featureSettings" . "font-feature-settings") ("variationSettings" . "font-variation-settings") ("display" . "font-display") ("ascentOverride" . "ascent-override") ("descentOverride" . "descent-override") ("lineGapOverride" . "line-gap-override") ("sizeAdjust" . "size-adjust")))
(defun set-of-page () (or (getf (realm-more (this-realm)) :font-set) (setf (getf (realm-more (this-realm)) :font-set) (make-font-set))))

;;;; One font
(defun web-of (x)				;what its words come to, as if they stood in a sheet
  (let* ((s (with-output-to-string (o) (format o "@font-face{font-family:x;src:~A" (or (font-object-source x) "local(x)")) (loop for (name . v) in (font-object-told x) do (format o ";~A:~A" (cdr (assoc name *font-parts* :test #'string=)) v)) (write-string "}" o))) (w (car (web-style:sheet-fonts (web-style:make-sheet s)))))
    (if w (setf (web-style:web-face-family w) (let ((f (getf-family x))) f))) w))
(defun getf-family (x) (or (cdr (assoc "family" (font-object-told x) :test #'string=)) (if (font-object-web x) (web-style:web-face-family (font-object-web x)) "")))
(defun bare-family (s) (let ((s (string-trim '(#\Space) s))) (if (and (> (length s) 1) (find (char s 0) "\"'") (char= (char s 0) (char s (1- (length s))))) (subseq s 1 (1- (length s))) s)))
(defun part-of-font (x name)			;as text
  (let ((v (assoc name (font-object-told x) :test #'string=)) (w (font-object-web x)))
    (flet ((range (a b usual unit) (if (and (= a b) (= a usual)) "normal" (format nil "~A~A~:[~*~*~; ~A~A~]" (plain-size a) unit (/= a b) (plain-size b) unit))) (share (n) (if n (format nil "~A%" (plain-size (* 100 n))) "normal")))
      (cond (v (cdr v)) ((null w) "normal") ((string= name "style") (if (web-style:web-face-slanted w) "italic" "normal")) ((string= name "weight") (range (web-style:web-face-light w) (web-style:web-face-heavy w) 400 "")) ((string= name "width") (range (web-style:web-face-narrow w) (web-style:web-face-broad w) 100 "%"))
	    ((string= name "unicodeRange") (format nil "~{~A~^, ~}" (mapcar #'(lambda (r) (if (= (car r) (cdr r)) (format nil "U+~X" (car r)) (format nil "U+~X-~X" (car r) (cdr r)))) (or (web-style:web-face-ranges w) '((0 . #x10FFFF))))))
	    ((string= name "display") "auto") ((string= name "sizeAdjust") "100%") ((string= name "ascentOverride") (share (web-style:web-face-ascent w))) ((string= name "descentOverride") (share (web-style:web-face-descent w))) ((string= name "lineGapOverride") (share (web-style:web-face-gap w))) (t "normal")))))
(defun plain-size (n) (if (= n (round n)) (round n) (/ (round (* n 100)) 100.0)))
(defun change-font (x name v) (let ((old (font-object-told x))) (setf (font-object-told x) (cons (cons name v) (remove name old :key #'car :test #'string=))) (if (font-object-own x) (let ((w (web-of x))) (if w (let ((from (font-object-web x))) (if (and from (null (font-object-source x))) (setf (web-style:web-face-sources w) (web-style:web-face-sources from))) (setf (font-object-web x) w) (tell-added)))))))
(defun font-state (x) (cond ((font-object-failed x) :error) ((null (font-object-web x)) :error) (t (or (host-call :font-state (font-object-web x)) :unloaded))))
(defun font-promise (x) (or (font-object-promise x) (setf (font-object-promise x) (let ((p (quiet (js:new-promise)))) (settle-font x p (font-state x)) p))))
(defun settle-font (x p state) (case state (:loaded (js:settle p :fulfilled (mirror x))) (:error (js:settle p :rejected (or (font-object-failed x) (mirror (make-dom-exception :name "NetworkError" :text "The font couldn't be had")))))))
(defun load-font (x) (let ((p (font-promise x))) (if (member (font-state x) '(:unloaded :loading)) (progn (host-call :font-load (font-object-web x)) (setf (font-object-last x) :loading) (let ((s (set-of-page))) (pushnew x (getf (realm-more (this-realm)) :fonts-loading)) (begin-loading s)))) p))
(defun font-from-script (family source options)
  (let* ((x (make-font-object :own t :source (if (stringp source) source nil))))
    (setf (font-object-told x) (cons (cons "family" (bare-family family)) (loop for (key name) in '((:style "style") (:weight "weight") (:stretch "width") (:width "width") (:unicoderange "unicodeRange") (:featuresettings "featureSettings") (:variationsettings "variationSettings") (:display "display") (:ascentoverride "ascentOverride") (:descentoverride "descentOverride") (:linegapoverride "lineGapOverride"))
							      for v = (getf options key) if (and (stringp v) (string/= v "normal")) collect (cons name v))))
    (flet ((wrong (kind text) (setf (font-object-failed x) (mirror (make-dom-exception :name kind :text text)))))
      (let ((w (web-of x)))
	(cond ((null w) (wrong "SyntaxError" "The font's source can't be read"))
	      ((stringp source) (setf (font-object-web x) w))
	      (t (let ((a (host-call :font-octets (let ((v (js:bytes-of source))) (if v (copy-seq v) nil))))) (if a (setf (web-style:web-face-sources w) (list (list :url a)) (font-object-web x) w) (wrong "SyntaxError" "That's no font that can be read")))))))
    x))
(macrolet ((parts () `(progn ,@(mapcar #'(lambda (p) `(define-members "FontFace" (:get ,(car p) (x) (part-of-font x ,(car p))) (:set ,(car p) (x v) (change-font x ,(car p) v)))) '(("style") ("weight") ("width") ("unicodeRange") ("variant") ("featureSettings") ("variationSettings") ("display") ("ascentOverride") ("descentOverride") ("lineGapOverride") ("sizeAdjust")))))) (parts))
(define-members "FontFace" (:new (family source options) (font-from-script family source options)) (:get "family" (x) (getf-family x)) (:set "family" (x v) (change-font x "family" (bare-family v)))
  (:get "status" (x) (string-downcase (symbol-name (font-state x)))) (:op "load" (x) (load-font x)) (:get "loaded" (x) (font-promise x)))

;;;; All of them
(defun fonts-of-set (s)				;the sheets' first, in their order
  (let ((now (host-call :page-fonts))) (setf (font-set-known s) (mapcar #'(lambda (w) (or (find w (font-set-known s) :key #'font-object-web) (make-font-object :web w))) now)) (append (font-set-known s) (reverse (font-set-added s)))))
(defun tell-added () (host-call :fonts-added (loop for x in (font-set-added (set-of-page)) if (and (font-object-web x) (not (font-object-failed x))) collect (font-object-web x))))
(defun begin-loading (s) (if (font-set-busy s) nil (progn (setf (font-set-busy s) t) (if (font-set-settled s) (setf (font-set-ready s) nil (font-set-settled s) nil)) (add-task #'(lambda () (fire s "loading" :kind "FontFaceSetLoadEvent" :init (list :fontfaces nil)))))))
(defun ready-now (s) (or (font-set-ready s) (setf (font-set-ready s) (js:new-promise))))
(defun fonts-look ()				;who has come, and whether all is done
  (let* ((s (getf (realm-more (this-realm)) :font-set)) (loading nil))
    (if (null s) nil
      (progn
	(dolist (x (remove-duplicates (append (fonts-of-set s) (getf (realm-more (this-realm)) :fonts-loading))))
	  (let ((now (font-state x)) (was (font-object-last x)))
	    (if (and (eq was :loading) (eq now :unloaded)) (progn (host-call :font-load (font-object-web x)) (setq now (font-state x)) (if (eq now :unloaded) (setq now :loading))))	;one source had nothing: the next
	    (if (eq now :loading) (setq loading t))
	    (if (eq now was) nil
	      (progn (setf (font-object-last x) now)
		     (case now (:loading (begin-loading s))
		       ((:loaded :error) (setf (getf (realm-more (this-realm)) :fonts-loading) (remove x (getf (realm-more (this-realm)) :fonts-loading))) (if (eq now :loaded) (push x (font-set-came s)) (push x (font-set-lost s))) (if (font-object-promise x) (settle-font x (font-object-promise x) now))))))))
	(if (or loading (not (getf (realm-more (this-realm)) :loaded)) (host-call :fonts-busy)) nil
	  (progn
	    (if (font-set-busy s)
	      (let ((came (reverse (shiftf (font-set-came s) nil))) (lost (reverse (shiftf (font-set-lost s) nil)))) (setf (font-set-busy s) nil)
		(fire s "loadingdone" :kind "FontFaceSetLoadEvent" :init (list :fontfaces came)) (if lost (fire s "loadingerror" :kind "FontFaceSetLoadEvent" :init (list :fontfaces lost)))))
	    (if (or (font-set-settled s) (font-set-busy s)) nil (progn (setf (font-set-settled s) t) (js:settle (ready-now s) :fulfilled (mirror s))))))))))
(defun fonts-meant (s font text)		;those that FONT, as in the property of that name, has for what's in TEXT
  (let* ((l (if (member (string-downcase (string-trim '(#\Space) font)) '("inherit" "initial" "unset" "revert" "revert-layer" "default") :test #'string=) nil (web-style::read-settings (web-style:parse-declarations (concatenate 'string "font:" font))))) (names (cdr (assoc (web-style::place-named "font-family") l :test #'eql))) (all (fonts-of-set s)))
    (if (or (not (consp names)) (search "var(" font)) (refuse "SyntaxError" "~S names no font" font))
    (flet ((v (name usual) (let ((x (assoc (web-style::place-named name) l :test #'eql))) (if (and x (cdr x)) (cdr x) usual))))
      (let ((weight (v "font-weight" 400)) (stretch (v "font-stretch" 100)))
	(loop for n in names if (stringp n) append
	  (let ((near (web-style:nearest-faces (loop for x in all if (font-object-web x) collect (font-object-web x)) n (if (numberp weight) weight (if (eq weight :bolder) 700 400)) (not (eq (v "font-style" :normal) :normal)) (if (numberp stretch) stretch 100))))
	    (remove-if-not #'(lambda (x) (and (member (font-object-web x) near) (some #'(lambda (c) (web-style:in-ranges-p (char-code c) (web-style:web-face-ranges (font-object-web x)))) text))) all)))))))
(define-members "FontFaceSet" (:pairs (s) (mapcar #'(lambda (x) (cons x x)) (fonts-of-set s))) (:get "size" (s) (length (fonts-of-set s))) (:op "has" (s x) (and (member x (fonts-of-set s)) t))
  (:op "add" (s x) (if (font-object-own x) nil (refuse "InvalidModificationError" "That font is a sheet's")) (if (member x (font-set-added s)) nil (progn (push x (font-set-added s)) (if (eq (font-state x) :loading) (begin-loading s)) (tell-added))) s)
  (:op "delete" (s x) (if (member x (font-set-added s)) (progn (setf (font-set-added s) (remove x (font-set-added s))) (tell-added) t) nil)) (:op "clear" (s) (if (font-set-added s) (progn (setf (font-set-added s) nil) (tell-added))) :undefined)
  (:get "status" (s) (fonts-of-set s) (if (or (font-set-busy s) (some #'(lambda (x) (eq (font-state x) :loading)) (font-set-known s))) "loading" "loaded")) (:get "ready" (s) (if (font-set-settled s) nil (add-task #'fonts-look)) (ready-now s))
  (:op "check" (s font text) (every #'(lambda (x) (eq (font-state x) :loaded)) (fonts-meant s font text)))
  (:op "load" (s font text)
    (let ((p (js:new-promise)))
      (js:with-caught (e)
	(let* ((l (fonts-meant s font text)) (left (length l)))
	  (if (null l) (js:settle p :fulfilled (js:new-array nil)) (dolist (x l) (once-settled (load-font x) #'(lambda (v) (declare (ignore v)) (if (= (decf left) 0) (js:settle p :fulfilled (js:new-array (mapcar #'mirror l)))) :undefined) #'(lambda (e) (js:settle p :rejected e) :undefined)))))
	(js:settle p :rejected e))
      p)))
(define-members "FontFaceSetLoadEvent" (:new (type init) (event-from-script "FontFaceSetLoadEvent" type init)))
(define-members "Document" (:get "fonts" (d) (declare (ignore d)) (set-of-page)))

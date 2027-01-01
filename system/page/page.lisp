;;; -*- Mode: Lisp; Package: WEB-PAGE -*-
;;; A living page: what's at an address, read, styled, laid out and painted, and all it asks for besides. It has a process of its own, which is told things by messages and tells whoever shows it by a function: a picture that comes late, or a page that can't be read, holds up no window.
;;; Whether its scripts run is said by *SCRIPTS* in scripts.lisp, which has the turns of such a page. Written from HTML's sections on navigation, base addresses and pictures with sources to choose from (WHATWG). Ours.
(defpackage "WEB-PAGE" (:use "COMMON-LISP" "WEB-DOCUMENT" "WEB-STYLE" "WEB-LAYOUT" "WEB-PAINT" "WEB-ADDRESS" "WEB-NET")
  (:shadow #:text) (:shadowing-import-from "WEB-LAYOUT" #:line #:box) (:export #:open-page #:tell-page #:living #:living-address #:living-title #:living-document #:living-page #:living-trouble #:living-parent #:load-page #:page-view #:spot-at #:place-named #:link-address #:guess-address))
(in-package "WEB-PAGE")

(defstruct (living (:copier nil)) address (base "") title document trouble styler page finder fetched (pictures (make-hash-table :test #'equal)) (wanted nil) (wide 800) (high 600) box teller (scaled nil) (more nil) (halted nil) (mode :usual) (from nil) (how nil))	;HOW: a plist of :METHOD, :HEADERS and :BODY, if it's what a form sent
;;; ADDRESS: where it was found in the end. BASE: what addresses in it are joined to. TROUBLE: a text, why it isn't there. FETCHED: what's been got already, by address. PICTURES: by address, a PICTURE, or :NONE. WANTED: addresses of pictures that were asked for and aren't there yet. WIDE, HIGH: the window, in pixels of the page. BOX: where it's told things. TELLER: a function of what's new; :STOPPED, when it's over. MORE: :SCALE, and :NEW if it has to be laid out again. HALTED: nothing more is to be fetched, but what's there is shown. MODE: as FETCH has it; :ANY when one goes back. FROM: the address of the page whose link this was
(defun join (base a) (let ((x (ignore-errors (parse-address (string-trim '(#\Space #\Newline #\Tab #\Return #\Page) a) base)))) (if x (address-text x) nil)))
(defun scheme-of (a) (subseq a 0 (or (position #\: a) 0)))
(defun may-ask-p (l a) (and a (or (not (string= (scheme-of a) "file")) (string= (scheme-of (living-address l)) "file"))))	;a page from the network can't have the machine's own files
(defun guess-address (text)			;what somebody typed: an address, a file's name, or a name such as example.com
  (let ((s (string-trim " " text)))
    (cond ((string= s "") nil) ((find (char s 0) "/~") (address-text (parse-address (with-output-to-string (o) (write-string "file://" o) (loop for c across (if (char= (char s 0) #\~) (concatenate 'string (string-right-trim "/" (namestring (user-homedir-pathname))) (subseq s 1)) s) do (if (find c "%#? ") (format o "%~2,'0X" (char-code c)) (write-char c o)))))))
	  ((and (member (string-downcase (scheme-of s)) '("http" "https" "file" "data" "about") :test #'string=) (parse-address s)) (address-text (parse-address s)))
	  (t (let ((a (parse-address (concatenate 'string "https://" s)))) (if a (address-text a) nil))))))

;;;; Getting things
(defvar *slow* 1.5)				;seconds that a page waits for its sheets before it's shown without the late ones
(defun get-one (l a stop patience own) (handler-case (fetch a :stop stop :patience patience :mode (living-mode l) :page (if own nil (living-address l)) :from (living-from l) :method (if own (getf (living-how l) :method "GET") "GET") :headers (if own (getf (living-how l) :headers) (if (member a (getf (living-more l) :fonts-asked) :test #'string=) (list (cons "Origin" (page-origin l))) nil)) :body (if own (getf (living-how l) :body) nil)) (error (c) (princ-to-string c))))	;a FOUND, or why not. OWN: it's the page itself
(defvar *at-once* 16) (defvar *from-one* 6)	;how many things a page fetches at the same time, and how many of them from the same machine. The browser's settings
(defun machine-of (a) (let ((x (ignore-errors (parse-address a)))) (princ-to-string (or (and x (address-host x)) ""))))
(defun get-many (l addresses take &key make (patience 30) tick own)	;several at a time, each by a process that's told what to get and sends it back. TAKE: a function of the address and what was found. MAKE: what's done with what was found, by the process that fetched it, before TAKE gets it, a function of that and the address: so pictures are read on all processors. TICK: called now and then meanwhile. T, if all came; NIL, if it was stopped: then the connections are ended too, and nobody waits for them
  (if (living-halted l) (return-from get-many nil))
  (let* ((left (remove-duplicates addresses :test #'equal :from-end t)) (doing 0) (box (kernel:make-mailbox "what a page asked for")) (over nil) (machines (make-hash-table :test #'equal)))
    (labels ((free-p (a) (< (gethash (machine-of a) machines 0) *from-one*))
	     (next () (loop (let ((a (if (< doing *at-once*) (find-if #'free-p left) nil))) (if a (begin a) (return)))))
	     (begin (a) (setq left (remove a left :test #'equal :count 1)) (incf (gethash (machine-of a) machines 0)) (incf doing) (kernel:process-run-function "Fetch" #'(lambda () (let ((f "It was stopped")) (unwind-protect (setq f (let ((got (get-one l a #'(lambda () over) patience own))) (if make (funcall make got a) got))) (kernel:send-message box (cons a f))))))))
      (next)
      (loop (if (= doing 0) (return t))
	    (multiple-value-bind (m there) (kernel:receive-message box 0.2)
	      (if (stopped-p l) (progn (setq over t) (return nil)))
	      (if there (progn (decf doing) (decf (gethash (machine-of (car m)) machines)) (next) (funcall take (car m) (cdr m))))
	      (if tick (funcall tick)))))))
(defun stopped-p (l) (let ((b (living-box l))) (if b (loop (multiple-value-bind (m there) (kernel:receive-message b 0) (if (not there) (return (or (living-halted l) (eq (living-teller l) :stopped)))) (hear l m))) nil)))
(defun get-now (l a &optional own) (let ((got "It was stopped")) (get-many l (list a) #'(lambda (a f) (declare (ignore a)) (setq got f)) :own own) got))
(defun text-of-found (f) (if (found-p f) (values (decode (found-octets f) (found-parameter f "charset"))) nil))
(defun page-origin (l) (origin-of (living-address l)))	;scripts.lisp
(defun as-needed (l a) (if (member a (getf (living-more l) :fonts-asked) :test #'string=) (let ((mine (page-origin l))) #'(lambda (f) (as-font f mine))) #'as-picture))	;what's made of what was fetched from A
(defun as-font (f mine)				;a face, or :NONE. MINE: the page's origin: another machine's font is only used if that one says it may be, as the standard has it
  (if (or (not (found-p f)) (>= (found-status f) 400)) :none
    (let* ((a (parse-address (found-address f))) (said (cdr (assoc "Access-Control-Allow-Origin" (found-headers f) :test #'string-equal))))
      (if (or (null a) (member (address-scheme a) '("data" "file") :test #'string=) (string= (origin-of (found-address f)) mine) (and said (or (string= said "*") (string= said mine))))
	(handler-case (kernel::read-face (formats:font-octets (found-octets f))) (error () :none)) :none))))
(defvar *most-fonts* 300)			;that a page may bring
(defun font-named (l a axes ask)		;see *FONT-AT*
  (if (not (and a (may-ask-p l a))) :none
    (let ((p (gethash a (living-pictures l))) (asked (getf (living-more l) :fonts-asked)))
      (cond ((kernel::face-p p) (if axes (let ((key (cons a axes))) (or (gethash key (living-pictures l)) (setf (gethash key (living-pictures l)) (handler-case (kernel::face-at p axes) (error () p))))) p)) (p :none) ((not ask) nil) ((member a asked :test #'string=) nil) ((>= (length asked) *most-fonts*) :none)
	    (t (push a (getf (living-more l) :fonts-asked)) (push a (getf (living-more l) :fonts-open)) (pushnew a (living-wanted l) :test #'equal) nil)))))
(defun font-state-now (l w ask)			;how far the web-face W is; ASK: what's next of its sources is asked for
  (dolist (s (web-face-sources w) :error)
    (let ((v (if (eq (car s) :local) (or (web-paint::own-file (second s)) :none) (font-named l (second s) nil ask))))
      (cond ((eq v :none)) (v (return :loaded)) (t (return (if (member (second s) (getf (living-more l) :fonts-asked) :test #'string=) :loading :unloaded)))))))
(defun font-of-octets (l octets)		;a script's own: its address here, or NIL
  (let ((face (if octets (handler-case (kernel::read-face (formats:font-octets octets)) (error () nil)) nil)) (a (format nil "font:~D" (incf (getf (living-more l) :font-count 0))))) (if face (progn (setf (gethash a (living-pictures l)) face) a) nil)))
(defun settle-fonts (l)				;another finder, if the sheets have other fonts than before, or one has come: then all is laid out anew
  (let* ((faces (if (living-styler l) (append (getf (living-more l) :own-fonts) (web-style:styler-fonts (living-styler l))) nil)) (open (getf (living-more l) :fonts-open)) (left (remove-if #'(lambda (a) (gethash a (living-pictures l))) open)))
    (if (and (= (length left) (length open)) (let ((old (getf (living-more l) :fonts))) (and (= (length old) (length faces)) (every #'eq old faces)))) nil
      (setf (getf (living-more l) :fonts-open) left (getf (living-more l) :fonts) (copy-list faces) (living-finder l) (page-font-finder :japanese (getf (living-more l) :japanese) :faces faces)))))
(defun as-picture (f)
  (if (not (found-p f)) :none
    (handler-case
      (let* ((p (if (eq (formats:picture-kind-of (found-octets f)) :svg) (return-from as-picture (picture-of-drawing (found-octets f))) (formats:read-picture (found-octets f)))) (w (formats:picture-width p)) (h (formats:picture-height p)) (o (formats:picture-pixels p)) (d (make-array (* w h) :element-type '(unsigned-byte 32))) (n (* w h)))
	(declare (type (simple-array (unsigned-byte 8) (*)) o) (type (simple-array (unsigned-byte 32) (*)) d) (fixnum n))
	(dotimes (i n) (let ((j (* 4 i))) (declare (fixnum j)) (setf (aref d i) (logior (ash (aref o j) 24) (ash (aref o (+ 1 j)) 16) (ash (aref o (+ 2 j)) 8) (aref o (+ 3 j))))))
	(make-picture :wide w :high h :data d))
      (error () :none))))
(defun chosen-source (e)			;of an IMG: its own, or the first in SRCSET that's named for a plain screen
  (let ((s (attribute e "src")) (set (attribute e "srcset")))
    (cond ((and s (string/= s "")) s) ((and set (string/= set "")) (let* ((s (string-left-trim '(#\Space #\Newline #\Tab) set)) (p (position-if #'(lambda (c) (find c '(#\Space #\Newline #\Tab))) s))) (string-right-trim "," (subseq s 0 p)))) (t nil))))
(defun picture-named (l a)			;at a whole address: a PICTURE or NIL. One that isn't there yet is asked for
  (if (or (null a) (not (may-ask-p l a))) nil
    (let ((p (gethash a (living-pictures l)))) (cond ((null p) (pushnew a (living-wanted l) :test #'equal) nil) ((web-paint::picture-p p) p) (t nil)))))
(defun picture-for (l x)
  (if (and (not (stringp x)) (eq (element-space x) :svg)) (return-from picture-for (let ((*drawing-at* #'(lambda (a) (let ((p (picture-named l (join (living-base l) a)))) (if (and p (picture-drawing p)) (drawing-tree p) nil))))) (drawing-in-page x (or (getf (living-more l) :drawings) (setf (getf (living-more l) :drawings) (make-hash-table :test #'equal)))))))
  (if (stringp x) (picture-named l (join (living-base l) x))
    (let ((a (case (element-tag x) (:img (chosen-source x)) (:input (attribute x "src")) (:object (attribute x "data")) (:video (attribute x "poster")) (t nil)))) (if (and a (string/= a "")) (picture-named l (join (living-base l) a)) nil))))

;;;; From octets to boxes
(defun put-text (e s) (append-node (make-text s) e))
(defun page-of-text (s) (let* ((d (read-html "<!doctype html><html><body><pre></pre>")) (p (first (select "pre" d)))) (put-text p s) d))
(defun page-of-picture (a) (let* ((d (read-html "<!doctype html><html><body style='margin:0;text-align:center;background:#222'><img>")) (i (first (select "img" d)))) (setf (attribute i "src") a) d))
(defun page-of-trouble (l) (let* ((d (read-html "<!doctype html><html><body style='font-family:sans-serif;margin:3em'><h2></h2><p></p>"))) (put-text (first (select "h2" d)) (kernel:tr "This page can't be shown")) (put-text (first (select "p" d)) (or (living-trouble l) "")) d))
(defun document-from (l f)
  (let ((type (found-type f)))
    (cond ((member type '("text/html" "application/xhtml+xml" "") :test #'string=) (read-html (found-octets f) :encoding (found-parameter f "charset")))
	  ((and (> (length type) 6) (string= (subseq type 0 6) "image/")) (setf (gethash (living-address l) (living-pictures l)) (as-picture f)) (page-of-picture (living-address l)))
	  ((or (and (> (length type) 5) (string= (subseq type 0 5) "text/")) (member type '("application/json" "text/javascript" "application/javascript" "application/xml") :test #'string=)) (page-of-text (text-of-found f)))
	  (t (setf (living-trouble l) (format nil (kernel:tr "It's of a kind that isn't known here: ~A" :format) type)) (page-of-trouble l)))))
(defun with-page (l f)				;what style, layout and paint ask for comes from here
  (let ((*join* #'(lambda (a) (join (living-base l) a))) (*find-font* #'(lambda (&rest what) (apply (living-finder l) what))) (web-paint::*font-at* #'(lambda (a axes ask) (font-named l a axes ask))) (*picture-size* #'(lambda (x) (block a-size-of (let ((p (if (and (not (stringp x)) (eq (element-space x) :svg)) (return-from a-size-of (size-in-page x)) (picture-for l x)))) (if p (picture-told p) (if (stringp x) nil (told-size x))))))) (*picture-of* #'(lambda (x) (picture-for l x)))) (funcall f)))
(defun told-size (e)				;what its WIDTH and HEIGHT say, until it's there
  (flet ((n (name) (let ((v (attribute e name))) (if v (parse-integer v :junk-allowed t) nil)))) (let ((w (n "width")) (h (n "height"))) (if (and w h (> w 0) (> h 0)) (values w h) nil))))
(defun style-page (l)
  (let ((d (living-document l)))
    (setf (living-styler l) (make-styler d (sheets-of d #'(lambda (a) (if (may-ask-p l a) (let ((f (gethash a (living-fetched l)))) (if (null f) (progn (setq f (get-now l a)) (setf (gethash a (living-fetched l)) f))) (if (and (found-p f) (< (found-status f) 400)) (text-of-found f) nil)) nil)) (living-base l) #'(lambda (b a) (or (join b a) ""))) :wide (living-wide l) :high (living-high l)))
    (style-document (living-styler l))))
(defun lay-page (l) (settle-fonts l) (let ((*instead* (instead-now l))) (setf (living-page l) (lay-out-page (living-document l) (living-wide l) (living-high l) (if *instead* nil (stamp-now l))))))
(defun stamp-now (l)				;what's been laid out already is good as long as this is the same. A new one now and then: fonts are kept by styles that may be gone
  (let ((s (getf (living-more l) :stamp)) (for (list (living-wide l) (living-high l) (living-finder l) (living-document l))))
    (if (and s (equal for (car s)) (< (cddr s) 300)) (cdr s) (cdr (setf (getf (living-more l) :stamp) (cons for (cons nil 0)))))))	;translating.lisp
(defun first-look (l)				;a function that shows the page once, if its sheets are late
  (let ((from (get-internal-real-time)) (done nil))
    #'(lambda ()
	(if (or done (not (functionp (living-teller l))) (null (living-more l)) (< (- (get-internal-real-time) from) (* *slow* internal-time-units-per-second))) nil
	  (let ((all (living-fetched l)) (some (make-hash-table :test #'equal)))	;a sheet that isn't there counts as empty for now
	    (setq done t) (maphash #'(lambda (a f) (setf (gethash a some) f)) all)
	    (dolist (e (select "link[rel~=stylesheet i][href]" (living-document l))) (let ((a (join (living-base l) (attribute e "href")))) (if (gethash a some) nil (setf (gethash a some) "Not yet"))))
	    (setf (living-fetched l) some) (unwind-protect (progn (with-page l #'(lambda () (style-page l))) (show-now l)) (setf (living-fetched l) all)))))))
(defun load-page (l)
  "Gets what's at L's address and reads it; then its sheets. Pictures come later."
  (let* ((f (get-now l (living-address l) t)))
    (setf (living-fetched l) (make-hash-table :test #'equal))
    (if (found-p f) (setf (living-address l) (found-address f) (living-trouble l) nil) (setf (living-trouble l) f))
    (if (and (found-p f) (member (found-type f) '("text/html" "") :test #'string=) (scripts-for-p (living-address l))) (progn (begin-scripts l f) (return-from load-page l)))
    (setf (living-base l) (living-address l) (living-document l) (if (found-p f) (document-from l f) (page-of-trouble l)))
    (let* ((d (living-document l)) (b (first (select "base[href]" d))) (title (first (select "title" d))) (html (first (select "html" d))) (lang (if html (attribute html "lang") nil)))
      (if b (let ((a (join (living-address l) (attribute b "href")))) (if a (setf (living-base l) a))))
      (setf (getf (living-more l) :title) (if title (string-trim '(#\Space #\Newline) (substitute #\Space #\Newline (node-text title))) "") (living-title l) (getf (living-more l) :title) (getf (living-more l) :japanese) (and lang (>= (length lang) 2) (string-equal (subseq lang 0 2) "ja")) (living-finder l) (page-font-finder :japanese (getf (living-more l) :japanese)))
      (get-many l (remove-if-not #'(lambda (a) (may-ask-p l a)) (mapcar #'(lambda (e) (join (living-base l) (attribute e "href"))) (select "link[rel~=stylesheet i][href]" d))) #'(lambda (a f) (setf (gethash a (living-fetched l)) f)) :patience 10 :tick (first-look l))
      (with-page l #'(lambda () (style-page l))))
    l))
(defun page-view (l scale &optional rough)
  "A VIEW of the page as it's now, for a screen with SCALE dots to a pixel."
  (with-page l
    #'(lambda ()
	(lay-page l)
	(let ((p (living-page l)))
	  (multiple-value-bind (marks spots) (paint-page p) (view-of l marks spots scale rough))))))
(defun view-of (l marks spots scale &optional rough)	;ROUGH: the size is being changed, so pictures only have to be quick; :ROUGH in MORE says that a better view is still to come. what was made at that size for the last one is used again
  (let* ((p (living-page l)) (v (make-view :marks marks :spots spots :scale (float scale 1.0) :wide (round (* scale (dots (page-wide p)))) :high (round (* scale (dots (page-high p))))))) (if (and (living-scaled l) (= (car (living-scaled l)) scale)) (setf (web-paint::view-older v) (cdr (living-scaled l))))
    (let ((web-paint::*rough* (and rough t))) (prepare-view v) (setf (web-paint::view-older v) nil)
      (if (eq web-paint::*rough* :was) (setf (getf (living-more l) :rough) t) (setf (getf (living-more l) :rough) nil (living-scaled l) (cons scale (view-scaled v)))))	;what's rough isn't kept
    v))

;;;; What can be pointed at
(defun spot-at (view x y &optional (top 0))	;X, Y: in dots of the window; TOP: how far the page is scrolled
  (let ((k (view-scale view))) (find-if #'(lambda (s) (and (spot-element s) (let ((x (/ x k)) (y (/ (if (spot-fixed s) y (+ y top)) k))) (and (<= (spot-left s) x) (< x (spot-right s)) (<= (spot-top s) y) (< y (spot-bottom s)))))) (view-spots view))))
(defun place-named (view name)			;how far down it is, in dots, or NIL
  (let ((s (or (find-if #'(lambda (s) (and (spot-name s) (string= (spot-name s) name))) (view-spots view) :from-end t)))) (cond (s (dot (* (view-scale view) (spot-top s)))) ((or (string= name "") (string-equal name "top")) 0) (t nil))))
(defun link-address (base spot) (join base (attribute (spot-element spot) "href")))

;;;; Its process
;;; It's told (:SIZE wide high scale), :HALT (fetch nothing more, but stay) and :STOP (it's over). It tells (:VIEW view living), and (:SAYING text) while there's something to wait for, NIL when there isn't
(defun tell-page (l message) (kernel:send-message (living-box l) message))
(defun hear (l m)
  (let ((l2 (getf (living-more l) :early))) (if (and l2 (or (member m '(:stop :halt)) (and (consp m) (eq (car m) :size)))) (tell-page l2 m)))
  (cond ((and (consp m) (eq (car m) :words)) (if (apply #'words-came l (cdr m)) (if (getf (living-more l) :realm) (dirty l :places) (setf (getf (living-more l) :words) t))))	;translations
	((and (consp m) (eq (car m) :translate)) (setf (getf (living-more l) :way) (second m)) (if (getf (living-more l) :realm) (dirty l :places) (setf (getf (living-more l) :words) t)))
	((and (consp m) (eq (car m) :got)) (came-back l (second m) (third m))) ((and (consp m) (eq (car m) :socket)) (later l #'(lambda () (apply (second m) (cddr m)))))
	((and (consp m) (member (car m) '(:pointer :keys :left :scrolled :step :aim :run))) (hear-later l m))
	(t (hear-now l m) (if (and (consp m) (eq (car m) :size)) (hear-later l m)))))
(defun hear-later (l m)				;for a page whose scripts run: it's told when its turn comes. Of many moves of the mouse, one after another, the last will do
  (if (getf (living-more l) :realm)
    (let ((all (getf (living-more l) :heard))) (setf (getf (living-more l) :heard) (if (and all (or (and (eq (car m) :pointer) (eq (second m) :move) (eq (car (car all)) :pointer) (eq (second (car all)) :move)) (and (member (car m) '(:scrolled :size)) (eq (car m) (car (car all)))))) (cons m (cdr all)) (cons m all))))))
(defun hear-now (l m) (cond ((eq m :stop) (setf (living-teller l) :stopped)) ((eq m :halt) (setf (living-halted l) t)) ((and (consp m) (eq (car m) :reading)) (setf (getf (living-more l) :y) (second m))) ((and (consp m) (eq (car m) :size)) (setf (living-wide l) (second m) (living-high l) (third m)) (setf (getf (living-more l) :scale) (fourth m) (getf (living-more l) :new) t))))
(defun say (l what)				;what's being waited for isn't said twice
  (if (eq (car what) :saying) (if (equal (second what) (getf (living-more l) :last-said 0)) (return-from say nil) (setf (getf (living-more l) :last-said) (second what))))
  (if (functionp (living-teller l)) (funcall (living-teller l) what)))
(defvar *when-wrong* nil)			;a function of an error that ended a page's process: for looking into it
(defun open-page (address wide high scale teller &key (mode :usual) from how window)
  "Begins a page's process. TELLER: a function that's called by it, with what's new. Gives the LIVING page, whose box TELL-PAGE sends to. MODE, FROM: as FETCH has them. HOW: what a form sends, a plist. WINDOW: whose page it is; what's kept for a session is kept for that."
  (let ((l (make-living :address address :wide wide :high high :box (kernel:make-mailbox "a page") :teller teller :mode mode :from from :how how :more (list :scale scale :window window))))
    (kernel:process-run-function "Page" #'(lambda () (block living (handler-bind ((error #'(lambda (c) (if *when-wrong* (funcall *when-wrong* c)) (say l (list :saying (format nil (kernel:tr "Something went wrong: ~A" :format) c))) (return-from living nil)))) (live l))))) l))
(defun as-changed (l v)				;V, that says how it differs from the view that was told of last
  (let ((old (getf (living-more l) :shown-last)))
    (if old (setf (web-paint::view-since v) old (web-paint::view-changed v) (web-paint::changed-places old v) (web-paint::view-since old) nil))
    (setf (getf (living-more l) :shown-last) v)))
(defun show-now (l &optional rough) (if (functionp (living-teller l)) (let ((v (page-view l (getf (living-more l) :scale) rough))) (setf (living-title l) (title-as-shown l)) (say l (list :view (as-changed l v) l)) (ask-more l))))
(defun early-look (l d)			;D, the page as its text has it, is shown by a process of its own, till the scripts of L are so far that L can show itself. Pictures come and the size changes meanwhile, whatever the scripts are busy with
  (let ((l2 (make-living :address (living-address l) :base (living-base l) :document d :finder (living-finder l) :wide (living-wide l) :high (living-high l) :box (kernel:make-mailbox "a first look") :mode (living-mode l) :from (living-from l) :fetched (make-hash-table :test #'equal) :more (list :scale (getf (living-more l) :scale) :window (getf (living-more l) :window) :way :no :japanese (getf (living-more l) :japanese) :title (let ((e (first (select "title" d)))) (if e (string-trim '(#\Space #\Newline) (substitute #\Space #\Newline (node-text e))) ""))))) (had (list nil)))	;HAD: a list of the pictures that it has, always a finished one
    (setf (getf (living-more l) :early-pictures) had)
    (maphash #'(lambda (a f) (setf (gethash a (living-fetched l2)) f)) (living-fetched l))
    (dolist (e (select "link[rel~=stylesheet i][href]" d)) (let ((a (join (living-base l) (attribute e "href")))) (if (gethash a (living-fetched l2)) nil (setf (gethash a (living-fetched l2)) "Not yet"))))	;a sheet that's late counts as empty for now
    (setf (living-teller l2) #'(lambda (m) (if (and (eq (car m) :view) (eq (getf (living-more l) :early) l2)) (progn (setf (car had) (loop for a being the hash-keys of (living-pictures l2) using (hash-value p) if (and (stringp a) (or (web-paint::picture-p p) (kernel::face-p p))) collect (cons a p))) (setf (living-title l) (living-title l2)) (say l (list :view (second m) l :early))))) (getf (living-more l) :early) l2)
    (kernel:process-run-function "First look" #'(lambda () (block looking (handler-bind ((error #'(lambda (c) (declare (ignore c)) (return-from looking nil)))) (sleep 0.1) (if (over-p l2) nil (progn (with-page l2 #'(lambda () (style-page l2))) (live-on l2)))))))))
(defun over-p (l) (stopped-p l) (eq (living-teller l) :stopped))
(defun early-pictures (l)			;what the early look has fetched needn't be fetched again, nor vanish meanwhile
  (dolist (x (car (shiftf (getf (living-more l) :early-pictures) nil))) (if (gethash (car x) (living-pictures l)) nil (progn (setf (gethash (car x) (living-pictures l)) (cdr x)) (if (kernel::face-p (cdr x)) (dirty l :places))))))
(defun early-over (l) (let ((l2 (shiftf (getf (living-more l) :early) nil))) (if l2 (tell-page l2 :stop))))
(defun live (l)
  (say l (list :saying (format nil (kernel:tr "Fetching ~A" :format) (living-address l))))
  (load-page l)
  (stopped-p l) (if (eq (living-teller l) :stopped) (return-from live nil))
  (if (getf (living-more l) :realm) (live-with-scripts l) (live-on l)))
(defun live-on (l)				;a page that's there, and whose scripts don't run
  (setf (getf (living-more l) :new) nil) (show-now l)
  (loop
    (stopped-p l) (if (eq (living-teller l) :stopped) (return))	;all that's been said is heard first: of the many sizes that an edge has while it's dragged, only the last counts
    (cond
      ((getf (living-more l) :new) (setf (getf (living-more l) :new) nil) (with-page l #'(lambda () (style-page l))) (show-now l t))
      ((getf (living-more l) :words) (setf (getf (living-more l) :words) nil) (show-now l))
      ((living-halted l) (dolist (a (living-wanted l)) (setf (gethash a (living-pictures l)) :none)) (setf (living-wanted l) nil (living-halted l) nil))	;they aren't asked for again
      ((living-wanted l) (let ((n 0) (from (get-internal-real-time)) (all (length (living-wanted l))) (asked (reverse (shiftf (living-wanted l) nil))) (late nil))
	 (get-many l asked
	   #'(lambda (a f) (setf (gethash a (living-pictures l)) (if (stringp f) :none f) late t) (incf n) (say l (list :saying (format nil (kernel:tr "~D of ~D pictures" :format) n all))))
	   :patience 15 :make #'(lambda (f a) (funcall (as-needed l a) f))
	   :tick #'(lambda ()		;what's come is shown each second, and another size at once
		     (cond ((getf (living-more l) :new) (setf (getf (living-more l) :new) nil late nil) (with-page l #'(lambda () (style-page l))) (show-now l t) (setq from (get-internal-real-time)))
			   ((and (or late (getf (living-more l) :words)) (< n all) (> (- (get-internal-real-time) from) internal-time-units-per-second)) (setq late nil) (setf (getf (living-more l) :words) nil) (show-now l) (setq from (get-internal-real-time))))))
	 (if (living-halted l) (dolist (a asked) (if (gethash a (living-pictures l)) nil (setf (gethash a (living-pictures l)) :none))))
	 (setf (living-wanted l) (remove-if #'(lambda (a) (gethash a (living-pictures l))) (living-wanted l)))
	 (if (eq (living-teller l) :stopped) nil (show-now l))))
      (t (say l (list :saying (translating-said l)))
	 (multiple-value-bind (m there) (kernel:receive-message (living-box l) (if (getf (living-more l) :rough) 0.12 nil)) (if there (hear l m) (if (getf (living-more l) :rough) (show-now l))))))))	;the size stays as it is: now the good pictures

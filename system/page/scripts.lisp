;;; -*- Mode: Lisp; Package: WEB-PAGE -*-
;;; Pages whose scripts run: what the objects that scripts see (system/objects) ask of the world around them, and the turns in which such a page lives. Scripts, timers, what's fetched and what the reader does all take their turn in the page's one process; after each turn that changed something the page is styled, laid out and shown again.
;;; Written from HTML's event loops and Fetch's CORS protocol (WHATWG), and CSSOM View (W3C). A page's scripts reach nothing but what's here: no files, no Lisp, and of other sites only what they allow. Ours.
(in-package "WEB-PAGE")

(defvar *scripts* nil)				;whether pages' scripts run: T, NIL, or a function of an address. The browser's setting
(defvar *longest-turn* 10)			;seconds that a script may keep a page busy
(defvar *most-room* (* 1024 1024 1024))	;octets that the system's memory may grow by while a script runs
(defmacro note (l key) `(getf (living-more ,l) ,key))
(defun scripts-for-p (address) (if (functionp *scripts*) (funcall *scripts* address) *scripts*))
(defun realm-of (l) (note l :realm))
(defun parsed (a) (ignore-errors (parse-address a)))
(defun origin-of (a) (let ((x (parsed a))) (or (and x (address-origin x)) "null")))
(defun dirty (l how) (if (eq how :places) nil (setf (note l :style-old) t (note l :alone) nil)) (if (eq how :style) (setf (note l :sheets-old) t)) (setf (note l :old) t (note l :unseen) t))	;what's shown isn't right any more. HOW: :STYLE; :STATES, if the sheets are the same; or :PLACES, if only sizes and places may be others

;;;; Turns
(defun turn (l f)				;F, with the page's engine. A script that takes too long is ended, and so is all if the page is
  (let ((r (realm-of l)) (done nil))
    (setf (note l :room) nil (note l :greedy) nil) (new-time l)
    (catch 'turn (handler-bind ((error #'(lambda (c) (if *when-wrong* (funcall *when-wrong* c)) (say-line l "error" (format nil "The browser's own fault: ~A" c)) (setq done :wrong) (throw 'turn nil)))) (js:with-engine ((web-objects::realm-engine r)) (with-page l f))) (setq done t))	;a fault of ours ends the turn, not the page
    (if (and (not done) (functionp (living-teller l))) (say-line l "error" (if (note l :greedy) (kernel:tr "A script wanted too much memory, and was stopped") (kernel:tr "A script took too long, and was stopped"))))
    done))
(defun own-time () (or (kernel::process-time (kernel::current-process)) 0))	;how long this process has had a processor, in nanoseconds
(defun new-time (l) (let ((now (get-internal-real-time)) (long (* *longest-turn* internal-time-units-per-second))) (setf (note l :until) (+ now long) (note l :last) (+ now (* 3 long)) (note l :worked) (own-time))))
(defun time-over-p (l)				;when the clock says so: a machine that's busy with other things may have given it little time. But there's an end to that, too
  (let ((now (get-internal-real-time)) (left (- *longest-turn* (/ (- (own-time) (or (note l :worked) 0)) 1000000000))))
    (if (or (<= left 1/20) (> now (or (note l :last) 0))) t (progn (setf (note l :until) (+ now (floor (* left internal-time-units-per-second)))) nil))))
(defun check-turn (l)				;called now and then while a script runs
  (let ((now (get-internal-real-time)))
    (if (> now (or (note l :look) 0)) (progn (setf (note l :look) (+ now 50000)) (if (stopped-p l) (throw 'turn nil))
	  (let ((room (kernel::room-used))) (if (null (note l :room)) (setf (note l :room) room) (if (> (- room (note l :room)) *most-room*) (progn (setf (note l :greedy) t) (throw 'turn nil)))))))
    (if (and (> now (or (note l :until) (1+ now))) (time-over-p l))
      (if web-objects::*one-script* (progn (say-line l "error" (kernel:tr "A script took too long, and was stopped")) (new-time l) (throw 'web-objects::one-script nil))	;the rest of the page still comes
	(throw 'turn nil)))))
(defun later (l f) (let ((r (realm-of l))) (setf (web-objects::realm-tasks r) (append (web-objects::realm-tasks r) (list f)))))
(defun say-line (l kind text) (let ((all (note l :console))) (setf (note l :console) (cons (list kind text) (if (> (length all) 500) (subseq all 0 400) all)))) (say l (list :console kind text)))
(defun wait-for-answer (l message)		;tells the window something that it has to answer: an alert, a question. The reader's time doesn't count as the script's
  (let ((box (kernel:make-mailbox "an answer")) (from (get-internal-real-time)))
    (say l (append message (list box)))
    (loop (multiple-value-bind (m there) (kernel:receive-message box 0.1) (if there (progn (incf (note l :until) (- (get-internal-real-time) from)) (return m))) (if (stopped-p l) (throw 'turn nil))))))

;;;; Fetching beside all else: each in a process of its own, whose answer comes to the page's box
(defstruct (asked (:copier nil)) address work then (over nil))	;WORK: a function that's called there; what it gives, THEN is given here, as a task
(defun ask-beside (l address work then) (let ((x (make-asked :address address :work work :then then))) (setf (note l :queue) (append (note l :queue) (list x))) (next-asked l) x))
(defun next-asked (l)
  (loop
    (let ((x (if (< (note-number l :doing) *at-once*) (find-if #'(lambda (x) (< (count (machine-of (asked-address x)) (note l :machines) :test #'equal) *from-one*)) (note l :queue)) nil)) (box (living-box l)))
      (if (null x) (return))
      (setf (note l :queue) (remove x (note l :queue)) (note l :doing) (1+ (note-number l :doing))) (push (machine-of (asked-address x)) (note l :machines))
      (kernel:process-run-function "Fetch" #'(lambda () (let ((v "It was stopped")) (unwind-protect (setq v (handler-case (funcall (asked-work x) #'(lambda () (or (asked-over x) (eq (living-teller l) :stopped)))) (error (c) (princ-to-string c)))) (kernel:send-message box (list :got x v)))))))))
(defun note-number (l key) (or (getf (living-more l) key) 0))
(defun came-back (l x v)			;called by HEAR
  (decf (note l :doing)) (setf (note l :machines) (remove (machine-of (asked-address x)) (note l :machines) :test #'equal :count 1)) (next-asked l)
  (if (asked-over x) nil (later l #'(lambda () (funcall (asked-then x) v)))))
(defun get-beside (l a then &optional (make #'identity)) (ask-beside l a #'(lambda (stop) (funcall make (get-one l a stop 30 nil))) then))
(defun good-text (f) (if (and (found-p f) (< (found-status f) 400)) (text-of-found f) nil))
(defun known-text (l a)				;of a sheet or a script that was fetched, decoded once
  (let ((f (gethash a (living-fetched l)))) (if (and (consp f) (eq (car f) :text)) (cdr f) (let ((s (good-text f))) (if (found-p f) (setf (gethash a (living-fetched l)) (cons :text s))) s))))
(defun text-now (l a)				;while all waits
  (cond ((not (may-ask-p l a)) nil) (t (if (gethash a (living-fetched l)) nil (let ((from (get-internal-real-time))) (setf (gethash a (living-fetched l)) (get-now l a)) (if (stopped-p l) (throw 'turn nil)) (if (note l :until) (incf (note l :until) (- (get-internal-real-time) from))))) (known-text l a))))
(defun text-beside (l a then) (cond ((not (may-ask-p l a)) (later l #'(lambda () (funcall then nil)))) ((gethash a (living-fetched l)) (later l #'(lambda () (funcall then (known-text l a))))) (t (get-beside l a #'(lambda (f) (setf (gethash a (living-fetched l)) f) (funcall then (known-text l a)))))))

;;;; Pictures and sheets, and the elements that wait for them
(defun picture-source (l e) (let ((s (case (element-tag e) (:img (chosen-source e)) (t nil)))) (if (and s (string/= s "")) (join (living-base l) s) nil)))
(defun want-picture (l a)			;asks for it once
  (if (or (gethash a (living-pictures l)) (member a (note l :coming) :test #'equal)) nil
    (progn (push a (note l :coming))
	   (get-beside l a #'(lambda (p) (setf (note l :coming) (remove a (note l :coming) :test #'equal) (gethash a (living-pictures l)) (if (stringp p) :none p)) (dirty l :places) (if (member a (note l :fonts-asked) :test #'string=) (web-objects::fonts-look))
			       (let ((mine (remove a (note l :waiting) :key #'car :test-not #'equal))) (setf (note l :waiting) (remove a (note l :waiting) :key #'car :test #'equal)) (dolist (x mine) (picture-told l (cdr x) a))))
		       (as-needed l a)))))
(defun picture-told (l e a) (web-objects::fire e (if (eq (gethash a (living-pictures l)) :none) "error" "load")) (web-objects::one-came))
(defun picture-wanted (l e)
  (let ((a (picture-source l e)))
    (cond ((null a) nil) ((not (may-ask-p l a)) (later l #'(lambda () (web-objects::fire e "error"))))
	  (t (web-objects::more-to-come) (if (gethash a (living-pictures l)) (later l #'(lambda () (picture-told l e a))) (progn (setf (note l :waiting) (append (note l :waiting) (list (cons a e)))) (want-picture l a)))))))
(defun sheet-link-p (e) (and (eq (element-tag e) :link) (attribute e "href") (string/= (attribute e "href") "") (member "stylesheet" (web-objects::words-of (or (attribute e "rel") "")) :test #'string-equal) (not (attribute e "disabled"))))
(defun came (l e)
  (case (element-tag e)
    (:img (picture-wanted l e))
    (:style (dirty l :style) (web-objects::more-to-come) (later l #'(lambda () (web-objects::fire e "load") (web-objects::one-came))))
    (:link (if (sheet-link-p e)
	     (let ((a (join (living-base l) (attribute e "href"))))
	       (web-objects::more-to-come)
	       (text-beside l (or a "") #'(lambda (s) (setf (web-objects::in-card e :sheet) nil) (dirty l :style) (web-objects::fire e (if s "load" "error")) (web-objects::one-came))))
	     (dirty l :style)))
    (t nil)))
(defun sheet-for (l e text address fetch join)	;made once, as long as the text is the same. A script may have changed its rules
  (let ((text (if (web-objects::card-now e) (or (web-objects::in-card e :sheet-text) text) text)) (old (gethash e (note l :sheets))))
    (if (search ":hover" text) (setf (note l :hovers) t))
    (if (and old (or (eq (car old) text) (string= (car old) text))) (cdr old) (let ((s (web-style::load-sheet text address fetch join))) (setf (gethash e (note l :sheets)) (cons text s)) s))))
(defun styler-key (l) (let ((d (living-document l))) (list d (living-wide l) (living-high l) (web-style::quirky d))))
(defun current-styler (l)			;as in STYLE-PAGE, but nothing is waited for once the page is there
  (let ((step (read-step l)))
    (if (and (living-styler l) (not (note l :sheets-old)) (eql step (note l :sheets-step)) (equal (styler-key l) (car (note l :styler-of)))) (progn (web-style::as-new (living-styler l)) (return-from current-styler nil)))
    (setf (note l :sheets-step) step))
  (flet ((sheets (top) (sheets-of top #'(lambda (a) (cond ((or (null a) (not (may-ask-p l a))) nil) ((gethash a (living-fetched l)) (known-text l a)) (t (text-now l a)))) (living-base l) #'(lambda (b a) (or (join b a) "")) #'(lambda (e text a fetch join) (sheet-for l e text a fetch join)))))
    (let* ((d (living-document l)) (sheets (sheets d)) (old (living-styler l)) (key (styler-key l)))	;the same rules needn't be put in order again
      (setf (note l :sheets-old) nil)
      (if (and old (equal key (car (note l :styler-of))) (web-style::same-sheets sheets (cdr (note l :styler-of)))) (web-style::as-new old)
	(setf (living-styler l) (make-styler d sheets :wide (living-wide l) :high (living-high l) :sheets-in #'sheets) (note l :styler-of) (cons key sheets))))))
(defun style-living (l) (current-styler l) (setf (note l :alone) nil) (incf (getf (living-more l) :styles 0)) (style-document (living-styler l)))
(defun style-for-script (l e)			;the style of one element, for a script that asks
  (if (and (not (style-old-p l)) (every #'(lambda (x) (= (cdr x) web-style::+own+)) (note l :restyle))) (progn (fresh-style l) (element-style e))
    (let ((known (if (eql (car (note l :alone)) (read-step l)) (cdr (note l :alone)) nil)))
      (if known nil (progn (current-styler l) (setq known (make-hash-table :test #'eq)) (setf (note l :alone) (cons (read-step l) known))))
      (multiple-value-bind (s told) (web-style::style-alone (living-styler l) e known) (if told s (progn (fresh-style l) (element-style e)))))))

;;;; Places
(defun page-changed (l what n name old new)	;a script changed something: what may have another style because of that is noted, and styled when somebody asks. OBJECTS' CHANGED says what the rest are
  (let ((styler (living-styler l)))
    (if (and (element-p n) (not (and name (web-style::only-styles-p name) (let ((s (element-style n))) (or (null s) (not (or (style-before s) (style-after s)))))))) (web-layout:forget-box n))
    (flet ((again (e how) (cond ((or (not (element-p e)) (/= 0 (logand how web-style::+any+))) (dirty l :states)) ((equal (car (note l :restyle)) (cons e how)) nil) (t (push (cons e how) (note l :restyle)))) (setf (note l :unseen) t (note l :alone) nil))
	   (all-old () (setf (note l :old) t (note l :unseen) t)))
      (cond ((null what) (dirty l :style))
	    ((or (null styler) (style-old-p l) (web-style::styler-inner styler) (nthcdr 200 (note l :restyle))) (dirty l :states))
	    ((eq what :attribute)
	     (let ((how (if name (web-style::effect styler name old new) (web-style::other-effect styler))) (s (element-style n)))
	       (if (or (null name) (not (web-style::only-styles-p name)) (and s (or (style-before s) (style-after s)))) (all-old))	;the layout itself may ask for it, as attr() does
	       (if (= how 0) nil (again n how))))
	    ((eq what :tree) (all-old) (again n (web-style::tree-effect styler)))
	    (t (all-old) (if (element-p (node-parent n)) (again (node-parent n) (logior web-style::+around+ web-style::+own+))))))))
(defun style-old-p (l) (or (note l :style-old) (null (living-styler l)) (not (eql (note l :styled) (read-step l)))))
(defun fresh-style (l)
  (if (style-old-p l)
    (progn (setf (note l :style-old) nil (note l :old) t (note l :restyle) nil (note l :styled) (read-step l)) (style-living l))
    (if (note l :restyle)
      (case (web-style::style-again (living-styler l) (reverse (shiftf (note l :restyle) nil))) ((nil) nil) (:all (setf (note l :style-old) t) (fresh-style l)) (t (incf (getf (living-more l) :styles 0)) (setf (note l :old) t))))))
(defun read-step (l) (getf (web-objects::realm-more (realm-of l)) :read-steps 0))
(defun fresh (l)				;the page laid out as it is now
  (fresh-style l)
  (if (or (note l :old) (null (living-page l)))
    (progn (setf (note l :old) nil (note l :places) nil (note l :hits) nil) (lay-page l)
	   (let ((s (note l :scrolled))) (if s (maphash #'(lambda (e v) (let ((b (box-of l e))) (if b (setf (box-scroll-x b) (min (car v) (max 0 (- (box-scroll-wide b) (box-wide b)))) (box-scroll-y b) (min (cdr v) (max 0 (- (box-scroll-high b) (box-high b)))))))) s)))))
  (living-page l))
(defun px (u) (/ u 64))				;units to pixels, exactly
(defun find-places (page)			;where each element is: ((x y wide high box fixed) ...), in units from the page's corner
  (let ((h (make-hash-table :test #'eq)))
    (labels ((put (e l) (push l (gethash e h)))
	     (walk (b x y fixed)
	       (multiple-value-bind (dx dy) (web-paint::moved-by b)
		 (let* ((x (+ x dx)) (y (+ y dy)) (fixed (or fixed (eq (style-value (box-style b) "position") :fixed))) (table (box-table b)) (ix (- x (box-scroll-x b))) (iy (- y (box-scroll-y b))))
		   (if (and (box-element b) (null (box-part b))) (put (box-element b) (list x (if table (+ y (car table)) y) (box-wide b) (if table (cdr table) (box-high b)) b fixed)))
		   (dolist (line (box-lines b)) (dolist (p (line-pieces line)) (if (and (eq (piece-kind p) :span) (piece-element p)) (put (piece-element p) (list (+ ix (piece-x p)) (+ iy (piece-y p)) (piece-wide p) (piece-high p) nil fixed)))))
		   (web-paint::map-inside #'(lambda (c i) (declare (ignore i)) (walk c (+ ix (box-x c) (box-shift-x c)) (+ iy (box-y c) (box-shift-y c)) fixed)) b)))))
      (if (page-root page) (walk (page-root page) 0 0 nil)) (maphash #'(lambda (e l) (setf (gethash e h) (reverse l))) h) h)))
(defun places (l e) (fresh l) (gethash e (or (note l :places) (setf (note l :places) (find-places (living-page l))))))
(defun box-of (l e) (let ((p (find-if #'fifth (gethash e (or (note l :places) (setf (note l :places) (find-places (living-page l)))))))) (and p (fifth p))))
(defun scroll-x (l) (note-number l :x)) (defun scroll-y (l) (note-number l :y))
(defun place-in-view (l p) (destructuring-bind (x y w h b fixed) p (declare (ignore b)) (list (- (px x) (if fixed 0 (scroll-x l))) (- (px y) (if fixed 0 (scroll-y l))) (px w) (px h))))
(defun boxes-in-view (l e) (mapcar #'(lambda (p) (place-in-view l p)) (places l e)))
(defun whole-page-p (l e) (let ((top (root-element (living-document l)))) (or (eq e top) (and (eq (element-tag e) :body) (eq (document-mode (living-document l)) :quirks)))))
(defun border-of (b side) (floor (style-value (box-style b) side)))
(defun view-box (l e)				;CSSOM View's client and scroll sizes
  (fresh l)
  (if (whole-page-p l e) (let ((p (living-page l))) (list 0 0 (living-wide l) (living-high l) (scroll-x l) (scroll-y l) (px (page-wide p)) (px (page-high p))))
    (let ((b (box-of l e)))
      (if (null b) nil
	(let* ((bl (border-of b "border-left-width")) (bt (border-of b "border-top-width")) (w (- (px (box-wide b)) bl (border-of b "border-right-width"))) (h (- (px (box-high b)) bt (border-of b "border-bottom-width"))))
	  (list bl bt w h (px (box-scroll-x b)) (px (box-scroll-y b)) (max w (- (px (box-scroll-wide b)) bl)) (max h (- (px (box-scroll-high b)) bt))))))))
(defun content-size (l e) (fresh l) (let ((b (box-of l e))) (if b (list (px (- (box-wide b) (web-layout::box-left b) (web-layout::box-right b))) (px (- (box-high b) (web-layout::box-top b) (web-layout::box-bottom b)))) nil)))
(defun offset-box (l e)				;left, top, wide, high, and the element that they're from
  (let ((all (places l e)))
    (if (null all) nil
      (let* ((p (car all)) (x (reduce #'min (mapcar #'first all))) (y (reduce #'min (mapcar #'second all))) (w (- (reduce #'max (mapcar #'(lambda (p) (+ (first p) (third p))) all)) x)) (h (- (reduce #'max (mapcar #'(lambda (p) (+ (second p) (fourth p))) all)) y)) (s (element-style e))
	     (body (eq (element-tag e) :body)) (from (if (or body (null (parent-element e)) (and s (eq (style-value s "position") :fixed))) nil
						       (do ((a (parent-element e) (parent-element a))) ((null a) nil) (let ((s2 (element-style a))) (if (or (eq (element-tag a) :body) (and s2 (not (eq (style-value s2 "position") :static))) (and (member (element-tag a) '(:td :th :table)) s (eq (style-value s "position") :static))) (return a)))))))
	(if from (let* ((q (first (gethash from (note l :places)))) (b (and q (fifth q)))) (if (and q (not (and (eq (element-tag from) :body) (eq (style-value (element-style from) "position") :static)))) (setq x (- x (first q) (if b (* 64 (border-of b "border-left-width")) 0)) y (- y (second q) (if b (* 64 (border-of b "border-top-width")) 0))))))
	(list (if body 0 (round (px x))) (if body 0 (round (px y))) (round (px w)) (round (px h)) from (if (sixth p) :fixed nil))))))
(defun element-at (l x y)			;what's seen there, in pixels of the window
  (fresh l) (if (note l :hits) nil (setf (note l :hits) (let ((web-paint::*want-hits* t)) (nth-value 2 (paint-page (living-page l))))))
  (if (or (< x 0) (< y 0) (>= x (living-wide l)) (>= y (living-high l))) nil
    (or (dolist (h (note l :hits) nil) (destructuring-bind (e a b c d fixed) h (let ((x (if fixed x (+ x (scroll-x l)))) (y (if fixed y (+ y (scroll-y l))))) (if (and (<= a x) (< x c) (<= b y) (< y d) (let ((s (element-style e))) (or (null s) (not (eq (style-value s "pointer-events") :none))))) (return e))))) (root-element (living-document l)))))
(defun range-boxes (l from i to j)		;the lines of text and the boxes between, as whole pieces
  (declare (ignorable i j)) (fresh l)
  (let ((out nil) (top (if (eq from to) (if (element-p from) from (parent-element from)) (do ((a from (node-parent a))) ((or (null a) (within-p to a)) a)))))
    (if (and top (element-p top)) (dolist (p (places l top)) (push (place-in-view l p) out))) (nreverse out)))
(defun within-p (n top) (do ((n n (node-parent n))) ((null n) nil) (if (eq n top) (return t))))

;;;; Scrolling
(defun scroll-page (l x y)
  (fresh l)
  (let* ((p (living-page l)) (nx (max 0 (min (or x (scroll-x l)) (- (ceiling (px (page-wide p))) (living-wide l))))) (ny (max 0 (min (or y (scroll-y l)) (- (ceiling (px (page-high p))) (living-high l))))))
    (if (and (= nx (scroll-x l)) (= ny (scroll-y l))) nil (progn (setf (note l :x) nx (note l :y) ny) (say l (list :scroll nx ny)) (tell-scrolled l (living-document l) t)))))
(defun tell-scrolled (l x bubbles) (if (member x (note l :told-scrolls)) nil (progn (push x (note l :told-scrolls)) (later l #'(lambda () (setf (note l :told-scrolls) (remove x (note l :told-scrolls))) (web-objects::fire x "scroll" :bubbles bubbles))))))
(defun scroll-element (l e x y)
  (if (whole-page-p l e) (scroll-page l x y)
    (progn (fresh l)
      (let ((b (box-of l e)))
	(if (and b (web-paint::clips-p (box-style b)))
	  (let ((nx (max 0 (min (if x (web-layout::units x) (box-scroll-x b)) (- (box-scroll-wide b) (box-wide b))))) (ny (max 0 (min (if y (web-layout::units y) (box-scroll-y b)) (- (box-scroll-high b) (box-high b))))))
	    (if (and (= nx (box-scroll-x b)) (= ny (box-scroll-y b))) nil
	      (progn (setf (box-scroll-x b) nx (box-scroll-y b) ny) (setf (gethash e (or (note l :scrolled) (setf (note l :scrolled) (make-hash-table :test #'eq)))) (cons nx ny)) (setf (note l :places) nil (note l :hits) nil (note l :unseen) t) (tell-scrolled l e nil)))))))))
(defun scroll-to-element (l e) (let ((b (first (boxes-in-view l e)))) (if b (scroll-page l (if (<= 0 (first b) (- (living-wide l) 1)) nil (floor (+ (first b) (scroll-x l)))) (floor (+ (second b) (scroll-y l)))))))

;;;; What a script asks for from outside: Fetch's rules for other sites
(defvar *plain-headers* '("accept" "accept-language" "content-language" "content-type" "range"))
(defvar *shown-headers* '("cache-control" "content-language" "content-length" "content-type" "expires" "last-modified" "pragma"))
(defun plain-header-p (h) (and (member (car h) *plain-headers* :test #'string-equal) (<= (length (cdr h)) 128) (or (not (string-equal (car h) "content-type")) (let ((v (cdr h))) (member (string-trim " " (subseq v 0 (position #\; v))) '("application/x-www-form-urlencoded" "multipart/form-data" "text/plain") :test #'string-equal)))))
(defun words-in (s) (let ((l nil) (from 0)) (loop (let ((e (position #\, s :start from))) (push (string-trim '(#\Space #\Tab) (subseq s from e)) l) (if e (setq from (1+ e)) (return (nreverse l)))))))
(defun header-in (f name) (cdr (assoc name (found-headers f) :test #'string-equal)))
(defun allowed-p (f origin with) (let ((a (header-in f "Access-Control-Allow-Origin"))) (and a (if with (and (string= a origin) (string= (or (header-in f "Access-Control-Allow-Credentials") "") "true")) (or (string= a "*") (string= a origin))))))
(defun script-fetch (l plist stop)		;in a process of its own: a plist for the script, or a text, why not
  (let* ((url (getf plist :url)) (a (parsed url)) (page (living-address l)) (origin (origin-of page)) (method (getf plist :method)) (headers (getf plist :headers)) (body (getf plist :body)) (mode (or (getf plist :mode) "cors")) (credentials (or (getf plist :credentials) "same-origin")) (how (or (getf plist :redirect) "follow"))
	 (same (and a (string/= origin "null") (string= (origin-of url) origin))) (data (and a (string= (address-scheme a) "data"))) (cors (string= mode "cors")) (with (or (string= credentials "include") (and same (string= credentials "same-origin")))))
    (flet ((go-get (method headers body cookies) (let ((web-net::*no-cookies* (not cookies))) (fetch url :stop stop :patience 60 :page page :method method :headers headers :body body :follow (string= how "follow")
												   :mode (let ((c (getf plist :cache))) (cond ((equal c "no-store") :no-store) ((equal c "reload") :reload) ((equal c "no-cache") :ask) ((member c '("force-cache" "only-if-cached") :test #'equal) :any) (t :usual)))))))
      (cond ((null a) "That isn't an address") ((not (or data (member (address-scheme a) '("http" "https") :test #'string=))) "Addresses of that kind can't be fetched by a script")
	    ((and (string= (scheme-of page) "https") (string= (address-scheme a) "http")) "A page that came by TLS can't fetch without it")
	    ((and (not same) (not data) (string= mode "same-origin")) "It's at another site")
	    (t
	      (if (and cors (not same) (not data) (or (not (member method '("GET" "HEAD" "POST") :test #'string=)) (notevery #'plain-header-p headers)))	;asked beforehand
		(let* ((names (mapcar #'(lambda (h) (string-downcase (car h))) (remove-if #'plain-header-p headers)))
		       (f (go-get "OPTIONS" (append (list (cons "Origin" origin) (cons "Access-Control-Request-Method" method)) (if names (list (cons "Access-Control-Request-Headers" (format nil "~{~A~^,~}" (sort names #'string<)))) nil)) nil nil)) (may (words-in (or (header-in f "Access-Control-Allow-Methods") ""))) (may-send (words-in (or (header-in f "Access-Control-Allow-Headers") ""))))
		  (if (not (and (<= 200 (found-status f) 299) (allowed-p f origin with) (or (member method '("GET" "HEAD" "POST") :test #'string=) (member method may :test #'string=) (and (not with) (member "*" may :test #'string=))) (every #'(lambda (n) (or (member n may-send :test #'string-equal) (and (not with) (string/= n "authorization") (member "*" may-send :test #'string=)))) names)))
		    (return-from script-fetch "The other site doesn't allow it"))))
	      (let* ((f (go-get method (if (or (not same) (not (member method '("GET" "HEAD") :test #'string=))) (append headers (list (cons "Origin" origin))) headers) body with)) (there (origin-of (found-address f))) (other (not (or data (string= there origin)))) (open (or (not other) (and cors (allowed-p f origin with)))) (turned (and (string/= how "follow") (member (found-status f) '(301 302 303 307 308)))))
		(cond ((and turned (string= how "error")) "It sends one on")
		      (turned (list :status 0 :text "" :headers nil :body nil :url url :type "opaqueredirect"))
		      ((and other (string= mode "no-cors")) (list :status 0 :text "" :headers nil :body nil :url "" :type "opaque")) ((not open) "The other site doesn't allow it")
		      (t (let ((shown (if other (append *shown-headers* (words-in (or (header-in f "Access-Control-Expose-Headers") ""))) nil)))
			   (list :status (found-status f) :text (status-words (found-status f)) :body (if (string= method "HEAD") (make-array 0 :element-type '(unsigned-byte 8)) (found-octets f)) :url (found-address f) :type (if other "cors" "basic")
				 :headers (or (remove-if #'(lambda (h) (or (member (car h) '("set-cookie" "set-cookie2") :test #'string-equal) (and other (not (member (car h) shown :test #'string-equal)) (not (and (not with) (member "*" shown :test #'string=)))))) (found-headers f)) (list (cons "content-type" (found-type f))))))))))))))
(defun status-words (n) (or (cdr (assoc n '((200 . "OK") (201 . "Created") (202 . "Accepted") (204 . "No Content") (206 . "Partial Content") (301 . "Moved Permanently") (302 . "Found") (304 . "Not Modified") (400 . "Bad Request") (401 . "Unauthorized") (403 . "Forbidden") (404 . "Not Found") (405 . "Method Not Allowed") (409 . "Conflict") (410 . "Gone") (429 . "Too Many Requests") (500 . "Internal Server Error") (502 . "Bad Gateway") (503 . "Service Unavailable")))) ""))

;;;; What a site keeps: localStorage in a store, sessionStorage as long as the window's there
(defvar *site-store* nil) (defvar *sessions* nil)	;the second: ((window . origin) . list) ..
(defun site-store () (or *site-store* (kernel::with-lock (web-net::*net-lock*) (or *site-store* (setq *site-store* (funcall *open-store* "storage" 200000000))))))
(defun kept-of (l kind)
  (let ((o (origin-of (living-address l))))
    (if (eq kind :local) (let ((v (handler-case (web-store:store-get (site-store) o) (error () nil))) (out nil)) (if v (let ((f (web-store::unpack-fields (map 'string #'code-char v)))) (loop (if (null f) (return)) (push (cons (pop f) (pop f)) out)))) (nreverse out))
      (copy-alist (cdr (assoc (cons (note l :window) o) *sessions* :test #'equal))))))
(defun keep-of (l kind list)
  (let ((o (origin-of (living-address l))))
    (if (eq kind :local) (setf (note l :keep) list)
      (let* ((k (cons (note l :window) o)) (x (assoc k *sessions* :test #'equal))) (if x (setf (cdr x) (copy-alist list)) (push (cons k (copy-alist list)) *sessions*))))))
(defun write-kept (l) (let ((v (getf (living-more l) :keep :none))) (if (eq v :none) nil (progn (remf (living-more l) :keep) (handler-case (web-store:store-put (site-store) (origin-of (living-address l)) (map '(simple-array (unsigned-byte 8) (*)) #'char-code (web-store::pack-fields (loop for (a . b) in v append (list a b))))) (error () nil))))))

;;;; The host: every function by which a page's scripts reach outside
(defun host-of (l)
  (let ((began (get-internal-real-time)))
   (append (if (random-octets 1) (list :random #'random-octets) nil)
    (macrolet ((all (&rest l) `(list ,@(loop for (k args . body) in l append `(,k #'(lambda ,args ,@body))))))
      (all
	(:now () (/ (- (get-internal-real-time) began) 1d3)) (:wall-clock () (let ((n (* 1000 (- (get-universal-time) 2208988800)))) n)) (:user-agent () "Mozilla/5.0") (:language () "en")
	(:address () (living-address l)) (:address-is (a replace) (setf (living-address l) a) (say l (list :address a replace))) (:go (a replace) (say l (list :go a replace))) (:go-back (n) (say l (list :back n))) (:open-window (a) (if (note l :by-hand) (say l (list :go a nil))) nil)
	(:follow (e a target) (declare (ignore e target)) (cond ((null a) nil) ((eql 0 (search "javascript:" a)) (web-objects::go-to-address a nil)) ((string= (web-objects::address-only a) (web-objects::address-only (living-address l))) (web-objects::go-to-address a nil) (aim-window l)) (t (say l (list :go a nil)))))
	(:send-form (address method pairs type target) (declare (ignore target))
	  (let ((plain (web-objects::address-only address)) (pairs (loop for (a . b) in pairs if (stringp b) collect (cons a b))))
	    (if (eq method :get) (say l (list :go (concatenate 'string (subseq plain 0 (position #\? plain)) "?" (query-text pairs)) nil))
	      (say l (list :go address nil (list :method "POST" :headers (list (cons "Content-Type" "application/x-www-form-urlencoded")) :body (map '(simple-array (unsigned-byte 8) (*)) #'char-code (query-text pairs)) :asked type))))))
	(:cookies () (or (web-net::script-cookies (living-address l)) "")) (:set-cookie (v) (web-net::set-script-cookie (living-address l) v)) (:referrer () (let ((from (living-from l))) (if from (if (string= (origin-of from) (origin-of (living-address l))) (web-objects::address-only from) (concatenate 'string (origin-of from) "/")) ""))) (:hidden () nil)
	(:script-begins () (new-time l))
	(:look () (setf (note l :unseen) t)) (:size () (list (living-wide l) (living-high l) (note l :scale))) (:media (q) (let ((web-style::*view-wide* (float (living-wide l) 1.0)) (web-style::*view-high* (float (living-high l) 1.0))) (media-holds (web-style::read-media (web-style::trimmed (parse-values q))))))
	(:style (e) (style-for-script l e)) (:boxes (e) (boxes-in-view l e)) (:view-box (e) (view-box l e)) (:content-size (e) (content-size l e)) (:offset-box (e) (offset-box l e)) (:range-boxes (a i b j) (range-boxes l a i b j)) (:element-at (x y) (element-at l x y))
	(:scroll (x y) (scroll-page l x y)) (:scroll-x () (scroll-x l)) (:scroll-y () (scroll-y l)) (:scroll-element (e x y) (scroll-element l e x y)) (:scroll-into-view (e) (scroll-to-element l e))
	(:picture-size (e) (let ((p (gethash (picture-source l e) (living-pictures l)))) (if (web-paint::picture-p p) (list (picture-wide p) (picture-high p)) nil))) (:picture-done (e) (and (gethash (picture-source l e) (living-pictures l)) t)) (:picture-wanted (e) (picture-wanted l e))
	(:page-fonts () (current-styler l) (reverse (web-style:styler-fonts (living-styler l)))) (:font-state (w) (font-state-now l w nil)) (:font-load (w) (font-state-now l w t)) (:font-octets (v) (font-of-octets l v)) (:fonts-added (all) (setf (note l :own-fonts) all) (dirty l :places))
	(:fonts-busy () (fresh l) (or (getf (living-more l) :fonts-open) (style-old-p l)))
	(:focus (e) (declare (ignore e)) (dirty l :states)) (:came (e) (came l e)) (:left (e) (declare (ignore e)) (dirty l :style)) (:changed (&optional what n name old new) (page-changed l what n name old new))
	(:sheet-changed (e) (declare (ignore e)) (dirty l :style)) (:sheet-source (e) (let ((a (join (living-base l) (or (attribute e "href") "")))) (if (and a (string= (origin-of a) (origin-of (living-address l)))) (known-text l a) nil)))
	(:load (a then) (text-beside l a then)) (:load-now (a) (text-now l a)) (:ask (plist then) (let ((x (ask-beside l (getf plist :url) #'(lambda (stop) (script-fetch l plist stop)) then))) #'(lambda () (setf (asked-over x) t))))
	(:socket (url protocols then)		;a function that sends to it
	  (let* ((address (web-net:socket-address url)) (box (kernel:make-mailbox "socket")) (page (living-address l)) (mine (living-box l)) (tell #'(lambda (&rest what) (kernel:send-message mine (list* :socket then what)))))
	    (if (or (null address) (not (may-ask-p l address)) (and (string= (scheme-of page) "https") (string= (scheme-of address) "http"))) (later l #'(lambda () (funcall then :closed 1006 "" nil "It isn't allowed from this page")))
	      (kernel:process-run-function "Socket" #'(lambda () (web-net:run-socket address :origin (origin-of page) :protocols protocols :box box :tell tell :stop #'(lambda () (eq (living-teller l) :stopped)) :random #'random-octets :page page))))
	    #'(lambda (&rest m) (kernel:send-message box m))))
	(:console (kind text) (say-line l kind text)) (:alert (s) (wait-for-answer l (list :alert s)) nil) (:confirm (s) (wait-for-answer l (list :confirm s))) (:prompt (s default) (wait-for-answer l (list :prompt s default)))
	(:kept (kind) (kept-of l kind)) (:keep (kind list) (keep-of l kind list)))))))
(defun random-octets (n)			;from the system's own source, that nobody can guess; NIL if there's none, and then pages have no CRYPTO. RANDOM won't do for that
  (handler-case (with-open-file (s "/dev/urandom" :element-type '(unsigned-byte 8)) (let ((v (make-array n :element-type '(unsigned-byte 8)))) (if (= (read-sequence v s) n) v nil))) (error () nil)))
(defun aim-window (l) (let ((e (document-aim (living-document l)))) (if e (scroll-to-element l e) (if (member (subseq (living-address l) (or (position #\# (living-address l)) 0)) '("#" "#top") :test #'string-equal) (scroll-page l 0 0)))))
(defun state-now (l)				;how an element is, for style and layout
  (let ((r (realm-of l)))
    #'(lambda (e what)
	(case what (:checked (web-objects::checked-p e)) (:chosen (let ((s (web-objects::nearest e :select))) (if s (and (member e (web-objects::chosen s)) t) (web-objects::selected-now-p e)))) (:value (web-objects::value-of e))
	  (:hover (member e (note l :over))) (:active (member e (note l :down-path))) (:focus (eq e (getf (web-objects::realm-more r) :focus))) (t nil)))))

;;;; What the reader does
(defun mouse-init (l x y button buttons mods clicks) (list :clientx x :clienty y :screenx x :screeny y :button button :buttons buttons :detail clicks :view (web-objects::realm-window (realm-of l)) :ctrlkey (and (member :control mods) t) :shiftkey (and (member :shift mods) t) :altkey (and (member :meta mods) t) :metakey (and (member :super mods) t) :pointerid 1 :pointertype "mouse" :isprimary t))
(defun path-of (e) (let ((l nil)) (do ((e e (web-document:shown-parent e))) ((null e) (nreverse l)) (push e l))))
(defun moved-over (l e init)			;the mouse is over E now
  (let* ((old (note l :over)) (new (path-of e)) (was (car old)))
    (if (eq was e) nil
      (progn (setf (note l :over) new) (if (note l :hovers) (dirty l :states))
	(flet ((tell (x type bubbles related) (web-objects::fire x type :kind "MouseEvent" :bubbles bubbles :cancelable bubbles :composed bubbles :init (list* :relatedtarget related init))))
	  (if was (tell was "mouseout" t e)) (dolist (x old) (if (member x new) nil (tell x "mouseleave" nil e))) (if e (tell e "mouseover" t was)) (dolist (x (reverse new)) (if (member x old) nil (tell x "mouseenter" nil was))))))))
(defun pointed (l kind x y button buttons mods clicks)	;KIND: :MOVE :DOWN :UP
  (let* ((e (element-at l x y)) (init (mouse-init l x y button buttons mods clicks)) (type (ecase kind (:move "move") (:down "down") (:up "up"))))
    (if (null e) nil
      (progn
	(moved-over l e init)
	(web-objects::fire e (concatenate 'string "pointer" type) :kind "PointerEvent" :bubbles t :cancelable t :composed t :init init)
	(let ((ok (web-objects::fire e (concatenate 'string "mouse" type) :kind "MouseEvent" :bubbles t :cancelable t :composed t :init init)))
	  (case kind
	    (:down (setf (note l :down) e (note l :down-path) (path-of e)) (if ok (let ((f (find-if #'web-objects::focusable-p (path-of e)))) (web-objects::move-focus f) (if (and f (field-p f)) (let ((n (place-in-field l f x y))) (setf (web-objects::in-card f :from) n (web-objects::in-card f :to) n) (dirty l :places))))))
	    (:up (let* ((from (path-of (shiftf (note l :down) nil))) (at (find-if #'(lambda (x) (member x from)) (path-of e))))
		   (setf (note l :down-path) nil)
		   (if (and at (= button 0))
		     (progn (setf (note l :by-hand) t)
			    (if (web-objects::disabled-now-p at) nil (web-objects::fire at "click" :kind "PointerEvent" :bubbles t :cancelable t :composed t :init init))
			    (if (and (eq (element-tag at) :select) (not (web-objects::disabled-now-p at))) (choose-by-hand l at))
			    (if (= clicks 2) (web-objects::fire at "dblclick" :kind "MouseEvent" :bubbles t :cancelable t :composed t :init init)) (setf (note l :by-hand) nil)))))
	    (t nil)))
	(if (eq kind :move) nil (say l (list :typing (and (focused-field l) t))))))))	;whether the keyboard's for the page now
(defun choose-by-hand (l s)			;a menu of its own is the window's business
  (let* ((options (remove-if #'web-objects::disabled-now-p (web-objects::options-of s))) (n (wait-for-answer l (list :choose (mapcar #'(lambda (o) (or (attribute o "label") (node-text o :tidy t))) options)))))
    (if (and (integerp n) (< -1 n (length options))) (let ((o (nth n options))) (if (member o (web-objects::chosen s)) nil (progn (web-objects::choose-option s o) (dirty l :states) (web-objects::told-input s)))))))
(defun field-p (e) (or (eq (element-tag e) :textarea) (and (eq (element-tag e) :input) (not (member (web-objects::input-type e) '("checkbox" "radio" "range" "color" "file" "submit" "image" "reset" "button" "hidden") :test #'string=)))))
(defun keyed (l key code mods repeat)		;KEY: as the standard names it, "a", "Enter", "ArrowLeft"
  (let* ((r (realm-of l)) (e (or (getf (web-objects::realm-more r) :focus) (document-body (living-document l)) (root-element (living-document l)))) (init (list :key key :code code :repeat repeat :view (web-objects::realm-window r) :ctrlkey (and (member :control mods) t) :shiftkey (and (member :shift mods) t) :altkey (and (member :meta mods) t) :metakey (and (member :super mods) t) :keycode (key-number key) :which (key-number key))) (plain (and (= (length key) 1) (not (member :control mods)) (not (member :super mods)))))
    (if (null e) (return-from keyed nil))
    (setf (note l :by-hand) t)
    (let ((ok (and (web-objects::fire e "keydown" :kind "KeyboardEvent" :bubbles t :cancelable t :composed t :init init) (or (not (or plain (string= key "Enter"))) (web-objects::fire e "keypress" :kind "KeyboardEvent" :bubbles t :cancelable t :composed t :init init)))))
      (if ok
	(cond ((string= key "Tab") (next-focus l (member :shift mods)))
	      ((and (field-p e) (not (attribute e "readonly")) (not (web-objects::disabled-now-p e))) (edit-field l e key plain mods))
	      ((and (string= key "Enter") (web-objects::activation-p e)) (web-objects::click e t)) ((and (string= key " ") (member (element-tag e) '(:button :input :summary))) (web-objects::click e t))
	      (t (say l (list :key key)))))
      (web-objects::fire e "keyup" :kind "KeyboardEvent" :bubbles t :cancelable t :composed t :init init) (setf (note l :by-hand) nil))))
(defun key-number (key) (or (cdr (assoc key '(("Backspace" . 8) ("Tab" . 9) ("Enter" . 13) ("Escape" . 27) (" " . 32) ("PageUp" . 33) ("PageDown" . 34) ("End" . 35) ("Home" . 36) ("ArrowLeft" . 37) ("ArrowUp" . 38) ("ArrowRight" . 39) ("ArrowDown" . 40) ("Delete" . 46)) :test #'string=)) (if (= (length key) 1) (char-code (char-upcase (char key 0))) 0)))
(defun next-focus (l back) (let* ((all (web-objects::elements-below (living-document l) #'(lambda (e) (and (web-objects::focusable-p e) (not (eql 0 (search "-" (or (attribute e "tabindex") "")))) (places l e))))) (now (getf (web-objects::realm-more (realm-of l)) :focus)) (all (if back (reverse all) all)) (new (or (second (member now all)) (first all)))) (if new (progn (web-objects::move-focus new) (scroll-if-hidden l new)))))
(defun scroll-if-hidden (l e) (let ((b (first (boxes-in-view l e)))) (if (and b (or (< (second b) 0) (> (+ (second b) (fourth b)) (living-high l)))) (scroll-to-element l e))))
(defun edit-field (l e key plain mods)		;what a key does to a field's text: where one writes is between FROM and TO
  (let* ((text (or (web-objects::value-of e) "")) (n (length text)) (a (min n (or (web-objects::in-card e :from) n))) (b (min n (max a (or (web-objects::in-card e :to) n)))) (many (eq (element-tag e) :textarea)) (most (let ((v (attribute e "maxlength"))) (and v (parse-integer v :junk-allowed t)))))
    (flet ((put (new at kind data)
	     (if (web-objects::fire e "beforeinput" :kind "InputEvent" :bubbles t :cancelable t :composed t :init (list :inputtype kind :data data))
	       (progn (setf (web-objects::value-of e) new) (setf (web-objects::in-card e :from) at (web-objects::in-card e :to) at (web-objects::in-card e :typed) t) (dirty l :states) (web-objects::fire e "input" :kind "InputEvent" :bubbles t :composed t :init (list :inputtype kind :data data)))))
	   (at (k) (setf (web-objects::in-card e :from) k (web-objects::in-card e :to) k) (dirty l :places)))
      (cond (plain (if (and most (>= most 0) (>= (- n (- b a)) most)) nil (put (concatenate 'string (subseq text 0 a) key (subseq text b)) (1+ a) "insertText" key)))
	    ((string= key "Backspace") (if (= a b) (if (> a 0) (put (concatenate 'string (subseq text 0 (1- a)) (subseq text b)) (1- a) "deleteContentBackward" nil)) (put (concatenate 'string (subseq text 0 a) (subseq text b)) a "deleteContentBackward" nil)))
	    ((string= key "Delete") (if (< a n) (put (concatenate 'string (subseq text 0 a) (subseq text (if (= a b) (1+ a) b))) a "deleteContentForward" nil)))
	    ((string= key "ArrowLeft") (at (max 0 (1- a)))) ((string= key "ArrowRight") (at (min n (1+ b)))) ((string= key "Home") (at 0)) ((string= key "End") (at n))
	    ((and (string= key "Enter") many) (put (concatenate 'string (subseq text 0 a) (string #\Newline) (subseq text b)) (1+ a) "insertLineBreak" nil))
	    ((string= key "Enter") (told-typed e) (let ((f (web-objects::form-owner e))) (if f (let ((by (first (web-objects::elements-below (living-document l) #'(lambda (x) (and (web-objects::submits-p x) (eq (web-objects::form-owner x) f))))))) (if by (web-objects::click by t) (web-objects::submit-form f nil))))))
	    (t (say l (list :key key mods)))))))
(defun told-typed (e) (if (web-objects::in-card e :typed) (progn (setf (web-objects::in-card e :typed) nil) (web-objects::fire e "change" :bubbles t))))

;;;; Its life
(defun look-ahead (l f)				;what the text will ask for, fetched at once and side by side: the scripts then have it when their turn comes
  (let* ((d (let ((x (found-type f))) (if (member x '("text/html" "") :test #'string=) (read-html (found-octets f) :encoding (found-parameter f "charset") :scripting t) (document-from l f)))) (left nil) (from (get-internal-real-time)) (b (first (select "base[href]" d))) (html (first (select "html" d))) (lang (if html (attribute html "lang") nil)))
    (setf (living-document l) d (living-base l) (or (and b (join (living-address l) (attribute b "href"))) (living-address l)) (getf (living-more l) :japanese) (and lang (>= (length lang) 2) (string-equal (subseq lang 0 2) "ja")) (living-finder l) (page-font-finder :japanese (getf (living-more l) :japanese)))
    (setq left (remove-if-not #'(lambda (a) (may-ask-p l a)) (mapcar #'(lambda (e) (join (living-base l) (attribute e "href"))) (select "link[rel~=stylesheet i][href]" d))))
    (flet ((look () (if (and (functionp (living-teller l)) (null (note l :early)) (or (null left) (> (- (get-internal-real-time) from) (* *slow* internal-time-units-per-second)))) (early-look l d))))
    (look)
    (get-many l (remove-if-not #'(lambda (a) (may-ask-p l a)) (append (copy-list left) (mapcar #'(lambda (e) (join (living-base l) (attribute e "src"))) (select "script[src]" d))))
	      #'(lambda (a f) (setf (gethash a (living-fetched l)) f left (remove a left :test #'equal))) :patience 10 :tick #'look)
    (look))))
(defun begin-scripts (l f)			;F: the page as it was found. Reads it, and its scripts run as they're met
  (look-ahead l f)
  (let ((r nil))
    (setf (living-styler l) nil (living-page l) nil (note l :sheets) (make-hash-table :test #'eq) (note l :realm) nil)
    (setq r (web-objects:make-realm :host (host-of l) :stop #'(lambda () (check-turn l)))) (setf (note l :realm) r)
    (let ((*state-of* (state-now l)))
      (turn l #'(lambda () (web-objects:begin-page r) (setf (living-document l) (web-objects::realm-document r)) (web-objects:feed-page r (text-of-found f)) (web-objects:end-page r)))
      (if (getf (web-objects::realm-more r) :parsed) nil (turn l #'(lambda () (web-objects:end-page r)))))	;one that took too long: the rest is still read
    (setf (note l :unseen) t)))
(defun title-now (l) (let ((e (first (select "title" (living-document l))))) (if e (string-trim '(#\Space #\Newline) (substitute #\Space #\Newline (node-text e))) "")))
;;; Where one writes in a field
(defun field-pieces (b) (loop for line in (box-lines b) append (remove :text (line-pieces* line) :key #'piece-kind :test-not #'eq)))
(defun line-pieces* (line) (web-layout::line-pieces line))
(defun piece-off (p n) (let* ((v (piece-places p)) (w (- (svref v n) (svref v (piece-start p))))) (if (oddp (piece-level p)) (- (piece-wide p) w) w)))	;how far from its left character N begins
(defun caret-place (e b n)			;(x top high) in units from the box's corner, before character N of its text
  (let* ((all (field-pieces b)) (s (box-style b)) (high (web-layout::line-height-of s)) (left (web-layout::box-left b)) (text (or (web-objects::value-of e) "")) (n (if (string= text "") 0 (min n (length text)))) (p (or (find-if #'(lambda (p) (<= (piece-start p) n (1- (piece-end p)))) all) (find n all :key #'piece-end :from-end t))))
    (if (and p (not (and (> n 0) (= n (piece-end p)) (eql (char text (1- n)) #\Newline)))) (list (+ (piece-x p) (piece-off p n)) (piece-y p) (piece-high p))
      ;; behind blanks at a line's end, which no piece has, or on an empty line: as far as that is from the last piece before it
      (let* ((p (find-if #'(lambda (p) (<= (piece-end p) n)) all :from-end t)) (from (if p (piece-end p) 0)) (lines (count #\Newline text :start (min from n) :end n)) (area (eq (element-tag e) :textarea))
	     (top (cond (p (piece-y p)) (area (web-layout::box-top b)) (t (floor (- (box-high b) high) 2)))) (blanks (- n (if (> lines 0) (1+ (position #\Newline text :end n :from-end t)) (min from n)))) (wide (* blanks (nth-value 1 (line-alone (web-layout::font-of s) " " nil)))))
	(list (min (+ (if (and p (= lines 0)) (+ (piece-x p) (piece-off p from)) left) wide) (if area (max left (- (box-wide b) (web-layout::box-right b) 64)) most-positive-fixnum)) (+ top (* high lines)) (if p (piece-high p) high))))))
(defun focused-field (l) (let ((e (getf (web-objects::realm-more (realm-of l)) :focus))) (if (and e (field-p e)) e nil)))
(defun caret-mark (l)				;NIL if there's none. Scrolls the field so that it can be seen
  (let* ((e (focused-field l)) (place (if e (first (places l e)) nil)))
    (if (null place) nil
      (destructuring-bind (x y wide high b fixed) place
	(let* ((at (or (web-objects::in-card e :to) most-positive-fixnum)) (c (caret-place e b at)) (right (- wide (web-layout::box-right b) 64)))
	  (if (eq (element-tag e) :textarea) nil (setf (box-scroll-x b) (max 0 (- (first c) right))))
	  (let* ((left (floor (- (+ x (first c)) (box-scroll-x b)) 64)) (top (max (floor y 64) (floor (+ y (second c)) 64))) (end (min (floor (+ y high) 64) (ceiling (+ y (second c) (third c)) 64))))
	    (if (< top end) (web-paint::make-mark :kind :fill :left left :top top :right (1+ left) :bottom end :color (style-value (box-style b) "color") :fixed fixed) nil)))))))
(defun place-in-field (l e x y)			;the character nearest to a place of the window, in pixels
  (let ((place (first (places l e))))
    (if (null place) nil
      (let* ((b (fifth place)) (fixed (sixth place)) (px (+ (* 64 (+ x (if fixed 0 (scroll-x l)))) (- (first place)) (box-scroll-x b))) (py (- (* 64 (+ y (if fixed 0 (scroll-y l)))) (second place))) (best 0) (far nil))
	(if (string= (or (web-objects::value-of e) "") "") 0
	  (dolist (p (field-pieces b) best)
	    (let ((off (cond ((< py (piece-y p)) (- (piece-y p) py)) ((> py (+ (piece-y p) (piece-high p))) (- py (piece-y p) (piece-high p))) (t 0))))
	      (loop for n from (piece-start p) to (piece-end p) do (let ((d (+ (* 100 off) (abs (- px (piece-x p) (piece-off p n)))))) (if (or (null far) (< d far)) (setq far d best n)))))))))))
(defun show-living (l)
  (if (functionp (living-teller l))
    (progn (setf (note l :unseen) nil)
	   (let* ((web-paint::*want-hits* t) (scale (note l :scale)))
	     (early-pictures l)
	     (fresh l) (web-objects:look-around)
	     (fresh l) (setf (living-title l) (title-as-shown l))
	     (let ((caret (web-layout::with-page-fonts (living-page l) #'(lambda () (caret-mark l))))) (multiple-value-bind (marks spots hits) (paint-page (living-page l)) (setf (note l :hits) hits) (say l (list :view (as-changed l (view-of l (if caret (concatenate 'vector marks (list caret)) marks) spots scale (shiftf (note l :sizing) nil))) l)))))
	   (early-over l) (web-objects::fonts-look) (ask-more l))))
(defun live-with-scripts (l)
  (let ((r (realm-of l)) (*state-of* (state-now l)) (shown 0) (gap 25000) (from 0))
    (loop
      (stopped-p l) (if (eq (living-teller l) :stopped) (progn (write-kept l) (return)))
      (let ((heard (shiftf (note l :heard) nil)))
	(setf (note l :hand) (and heard t))	;somebody's doing something with the page, and wants to see it
	(dolist (m (reverse heard)) (turn l #'(lambda () (heard-by-page l m)))))
      (turn l #'(lambda () (web-objects:run-tasks r 100 100) (web-objects:run-timers r)))
      (dolist (a (shiftf (living-wanted l) nil)) (if (living-halted l) (setf (gethash a (living-pictures l)) :none) (want-picture l a)))	;backgrounds, which layout asked for
      (setf (living-halted l) nil)
      (let ((now (get-internal-real-time)))
	(if (and (note l :rough) (null (note l :heard)) (>= (- now shown) 120000)) (setf (note l :unseen) t))	;the size stays as it is: now the good pictures
	(if (and (note l :unseen) (>= (- now shown) (if (note l :hand) 25000 gap))) (progn (setq from (get-internal-real-time)) (turn l #'(lambda () (show-living l))) (setq shown (get-internal-real-time) gap (max 25000 (min 1000000 (* 2 (- shown from))))))))
      (say-busy l)
      (if (or (web-objects::realm-tasks r) (note l :heard) (living-wanted l)) nil	;what the last layout asked for is fetched first
	(let* ((due (js:with-engine ((web-objects::realm-engine r)) (web-objects:next-timer r))) (now (js:with-engine ((web-objects::realm-engine r)) (web-objects::now))) (wait (if due (max 0 (/ (- due now) 1000)) nil)) (wait (if (note l :rough) (min (or wait 1) (/ (max 0 (- 121000 (- (get-internal-real-time) shown))) 1000000)) wait)) (wait (if (note l :unseen) (min (or wait 1) (/ (max 0 (- gap (- (get-internal-real-time) shown))) 1000000)) wait)))
	  (if (null wait) (write-kept l))
	  (if (eql wait 0) nil (multiple-value-bind (m there) (kernel:receive-message (living-box l) (if wait (min wait 3600) nil)) (if there (hear l m)))))))))
(defun say-busy (l) (let ((n (+ (note-number l :doing) (length (note l :queue))))) (say l (list :saying (if (= n 0) (translating-said l) (format nil (kernel:tr "Fetching ~D things" :format) n))))))
(defun heard-by-page (l m)			;what the window tells
  (case (first m)
    (:pointer (apply #'pointed l (cdr m))) (:keys (apply #'keyed l (cdr m)))
    (:left (moved-over l nil (mouse-init l 0 0 0 0 nil 0)))
    (:scrolled (if (and (eql (second m) (scroll-x l)) (eql (third m) (scroll-y l))) nil (progn (setf (note l :x) (second m) (note l :y) (third m)) (tell-scrolled l (living-document l) t) (if (web-objects::watchers) (setf (note l :unseen) t)))))
    (:size (setf (note l :new) nil (note l :sizing) t) (dirty l :style) (web-objects::fire (web-objects::realm-window (realm-of l)) "resize") (web-objects:media-changed))
    (:step (web-objects::go-back-by (second m))) (:aim (web-objects::go-to-address (second m) nil) (aim-window l)) (:run (web-objects:run-page-script (realm-of l) (second m)))
    (t nil)))

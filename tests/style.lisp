;;; The style layer beside css-parsing-tests. Prints what's wrong (as many as *SHOW*), then a count for each. Ours.
(defpackage "STYLE-TESTS" (:use "COMMON-LISP" "WEB-STYLE")) (in-package "STYLE-TESTS")
(defvar *show* 12) (defvar *shown* 0) (defvar *counts* nil)
(defun shown (&rest l) (if (< *shown* *show*) (progn (incf *shown*) (let ((*print-pretty* nil)) (format t "~&---- ~{~S~^ ~}~%" (mapcar #'(lambda (x) (if (stringp x) (substitute #\| #\Newline x) x)) l))))))
(defmacro counting ((name) &body body) `(let ((good 0) (all 0)) (flet ((right (x &rest what) (incf all) (if x (incf good) (apply #'shown what)))) ,@body) (push (list ,name good all) *counts*)))
(defun pairs (name use) (let ((v (cl-user::json-of (cl-user::suite (concatenate 'string "css-parsing-tests/" name ".json"))))) (loop for i from 0 below (length v) by 2 do (funcall use (aref v i) (aref v (1+ i))))))
(defun as-json (p source)			;a part as the suite writes it
  (flet ((inside () (mapcar #'(lambda (x) (as-json x source)) (joined (part-content p)))) (written () (string-right-trim "%" (let ((s (subseq source (web-style::part-from p) (web-style::part-to p)))) (if (eq (part-kind p) :dimension) (subseq s 0 (number-end s)) s)))) (sort-of (x) (if (integerp x) "integer" "number")))
    (ecase (part-kind p)
      (:ident (list "ident" (part-text p))) (:at (list "at-keyword" (part-text p))) (:hash (list "hash" (part-text p) (if (part-number p) "id" "unrestricted"))) (:string (list "string" (part-text p))) (:url (list "url" (part-text p)))
      (:number (list "number" (written) (part-number p) (sort-of (part-number p)))) (:percentage (list "percentage" (written) (part-number p) (sort-of (part-number p)))) (:dimension (list "dimension" (written) (part-number p) (sort-of (part-number p)) (part-text p)))
      (:mark (string (part-word p))) (:space " ") (:cdo "<!--") (:cdc "-->") (:paren (cons "()" (inside))) (:bracket (cons "[]" (inside))) (:brace (cons "{}" (inside))) (:function (list* "function" (part-text p) (inside)))
      (:close (list "error" (string (part-word p)))) (:bad-string (list "error" "bad-string")) (:bad-url (list "error" "bad-url")) (:two (part-text p)))))
(defun number-end (s) (let ((i 0) (n (length s))) (flet ((c (d) (if (< (+ i d) n) (char s (+ i d)) #\x)) (digits () (loop (if (and (< i n) (char<= #\0 (char s i) #\9)) (incf i) (return)))))
  (if (find (c 0) "+-") (incf i)) (digits) (if (and (eql (c 0) #\.) (digit-char-p (c 1))) (progn (incf i) (digits))) (if (and (char-equal (c 0) #\e) (or (digit-char-p (c 1)) (and (find (c 1) "+-") (digit-char-p (c 2))))) (progn (incf i 2) (digits))) i)))
(defun joined (l) (let ((out nil)) (loop (if (null l) (return (nreverse out))) (let* ((p (pop l)) (q (car l)) (two (if (and q (eq (part-kind p) :mark) (eq (part-kind q) :mark) (= (web-style::part-to p) (web-style::part-from q))) (find (coerce (list (part-word p) (part-word q)) 'string) '("~=" "|=" "^=" "$=" "*=" "||") :test #'string=) nil))) (if two (progn (pop l) (push (web-style::new-part :two two nil nil 0 0) out)) (push p out))))))	;the suite has these as one; the standard hasn't any more
(defun same (got want)				;that a text ended too early is noted by the suite, and mended by all
 
  (cond ((stringp want) (and (stringp got) (string= got want))) ((vectorp want) (let ((want (remove-if #'(lambda (w) (and (vectorp w) (not (stringp w)) (= (length w) 2) (equal (aref w 0) "error") (eql 0 (search "eof-in" (aref w 1))))) want))) (and (listp got) (= (length got) (length want)) (every #'same got want)))) ((member want '(:null nil)) (null got)) ((eq want t) (and got t)) ((numberp want) (and (numberp got) (<= (abs (- got want)) (* 1e-5 (max 1 (abs want)))))) (t nil)))
(defun listed (l source) (mapcar #'(lambda (p) (as-json p source)) (joined l)))
(defun item (x source &optional spaces) (declare (ignore spaces))
  (cond ((declaration-p x) (list "declaration" (setting-name x) (listed (setting-value x) source) (setting-important x))) ((null x) :none)
	((rule-name x) (list "at-rule" (rule-name x) (listed (web-style::rule-prelude-values x) source) (multiple-value-bind (l some) (rule-values x) (if some (or (listed l source) #()) :null)))) (t (list "qualified rule" (listed (web-style::rule-prelude-values x) source) (listed (rule-values x) source)))))
(defun declaration-p (x) (typep x 'setting))
(defun same-item (got want) (and (listp got) (vectorp want) (= (length got) (length want)) (every #'(lambda (g w) (cond ((eq g :null) (eq w :null)) ((equalp g #()) (and (vectorp w) (= 0 (length w)))) (t (same g w)))) got want)))
(defvar *no-rules* nil)
(defun without-errors (want) (remove-if #'(lambda (w) (and (vectorp w) (not (stringp w)) (> (length w) 0) (member (aref w 0) (if *no-rules* '("error" "at-rule") '("error")) :test #'equal))) want))	;what's wrong is left out now, as the standard says, and so are @ rules among a style attribute's declarations
(defun items (name f) (counting (name) (pairs name #'(lambda (in want) (let* ((source (web-style::clean in)) (got (mapcar #'(lambda (x) (item x source)) (funcall f in))) (want (without-errors want))) (right (and (= (length got) (length want)) (every #'same-item got want)) in :want want :got got))))))
(defun without-spaces (want)			;at a declaration's ends, as the standard has it now
  (if (equal (aref want 0) "declaration") (let ((l (coerce (aref want 2) 'list))) (vector (aref want 0) (aref want 1) (coerce (let ((f #'(lambda (l) (loop (if (equal (car l) " ") (pop l) (return l)))))) (funcall f (reverse (funcall f (reverse l))))) 'vector) (aref want 3))) want))
(defun one (name f) (counting (name) (pairs name #'(lambda (in want) (if (search ":;" in) nil (let* ((source (web-style::clean in)) (got (funcall f in)) (error (equal (aref want 0) "error")) (want (without-spaces want))) (right (if error (or (null got) (cdr got)) (and got (null (cdr got)) (same-item (item (car got) source) want))) in :want want :got (mapcar #'(lambda (x) (item x source)) got))))))))
(defun or-old (in want) (or (find (code-char #x80) in) (some #'(lambda (w) (and (vectorp w) (not (stringp w)) (equal (aref w 0) "unicode-range"))) want)))	;after a rule that's been changed since: U+1-2 is no longer read as one, nor is every character past ASCII a letter
(defun syntax ()
  (counting ("component values") (pairs "component_value_list" #'(lambda (in want) (if (or-old in want) nil (let ((got (listed (parse-values in) (web-style::clean in)))) (right (same got want) in :want want :got got))))))
  (counting ("one component value") (pairs "one_component_value" #'(lambda (in want) (let* ((l (remove :space (parse-values in) :key #'part-kind)) (got (if (and l (null (cdr l))) (as-json (car l) (web-style::clean in)) nil))) (right (if (and (vectorp want) (not (stringp want)) (equal (aref want 0) "error")) (null got) (same got want)) in :want want :got got)))))
  (let ((*no-rules* t)) (items "declaration_list" #'parse-declarations)) (items "blocks_contents" #'parse-contents)  (items "stylesheet" #'parse-sheet) (one "one_declaration" #'parse-declarations) (one "one_rule" #'(lambda (in) (let ((r (parse-rule in))) (if r (list r) nil))))
  (counting ("An+B") (pairs "An+B" #'(lambda (in want) (let ((got (multiple-value-list (an+b in)))) (right (if (eq want :null) (null (car got)) (same got want)) in want got))))))

;;;; Colors
(defun words-of (s) (let ((l nil) (w nil)) (map nil #'(lambda (c) (if (find c " ,()/") (if w (progn (push (coerce (nreverse w) 'string) l) (setq w nil))) (push c w))) (concatenate 'string s " ")) (nreverse l)))
(defun as-number (s) (cond ((string= s "none") 0) (t (part-number (car (parse-values s))))))
(defun as-suite (c name)			;the numbers of a color as the suite has them
  (cond ((member name '("rgb" "rgba") :test #'string=) (multiple-value-bind (r g b a) (color-parts c) (list (* 255 r) (* 255 g) (* 255 b) a)))
	(t (let* ((a (web-style::color-a c)) (b (web-style::color-b c)) (z (web-style::color-c c)) (z (if (and z (member (color-space-of c) '(:lch :oklch))) (web-style::turned z) z))) (list (or a 0) (or b 0) (or z 0) (or (web-style::color-alpha c) 0))))))
(defun color-space-of (c) (web-style::color-space c))
(defun close-to (a b) (<= (abs (- a b)) (* 3e-5 (max 1 (abs a) (abs b)))))
(defun right-color (c want)
  (cond ((member want '(:null nil)) (null c)) ((not (color-p c)) nil)
	(t (let* ((w (words-of want)) (name (pop w))) (if (string= name "color") (if (string-equal (pop w) (symbol-name (color-space-of c))) nil (return-from right-color nil))) (let ((n (mapcar #'as-number w))) (every #'close-to (as-suite c name) (if (= (length n) 3) (append n '(1)) n)))))))
(defun ink-or (c want) (if (and (stringp want) (search "device-cmyk" want)) (color-p c) (let ((w (if (stringp want) (parse-color want) nil))) (if w (and (color-p c) (= (color-number c) (color-number w))) (null c)))))
(defun colors ()
  (dolist (f '("color_keywords_3" "color_keywords_4" "color_hexadecimal_3" "color_hexadecimal_4" "color_hsl_3" "color_hsl_4" "color_hwb_4" "color_lab_4" "color_lch_4" "color_oklab_4" "color_oklch_4" "color_function_4"))
    (counting (f) (pairs f #'(lambda (in want) (let ((c (parse-color in))) (right (if (equal want "currentColor") (eq c :current) (right-color c want)) in want (if (color-p c) (list (color-space-of c) (web-style::color-a c) (web-style::color-b c) (web-style::color-c c) (web-style::color-alpha c)) c)))))))
  (counting ("inks, and light and dark") (pairs "color_functions_5" #'(lambda (in want) (cond ((search "--valid" in) nil)	;a printer's own colors: nothing to show them with
    ((and (stringp want) (search "device-cmyk" want)) (right (color-p (parse-color in)) in want)) ((and (vectorp want) (not (stringp want))) (right (and (let ((web-style::*dark* nil)) (ink-or (parse-color in) (aref want 0))) (let ((web-style::*dark* t)) (ink-or (parse-color in) (aref want 1)))) in want)) (t (right (right-color (parse-color in) want) in want))))))
  (counting ("colors on a screen")			;the standard's own examples, and those known from elsewhere
    (dolist (l '(("lab(29.2345% 39.3825 20.0664)" #x7D2329FF) ("oklab(40.101% 0.1147 0.0453)" #x7D2329FF) ("lch(52.2345% 72.2 56.2)" #xC65D06FF) ("oklch(59.69% 0.156 49.77)" #xC65D07FF) ("color(display-p3 1 1 1)" #xFFFFFFFF) ("color(xyz-d50 0.9642956 1 0.8251046)" #xFFFFFFFF) ("color(prophoto-rgb 1 1 1)" #xFFFFFFFF) ("color(rec2020 1 1 1)" #xFFFFFFFF) ("color(a98-rgb 1 1 1)" #xFFFFFFFF) ("hwb(120 0% 49.8039%)" #x008000FF) ("color(srgb-linear 0.5 0.5 0.5)" #xBCBCBCFF) ("oklch(100% 0 0 / 50%)" #xFFFFFF80) ("rgb(calc(100 + 20) calc(50% / 2) 0)" #x784000FF)))
      (let ((n (let ((c (parse-color (car l)))) (if (color-p c) (color-number c) c)))) (right (and (integerp n) (every #'(lambda (k) (<= (abs (- (ldb (byte 8 k) n) (ldb (byte 8 k) (cadr l)))) 1)) '(0 8 16 24))) l n (if (integerp n) (format nil "~X" n) n))))))
(defun sums ()
  (counting ("calc()")
    (let ((web-style::*em* 20.0) (web-style::*view-wide* 1000.0) (web-style::*view-high* 500.0))
      (dolist (l '(("calc(1px + 2em)" 41) ("calc(100% - 20px)" 180) ("calc((1 + 2) * 3px)" 9) ("calc(1px+2px)" nil) ("calc(1px * 2px)" nil) ("calc(1 + 2px)" nil) ("min(50%, 30px, 2em)" 30) ("max(50%, 30px)" 100) ("clamp(10px, 5vw, 40px)" 40) ("clamp(none, 5vw, 40px)" 40) ("calc(10px / 4)" 5/2) ("calc(-1 * (50% - 10px))" -90) ("round(17px, 5px)" 15) ("round(up, 17px, 5px)" 20) ("mod(-18px, 5px)" 2) ("rem(-18px, 5px)" -3)
		   ("calc(sin(30deg) * 10px)" 5) ("calc(sqrt(16) * 1px)" 4) ("hypot(3px, 4px)" 5) ("calc(20px / 5px * 1px)" 4) ("calc(2em / 1px * 1px)" 40) ("calc(1in)" 96) ("calc(10px + )" nil) ("calc()" nil) ("calc(pow(2, 3) * 1px)" 8) ("abs(-3px)" 3) ("calc(pi * 100px)" 314.15927) ("calc(1px + (2px + calc(3px)))" 6) ("calc(infinity * 1px)" 1.0e30) ("50%" 100) ("0" 0) ("3" nil) ("2deg" nil) ("calc(50vh - 10%)" 230)))
	(let* ((v (web-style::a-length-or-percent (car (parse-values (car l))))) (got (if v (resolve (web-style::computed-length v) 200) nil))) (right (if (cadr l) (and got (<= (abs (- got (cadr l))) (* 1e-4 (max 1 (abs (cadr l)))))) (null got)) l got v))))))

;;;; web-platform-tests: test_valid_value("margin", "10px") and test_invalid_value(...), read out of the pages, as scripts aren't run
(defun quoted-at (s i)				;a quoted text from I on -> it, and the place after it; NIL if there's none
  (let ((i (or (position-if-not #'(lambda (c) (find c '(#\Space #\Newline #\Tab #\Return))) s :start i) (length s))) (l nil))
    (if (and (< i (length s)) (find (char s i) "\"'"))
      (let ((q (char s i))) (loop (incf i) (if (>= i (length s)) (return nil)) (let ((c (char s i))) (cond ((eql c q) (return (values (coerce (nreverse l) 'string) (1+ i)))) ((eql c #\\) (incf i) (push (if (eql (char s i) #\n) #\Newline (char s i)) l)) (t (push c l)))))) nil)))
(defun values-asked (s call use)		;USE gets each property and value
  (let ((i 0)) (loop (setq i (search call s :start2 i)) (if (null i) (return)) (incf i (length call))
    (multiple-value-bind (name next) (quoted-at s i) (if name (let ((k (position #\, s :start next))) (if k (multiple-value-bind (value next) (quoted-at s (1+ k)) (if (and value (let ((c (find-if-not #'(lambda (c) (find c '(#\Space #\Newline #\Tab #\Return))) s :start next))) (find c ",)"))) (funcall use name value))))))))))
(defvar *left* (make-hash-table :test 'equal))	;properties that aren't known here, and how many values are asked of each
(defun good-value-p (name value) (let ((p (gethash name web-style::*properties*)) (l (web-style::trimmed (parse-values value)))) (and l (or (web-style::uses-variables-p l) (web-style::values-for p l)) t)))
(defun files-below (what) (directory (concatenate 'string cl-user::*here* "suites/wpt/css/" what)))
(defun many-values ()
  (let ((*show* 0) (good-yes 0) (all-yes 0) (good-no 0) (all-no 0) (wrong (make-hash-table :test 'equal)))
    (dolist (f (files-below "*/parsing/*.html"))
      (let ((s (cl-user::whole-file f)))
	(flet ((ask (yes) #'(lambda (name value) (if (gethash name web-style::*properties*) (let ((got (good-value-p name value))) (if yes (progn (incf all-yes) (if got (incf good-yes))) (progn (incf all-no) (if (not got) (incf good-no)))) (if (not (eq got yes)) (push (list (if yes "+" "-") value) (gethash name wrong)))) (incf (gethash name *left* 0))))))
	  (values-asked s "test_valid_value(" (ask t)) (values-asked s "test_invalid_value(" (ask nil)))))
    (push (list "values that are right" good-yes all-yes) *counts*) (push (list "values that are wrong" good-no all-no) *counts*)
    wrong))

;;;; What an element comes to: sheet, body, selector, property, value (as it's printed), and maybe the window's width
(defun cascade ()
  (counting ("cascade")
    (dolist (l '(("p{color:red} p{color:blue}" "<p>" "p" "color" "65535") ("#a{color:red} p{color:blue}" "<p id=a>" "p" "color" "4278190335") (".a.b{color:red} .b{color:blue}" "<p class='a b'>" "p" "color" "4278190335") ("p{color:red !important} #a{color:blue}" "<p id=a>" "p" "color" "4278190335")
		 ("p{color:red}" "<p style='color:blue'>" "p" "color" "65535") ("p{color:red !important}" "<p style='color:blue'>" "p" "color" "4278190335") ("p{color:red !important}" "<p style='color:blue !important'>" "p" "color" "65535")
		 ("@layer a,b; @layer b{p{color:blue}} @layer a{p{color:red}}" "<p>" "p" "color" "65535") ("@layer a{#x{color:red}} p{color:blue}" "<p id=x>" "p" "color" "65535") ("@layer a{p{color:red !important}} p{color:blue !important}" "<p>" "p" "color" "4278190335") ("@layer a{p{color:red} @layer b{p{color:blue}}}" "<p>" "p" "color" "4278190335") ("@layer a.b{p{color:red}} @layer a{@layer b{p{color:blue}}}" "<p>" "p" "color" "65535")
		 (":root{--x:1px;--y:calc(var(--x)*2)} p{margin-top:var(--y)}" "<p>" "p" "margin-top" "2") ("p{--x:var(--y);--y:var(--x);margin-top:3px;margin-top:var(--x,7px)}" "<p>" "p" "margin-top" "7") ("p{margin-top:3px;margin-top:var(--no)}" "<p>" "p" "margin-top" "0") (":root{--b:1px solid red} p{border:var(--b)}" "<p>" "p" "border-left-color" "4278190335") ("div{--c:red} p{color:var(--c)}" "<div><p>" "p" "color" "4278190335") ("p{color:var(--c,var(--d,blue))}" "<p>" "p" "color" "65535") ("p{--c:initial;color:var(--c,blue)}" "<p>" "p" "color" "65535") ("p{--x:20;width:calc(var(--x)*1px + 1em)}" "<p>" "p" "width" "36.0")
		 (".a{color:red; & p{color:blue}}" "<div class=a><p>" "p" "color" "65535") (".a{.b &{color:blue}}" "<div class=b><p class=a>" "p" "color" "65535") (".a{&.b{color:blue} color:red}" "<p class='a b'>" "p" "color" "65535") (".a{>p{color:blue}}" "<div class=a><p>" "p" "color" "65535") (".a{@media (min-width:1px){color:blue}}" "<p class=a>" "p" "color" "65535") ("#q, .a{p{color:red}} .a .b p{color:blue}" "<div class=a><div class=b><p>" "p" "color" "4278190335")
		 ("div{font-size:20px} p{font-size:2em;margin-top:1em}" "<div><p>" "p" "margin-top" "40.0") ("div{line-height:2em;font-size:10px} p{font-size:30px}" "<div><p>" "p" "line-height" "20.0") ("div{line-height:2;font-size:10px} p{font-size:30px}" "<div><p>" "p" "line-height" "(:TIMES . 2)") ("html{font-size:10px} p{margin-top:2rem}" "<p>" "p" "margin-top" "20.0") ("div{font-size:150%} p{font-size:larger}" "<div><p>" "p" "font-size" "28.800001") ("div{font-weight:bold} p{font-weight:bolder}" "<div><p>" "p" "font-weight" "900")
		 ("" "<pre>x</pre>" "pre" "font-size" "13.0") ("pre{font-size:1em}" "<pre>x</pre>" "pre" "font-size" "16.0") ("pre{font-family:monospace,monospace}" "<pre>x</pre>" "pre" "font-size" "16.0") ("" "<h1>x</h1>" "h1" "margin-top" "21.44") ("" "<ul><li><ul><li>x" "ul ul" "list-style-type" ":CIRCLE") ("" "<b>x" "b" "font-weight" "700")
		 ("div{border:3px solid red} p{border-top:inherit}" "<div><p>" "p" "border-top-width" "3") ("div{color:red} p{color:initial}" "<div><p>" "p" "color" "255") ("div{color:red} p{color:unset;margin:unset}" "<div><p>" "p" "color" "4278190335") ("p{margin:0;margin:revert}" "<p>" "p" "margin-top" "16.0") ("p{all:unset}" "<p>" "p" "display" ":INLINE") ("p{border:2px red}" "<p>" "p" "border-top-width" "0") ("p{border:thick solid;color:blue}" "<p>" "p" "border-top-color" "65535")
		 ("p{float:left;position:absolute}" "<p>" "p" "float" ":NONE") ("span{float:left}" "<span>" "span" "display" ":BLOCK") ("div{display:flex}" "<div><span>" "span" "display" ":BLOCK") ("div{overflow-x:hidden}" "<div>" "div" "overflow-y" ":AUTO") ("div{direction:rtl;margin-inline-start:3px}" "<div>" "div" "margin-right" "3") ("div{margin-inline-start:3px;margin-left:5px}" "<div>" "div" "margin-left" "5")
		 ("@media (max-width:500px){p{color:red}}" "<p>" "p" "color" "4278190335" 400) ("@media (max-width:500px){p{color:red}}" "<p>" "p" "color" "255" 600) ("@media screen and (400px <= width < 800px){p{color:red}}" "<p>" "p" "color" "4278190335" 400) ("@media print, (orientation:landscape){p{color:red}}" "<p>" "p" "color" "4278190335" 1200) ("@media not print{p{color:red}}" "<p>" "p" "color" "4278190335") ("@media not all and (min-width:500px){p{color:red}}" "<p>" "p" "color" "4278190335" 400) ("@media (nonsense){p{color:red}}" "<p>" "p" "color" "255") ("@media (min-width:30em) and (max-width:40em){p{color:red}}" "<p>" "p" "color" "4278190335" 500)
		 ("@supports (display:grid){p{color:red}}" "<p>" "p" "color" "4278190335") ("@supports not (display:nonsense){p{color:red}}" "<p>" "p" "color" "4278190335") ("@supports (color:red) and (colour:red){p{color:red}}" "<p>" "p" "color" "255") ("p,p:nonsense{color:red}" "<p>" "p" "color" "255") (":is(p,:nonsense){color:red}" "<p>" "p" "color" "4278190335") (":where(#a){color:red} p{color:blue}" "<p id=a>" "p" "color" "65535") ("p::-webkit-x{color:red} p{color:blue}" "<p>" "p" "color" "65535")
		 ("" "<table cellpadding=5><tr><td>" "td" "padding-left" "5") ("" "<table width=50%><tr><td>" "table" "width" "(:PERCENT . 50)") ("" "<body bgcolor=chucknorris>" "body" "background-color" "3221225727") ("" "<font size=+2>x" "font" "font-size" "24.0") ("td{padding:1px}" "<table cellpadding=5><tr><td>" "td" "padding-left" "1") ("" "<img width=100 height=50>" "img" "aspect-ratio" "(T 2.0)") ("" "<img width=100px>" "img" "width" "100") ("" "<p align=center>" "p" "text-align" ":CENTER") ("p{text-align:left}" "<p align=center>" "p" "text-align" ":LEFT") ("" "<table bgcolor=red><tr><td>" "table" "background-color" "4278190335")
		 ("p::before{content:'a' attr(id)}" "<p id=q>" "p" :before "(\"a\" (:ATTR \"id\"))") ("p::before{color:red}" "<p>" "p" :before "NIL") ("a b c{color:red}" "<a><b><i><c>x" "c" "color" "4278190335") ("a>b+c~d{color:red}" "<a><b></b><c></c><i></i><d>x" "d" "color" "4278190335") ("u a+b{color:red}" "<u><a></a></u><b>x" "b" "color" "255")))
      (destructuring-bind (sheet body selector name want &optional (wide 1000)) l
	(let* ((d (web-document:read-html (concatenate 'string "<!DOCTYPE html>" body))) (styler (style-document (make-styler d (list (make-sheet sheet)) :wide wide))) (e (web-document:select-first selector d)) (s (element-style e))
	       (got (cond ((null s) "no style") ((eq name :before) (format nil "~S" (and (style-before s) (style-value (style-before s) "content")))) (t (format nil "~S" (svref (web-style::style-values s) (web-style::place-named name)))))))
	  (declare (ignorable styler)) (right (string= got want) l got))))))

;;;; Fonts that come with a page
(defun fonts ()
  (counting ("fonts of a page")
    (let* ((web-style:*join* #'(lambda (a) (concatenate 'string "http://x/" a))) (read 0)
	   (sheet (make-sheet "@font-face{font-family:'A b';src:url(a.eot);src:local('A b'),url('a.eot?#iefix') format('embedded-opentype'),url(a.woff2)format('woff2'),url(a.ttf) format(truetype) tech(color-COLRv1);font-weight:100 900;font-style:oblique 0deg 10deg;font-stretch:75% 125%;unicode-range:U+0-7F, u+4??, U+1F600 ;ascent-override:90%}
@font-face{font-family:B;src:url(b4)}@font-face{font-family:B;src:url(b7);font-weight:bold}@font-face{font-family:B;src:url(b4i);font-style:italic}@font-face{font-family:b;src:url(b4x);unicode-range:U+400-4FF}@font-face{font-family:B;src:url(b3);font-weight:300}
@font-face{font-family:Two  words ;src:url(w)}@font-face{font-family:C}@font-face{src:url(c)}@media print{@font-face{font-family:P;src:url(p)}}@media screen{@font-face{font-family:S;src:url(s)}}@font-face{font-family:D;src:url(d);unicode-range:U+5-4}
.x{font-family:B,serif;font-variation-settings:'wght' 300,\"GRAD\" -20}"))
	   (d (web-document:read-html "<p class=x>y")) (st (make-styler d (list sheet))) (faces (styler-fonts st)))
      (flet ((named (n) (find n faces :key #'web-face-family :test #'string=)) (of (family w &optional slanted (stretch 100)) (incf read) (mapcar #'(lambda (f) (subseq (second (car (web-face-sources f))) 9)) (nearest-faces faces family w slanted stretch))))
	(let ((a (named "A b")))
	  (right (equal (web-face-sources a) '((:local "A b") (:url "http://x/a.woff2"))) "sources" (web-face-sources a))
	  (right (equal (list (web-face-light a) (web-face-heavy a) (web-face-narrow a) (web-face-broad a) (web-face-slanted a)) '(100 900 75 125 t)) "what it covers" a)
	  (right (equal (web-face-ranges a) '((0 . 127) (#x400 . #x4FF) (#x1F600 . #x1F600))) "ranges" (web-face-ranges a)) (right (and (web-face-ascent a) (< (abs (- (web-face-ascent a) 0.9)) 0.0001)) "ascent" (web-face-ascent a)))
	(right (and (null (named "C")) (null (named "P")) (named "S") (named "Two words") (null (web-face-ranges (named "D")))) "which count" (mapcar #'web-face-family faces))
	(loop for (w slanted . want) in '((400 nil "b4x" "b4") (500 nil "b4x" "b4") (300 nil "b3") (100 nil "b3") (350 nil "b3") (600 nil "b7") (900 nil "b7") (400 t "b4i") (700 t "b4i")) do (let ((got (of "B" w slanted))) (right (equal got want) "nearest" w slanted got want)))
	(right (and (null (of "Z" 400)) (equal (of "b" 400) '("b4x" "b4"))) "by name"))
      (style-document st) (let ((s (element-style (car (web-document:select "p" d))))) (right (equal (style-value s "font-variation-settings") '(("wght" . 300) ("GRAD" . -20))) "axes" (style-value s "font-variation-settings")))
      (dolist (x '("U+" "U+1234567" "U+?A" "U+110000" "W+4" "" "U+4-" "U+1?-20")) (right (null (web-style::read-ranges x)) "not a range" x)))))

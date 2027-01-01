;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; What HTML looks like by itself: the browser's own sheet, and what attributes such as BGCOLOR and WIDTH mean. Written from the HTML standard (WHATWG), section 15, "Rendering",
;;; whose style sheets the text below follows (Copyright WHATWG (Apple, Google, Mozilla, Microsoft); parts of it in source code are under the BSD 3-Clause license: see NOTICE).
(in-package "WEB-STYLE")

(defvar *browser-text* "
area, base, basefont, datalist, head, link, meta, noembed, noframes, param, rp, script, style, template, title { display: none }
[hidden]:not([hidden=until-found i]):not(embed) { display: none }
input[type=hidden i] { display: none !important }
html, body, address, blockquote, center, dialog, div, figure, figcaption, footer, form, header, hr, legend, listing, main, p, plaintext, pre, search, xmp, article, aside, h1, h2, h3, h4, h5, h6, hgroup, nav, section, dir, dd, dl, dt, menu, ol, ul, fieldset, details, summary, optgroup, frameset, frame { display: block }
body { margin: 8px }
blockquote, figure, listing, p, plaintext, pre, xmp { margin-block: 1em }
blockquote, figure { margin-inline: 40px }
address, cite, dfn, em, i, var { font-style: italic }
listing, plaintext, pre, xmp { font-family: monospace; white-space: pre }
dialog:not([open]) { display: none }
dialog { position: absolute; inset-inline: 0; width: fit-content; height: fit-content; margin: auto; border: solid; padding: 1em; background-color: Canvas; color: CanvasText }
[popover] { display: none }
slot { display: contents }
pre[wrap] { white-space: pre-wrap }
form { margin-block-end: 1em }
b, strong { font-weight: bolder }
code, kbd, samp, tt { font-family: monospace }
big { font-size: larger }
small, sub, sup { font-size: smaller }
sub { vertical-align: sub } sup { vertical-align: super }
sub, sup { line-height: normal }
ruby { display: ruby } rt { display: ruby-text; font-size: 50%; text-align: center; line-height: normal }
:link { color: LinkText } :visited { color: VisitedText } :any-link:active { color: ActiveText }
:any-link { text-decoration: underline; cursor: pointer }
mark { background: yellow; color: black }
abbr[title], acronym[title] { text-decoration: dotted underline }
ins, u { text-decoration: underline } del, s, strike { text-decoration: line-through }
q::before { content: open-quote } q::after { content: close-quote }
nobr { white-space: nowrap } nobr wbr { white-space: normal }
br[clear=left i] { clear: left } br[clear=right i] { clear: right } br[clear=all i], br[clear=both i] { clear: both }
[dir=ltr i] { direction: ltr } [dir=rtl i] { direction: rtl }
bdo[dir] { unicode-bidi: isolate-override } bdi, [dir] { unicode-bidi: isolate }
h1, h2, h3, h4, h5, h6 { font-weight: bold }
h1 { margin-block: 0.67em; font-size: 2em } h2 { margin-block: 0.83em; font-size: 1.5em } h3 { margin-block: 1em; font-size: 1.17em }
h4 { margin-block: 1.33em; font-size: 1em } h5 { margin-block: 1.67em; font-size: 0.83em } h6 { margin-block: 2.33em; font-size: 0.67em }
li { display: list-item; text-align: match-parent }
summary { display: list-item; list-style: disclosure-closed inside } details[open] > summary { list-style-type: disclosure-open }
details:not([open]) > :not(summary) { display: none }
dir, dl, menu, ol, ul { margin-block: 1em }
:is(dir, dl, menu, ol, ul) :is(dir, dl, menu, ol, ul) { margin-block: 0 }
dd { margin-inline-start: 40px } dir, menu, ol, ul { padding-inline-start: 40px }
ol, ul, menu, dir { counter-reset: list-item } li { counter-increment: list-item }
ol { list-style-type: decimal } dir, menu, ul { list-style-type: disc }
:is(dir, menu, ol, ul) :is(dir, menu, ul) { list-style-type: circle }
:is(dir, menu, ol, ul) :is(dir, menu, ol, ul) :is(dir, menu, ul) { list-style-type: square }
table { display: table; box-sizing: border-box; border-spacing: 2px; border-collapse: separate; text-indent: initial }
caption { display: table-caption; text-align: center }
colgroup { display: table-column-group } col { display: table-column }
thead { display: table-header-group; vertical-align: middle } tbody { display: table-row-group; vertical-align: middle } tfoot { display: table-footer-group; vertical-align: middle }
table > tr { vertical-align: middle } tr { display: table-row; vertical-align: inherit }
td, th { display: table-cell; vertical-align: inherit; padding: 1px } th { font-weight: bold; text-align: -webkit-center }
thead, tbody, tfoot, tr { border-color: inherit }
:is(table, thead, tbody, tfoot, tr) > form { display: none !important }
input, select, button, textarea, meter, progress { appearance: auto; display: inline-block; letter-spacing: initial; word-spacing: initial; line-height: normal; text-transform: initial; text-indent: initial; text-shadow: initial; text-align: initial; font: 13.333px system-ui; color: FieldText; margin: 0; box-sizing: border-box }
input, textarea { background: Field; border: 2px inset #767676; padding: 1px 2px; cursor: text }
select { background: Field; border: 1px solid #767676; border-radius: 4px; padding: 0 18px 0 4px; white-space: pre }
textarea { white-space: pre-wrap; padding: 2px; font-family: monospace; border-width: 1px; border-style: solid }
button, input:is([type=reset i], [type=button i], [type=submit i], [type=file i]) { text-align: center; background: ButtonFace; color: ButtonText; border: 2px outset ButtonBorder; padding: 1px 6px; cursor: default }
input:is([type=radio i], [type=checkbox i]) { width: 13px; height: 13px; padding: 0; margin: 3px 3px 3px 4px; border: 1px solid #767676; cursor: default }
input[type=radio i] { border-radius: 50%; margin: 3px 3px 0 5px } input[type=image i] { border: none; padding: 0; background: none; cursor: pointer }
input[type=range i] { width: 129px; height: 16px; border: none; padding: 0; margin: 2px } input[type=color i] { width: 50px; height: 27px }
:is(button, input, select, textarea):disabled { color: GrayText; cursor: default }
meter { width: 5em; height: 1em; vertical-align: -0.2em } progress { width: 10em; height: 1em; vertical-align: -0.2em }
optgroup { font-weight: bolder }
hr { color: gray; border-style: inset; border-width: 1px; margin-block: 0.5em; margin-inline: auto; overflow: hidden }
fieldset { margin-inline: 2px; border: 2px groove ThreeDFace; padding: 0.35em 0.625em 0.75em; min-inline-size: min-content }
legend { padding-inline: 2px }
iframe { border: 2px inset } video { object-fit: contain } noscript { display: inline }
img:is([sizes=auto i]) { contain: size }
@layer hints {
 table[align=left i], img[align=left i], object[align=left i], iframe[align=left i] { float: left } table[align=right i], img[align=right i], object[align=right i], iframe[align=right i] { float: right }
 table[align=center i] { margin-inline: auto } caption[align=bottom i] { caption-side: bottom }
 :is(p, h1, h2, h3, h4, h5, h6)[align=left i] { text-align: left } :is(p, h1, h2, h3, h4, h5, h6)[align=right i] { text-align: right } :is(p, h1, h2, h3, h4, h5, h6)[align=center i] { text-align: center } :is(p, h1, h2, h3, h4, h5, h6)[align=justify i] { text-align: justify }
 center, :is(div, thead, tbody, tfoot, tr, td, th):is([align=center i], [align=middle i]) { text-align: -webkit-center }
 :is(div, thead, tbody, tfoot, tr, td, th)[align=left i] { text-align: -webkit-left } :is(div, thead, tbody, tfoot, tr, td, th)[align=right i] { text-align: -webkit-right } :is(div, thead, tbody, tfoot, tr, td, th)[align=justify i] { text-align: justify }
 :is(thead, tbody, tfoot, tr, td, th)[valign=top i] { vertical-align: top } :is(thead, tbody, tfoot, tr, td, th)[valign=middle i] { vertical-align: middle } :is(thead, tbody, tfoot, tr, td, th)[valign=bottom i] { vertical-align: bottom } :is(thead, tbody, tfoot, tr, td, th)[valign=baseline i] { vertical-align: baseline }
 td[nowrap], th[nowrap] { white-space: nowrap }
 img[align=top i], input[align=top i] { vertical-align: top } img:is([align=middle i], [align=center i], [align=absmiddle i]) { vertical-align: middle }
 table:is([rules=none i], [rules=groups i], [rules=rows i], [rules=cols i], [rules=all i]) { border-style: hidden; border-collapse: collapse }
 table[border]:not([border='0']) { border-style: outset } table[border]:not([border='0']) > tr > :is(td, th), table[border]:not([border='0']) > :is(thead, tbody, tfoot) > tr > :is(td, th) { border-width: 1px; border-style: inset }
 table[rules=all i] > tr > :is(td, th), table[rules=all i] > :is(thead, tbody, tfoot) > tr > :is(td, th) { border-width: 1px; border-style: solid; border-color: black }
 table[rules=cols i] > tr > :is(td, th), table[rules=cols i] > :is(thead, tbody, tfoot) > tr > :is(td, th) { border-width: 1px; border-block-style: none; border-inline-style: solid; border-color: black }
 table[rules=rows i] > tr, table[rules=rows i] > :is(thead, tbody, tfoot) > tr { border-block-width: 1px; border-block-style: solid }
 table[frame=box i], table[frame=border i] { border-style: outset } table[frame=void i] { border-style: hidden } table[frame=hsides i] { border-style: outset hidden } table[frame=vsides i] { border-style: hidden outset }
 ol[type='1'], li[type='1'] { list-style-type: decimal } ol[type=a s], li[type=a s] { list-style-type: lower-alpha } ol[type=A s], li[type=A s] { list-style-type: upper-alpha } ol[type=i s], li[type=i s] { list-style-type: lower-roman } ol[type=I s], li[type=I s] { list-style-type: upper-roman }
 ul[type=none i], li[type=none i] { list-style-type: none } ul[type=disc i], li[type=disc i] { list-style-type: disc } ul[type=circle i], li[type=circle i] { list-style-type: circle } ul[type=square i], li[type=square i] { list-style-type: square }
 hr[align=left i] { margin-left: 0; margin-right: auto } hr[align=right i] { margin-left: auto; margin-right: 0 } hr[color], hr[noshade] { border-style: solid }
 textarea[wrap=off i] { white-space: pre }
}
")
(defvar *quirks-text* "table { font-weight: initial; font-style: initial; font-variant: initial; font-size: initial; line-height: initial; white-space: initial; text-align: initial } input:not([type=image i]), textarea { box-sizing: border-box } form { margin-block-end: 1em }")
(defvar *browser-sheet* nil) (defvar *quirks-sheet* nil)
(defun browser-sheet () (or *browser-sheet* (setq *browser-sheet* (let ((*unknown* nil) (*join* nil)) (make-sheet *browser-text* :origin :browser)))))
(defun quirks-sheet () (or *quirks-sheet* (setq *quirks-sheet* (make-sheet *quirks-text* :origin :browser))))

;;;; Attributes that say how something looks
(defun whole-of (s)				;a number at the start, as the standard's rules have it; NIL if there's none
  (if s (let* ((a (position-if-not #'(lambda (c) (or (blank-p c) (eql c #\Return))) s)) (a (if (and a (eql (char s a) #\+)) (1+ a) a)) (e (if a (or (position-if-not #'digit-p s :start a) (length s)) nil))) (if (and a (> e a)) (min 1000000 (parse-integer s :start a :end e)) nil)) nil))
(defun dimension-of (s &optional not-zero)	;"50%" or "12.5": a value, or NIL
  (let* ((n (whole-of s)))
    (if (null n) nil
      (let* ((a (position-if #'digit-p s)) (e (or (position-if-not #'digit-p s :start a) (length s))) (x n))
	(if (and (< (1+ e) (length s)) (eql (char s e) #\.) (digit-p (char s (1+ e)))) (let* ((f (or (position-if-not #'digit-p s :start (1+ e)) (length s))) (d (min (- f e 1) 6))) (setq x (+ n (/ (parse-integer s :start (1+ e) :end (+ e 1 d)) (float (expt 10 d) 1.0f0))) e f)))
	(if (and not-zero (zerop x)) nil (if (and (< e (length s)) (eql (char s e) #\%)) (cons :percent x) (cons :px x)))))))
(defun old-color (s)				;any text at all is some color here: "the rules for parsing a legacy color value"
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s)))
    (cond ((string= s "") nil) ((string-equal s "transparent") nil)
	  ((let ((w (gethash (string-downcase s) *words*))) (and w (gethash w *color-names*) (a-color (car (parse-values s))))))
	  ((and (= (length s) 4) (eql (char s 0) #\#) (hex-color (subseq s 1))))
	  (t (let* ((s (if (> (length s) 128) (subseq s 0 128) s)) (s (if (eql (char s 0) #\#) (subseq s 1) s)) (l (map 'list #'(lambda (c) (if (and (< (char-code c) 128) (digit-char-p c 16)) c #\0)) s)))
	       (loop (if (and l (= 0 (mod (length l) 3))) (return) (setq l (append l '(#\0)))))
	       (let* ((n (floor (length l) 3)) (parts (list (subseq l 0 n) (subseq l n (* 2 n)) (nthcdr (* 2 n) l))))
		 (if (> n 8) (setq parts (mapcar #'(lambda (p) (nthcdr (- n 8) p)) parts) n 8))
		 (loop (if (and (> n 2) (every #'(lambda (p) (eql (car p) #\0)) parts)) (setq parts (mapcar #'cdr parts) n (1- n)) (return)))
		 (let ((v (mapcar #'(lambda (p) (parse-integer (coerce (subseq p 0 (min n 2)) 'string) :radix 16)) parts))) (new-color :rgb (first v) (second v) (third v) 1))))))))
;;; In a drawing nearly everything may be said by an attribute as well as by a style
(defvar *drawing-hints* (let ((h (make-hash-table :test 'equal))) (dolist (n '("fill" "stroke" "stroke-width" "stop-color" "fill-opacity" "stroke-opacity" "stop-opacity" "fill-rule" "clip-rule" "stroke-linecap" "stroke-linejoin" "stroke-miterlimit" "text-anchor" "dominant-baseline" "stroke-dasharray" "stroke-dashoffset" "color" "opacity" "visibility" "display" "font-family" "font-size" "font-weight" "font-style" "letter-spacing" "word-spacing") h) (setf (gethash n h) t))))
(defun drawing-hints (e)
  (let ((out nil) (outer (let ((p (parent-element e))) (and (string= (element-name e) "svg") (not (and p (eq (element-space p) :svg)))))))
    (dolist (a (attributes e) out)
      (let* ((name (car a)) (size (and outer (member name '("width" "height") :test #'string=))))
	(if (or size (gethash name *drawing-hints*))
	  (let* ((p (gethash name *properties*)) (l (no-spaces (parse-values (cdr a)))) (n (and l (null (cdr l)) (or size (member name '("font-size" "letter-spacing" "word-spacing") :test #'string=)) (a-number (car l)))) (v (if n (if (and size (< n 0)) nil (cons :px n)) (if (among l '(:inherit :initial :unset)) nil (funcall (property-reader p) l))))) (if (and v (property-index p)) (push (cons (property-index p) v) out))))))))
(defun hints-of (e)				;((place . value) ...)
  (if (eq (element-space e) :svg) (return-from hints-of (if (attributes-p e) (drawing-hints e) nil)))
  (let ((tag (element-tag e)) (out nil))
    (if (or (null tag) (null (attributes-p e))) (if (member tag '(:td :th)) (cell-hints e nil) nil)
      (macrolet ((put (name form) `(let ((v ,form)) (if v (push (cons ,(place-named name) v) out)))) (at (name) `(attribute e ,name)))
	(flet ((dots (s) (let ((n (whole-of s))) (if n (cons :px n) nil))) (color (s) (if s (old-color s) nil)) (picture (s) (if (and s (string/= s "")) (list (list :url (if *join* (funcall *join* s) s))) nil)))
	  (case tag
	    ((:td :th :tr :thead :tbody :tfoot :table)
	     (put "background-color" (color (at "bgcolor"))) (put "background-image" (picture (at "background")))
	     (put "height" (dimension-of (at "height") (member tag '(:td :th)))) (if (member tag '(:table :td :th)) (put "width" (dimension-of (at "width") t)))
	     (if (eq tag :table)
	       (progn (let ((s (dots (at "cellspacing")))) (put "border-spacing" (if s (list s s) nil)))
		      (let ((b (at "border"))) (if b (let ((w (or (dots b) '(:px . 1)))) (put "border-top-width" w) (put "border-right-width" w) (put "border-bottom-width" w) (put "border-left-width" w))))
		      (let ((c (color (at "bordercolor")))) (put "border-top-color" c) (put "border-right-color" c) (put "border-bottom-color" c) (put "border-left-color" c))))
	     (if (member tag '(:td :th)) (setq out (cell-hints e out))))
	    (:col (put "width" (dimension-of (at "width"))))
	    (:body (put "background-color" (color (at "bgcolor"))) (put "background-image" (picture (at "background"))) (put "color" (color (at "text")))
	     (let ((y (dots (or (at "marginheight") (at "topmargin")))) (x (dots (or (at "marginwidth") (at "leftmargin"))))) (put "margin-top" y) (put "margin-bottom" y) (put "margin-left" x) (put "margin-right" x)))
	    (:font (put "color" (color (at "color"))) (put "font-family" (if (at "face") (read-families (parse-values (at "face"))) nil)) (put "font-size" (font-size-of (at "size"))))
	    (:hr (put "width" (dimension-of (at "width"))) (put "color" (color (at "color"))) (let ((n (whole-of (at "size")))) (if n (if (or (at "color") (at "noshade")) (let ((w (cons :px (/ n 2.0)))) (put "border-top-width" w) (put "border-bottom-width" w)) (if (= n 1) (put "border-bottom-width" '(:px . 0)) (put "height" (cons :px (max 0 (- n 2)))))))))
	    ((:img :object :embed :iframe :video :input :canvas)
	     (if (or (not (eq tag :input)) (equalp (at "type") "image"))
	       (let ((w (dimension-of (at "width"))) (h (dimension-of (at "height"))))
		 (if (not (eq tag :canvas)) (progn (put "width" w) (put "height" h)))
		 (if (and w h (member tag '(:img :video :canvas :input)) (eq (car w) :px) (eq (car h) :px) (> (cdr w) 0) (> (cdr h) 0)) (put "aspect-ratio" (list t (/ (float (cdr w) 1.0f0) (cdr h)))))
		 (let ((x (dimension-of (at "hspace"))) (y (dimension-of (at "vspace")))) (put "margin-left" x) (put "margin-right" x) (put "margin-top" y) (put "margin-bottom" y))
		 (let ((b (whole-of (at "border")))) (if (and b (> b 0) (not (eq tag :iframe))) (let ((w (cons :px b))) (put "border-top-width" w) (put "border-right-width" w) (put "border-bottom-width" w) (put "border-left-width" w) (put "border-top-style" :solid) (put "border-right-style" :solid) (put "border-bottom-style" :solid) (put "border-left-style" :solid))))
		 (if (and (eq tag :iframe) (at "frameborder") (eql 0 (or (whole-of (at "frameborder")) 0))) (progn (put "border-top-width" '(:px . 0)) (put "border-right-width" '(:px . 0)) (put "border-bottom-width" '(:px . 0)) (put "border-left-width" '(:px . 0)))))))
	    (:ol (let ((n (signed-of (at "start")))) (if (or n (at "reversed")) (put "counter-reset" (list (cons "list-item" (if (at "reversed") (+ (or n (count-items e)) 1) (1- n))))))))
	    (:li (let ((n (signed-of (at "value")))) (if n (put "counter-set" (list (cons "list-item" n))))))
	    (:marquee (put "background-color" (color (at "bgcolor"))) (put "width" (dimension-of (at "width"))) (put "height" (dimension-of (at "height"))))
	    (t nil))
	  out)))))
(defun attributes-p (e) (attributes e))
(defun signed-of (s) (if s (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s)) (minus (and (> (length s) 0) (eql (char s 0) #\-))) (n (whole-of (if minus (subseq s 1) s)))) (if (and n minus) (- n) n)) nil))
(defun count-items (e) (let ((n 0)) (do-children (c e n) (if (and (element-p c) (eq (element-tag c) :li)) (incf n)))))
(defun cell-hints (e out)			;the table's CELLPADDING is its cells'
  (let ((p (parent-element e)) (k 0)) (loop (if (or (null p) (eq (element-tag p) :table) (> (incf k) 3)) (return)) (setq p (parent-element p)))
    (let ((n (if (and p (eq (element-tag p) :table)) (whole-of (attribute p "cellpadding")) nil))) (if n (let ((v (cons :px n))) (list* (cons (place-named "padding-top") v) (cons (place-named "padding-right") v) (cons (place-named "padding-bottom") v) (cons (place-named "padding-left") v) out)) out))))
(defun font-size-of (s)				;1 to 7, or +2
  (if (null s) nil
    (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s)) (sign (if (and (> (length s) 0) (member (char s 0) '(#\+ #\-))) (char s 0) nil)) (n (whole-of (if sign (subseq s 1) s))))
      (if (null n) nil (let ((n (case sign (#\+ (+ 3 n)) (#\- (- 3 n)) (t n)))) (svref '#(:x-small :small :medium :large :x-large :xx-large :xxx-large) (1- (max 1 (min 7 n)))))))))

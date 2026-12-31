;;; Selectors and texts: our own page, and what each selector should find in it, by the elements' ids. Ours.
(defpackage "SEARCH-TESTS" (:use "COMMON-LISP" "WEB-DOCUMENT")) (in-package "SEARCH-TESTS")
(defvar *page* "<!DOCTYPE html><html id=html lang=en><head id=head><title id=title> A  small
 page </title><style id=style>p { x }</style></head><body id=body class='One two'><div id=d1 class='box big'><p id=p1>First <a id=a1 href='/x.html' rel='next me'>link</a></p><p id=p2 class=big>Second</p><!-- c --><p id=p3></p><span id=s1 lang=fr-CA>oui</span></div>
<div id=d2><ul id=u1><li id=l1>1<li id=l2 class=on>2<li id=l3>3<li id=l4 class=on>4<li id=l5>5</ul><a id=a2 name=here>anchor</a></div><form id=f1><fieldset id=fs disabled><legend id=lg><input id=i1></legend><input id=i2 type=checkbox checked><select id=se><option id=o1>a<option id=o2 selected>b</select></fieldset><input id=i3 required></form><svg id=sv viewBox='0 0 1 1'><linearGradient id=lgr></linearGradient></svg></body></html>")
(defvar *wanted* '(("p" "p1 p2 p3") ("P" "p1 p2 p3") ("#p2" "p2") (".big" "d1 p2") ("p.big" "p2") (".box.big" "d1") (".one" "") (".One" "body") ("div p" "p1 p2 p3") ("body > p" "") ("div > p" "p1 p2 p3") ("p + p" "p2 p3") ("p ~ span" "s1") ("a, span" "a1 s1 a2")
  ("[href]" "a1") ("a[href='/x.html']" "a1") ("[href^='/x']" "a1") ("[href$=html]" "a1") ("[href*=\".h\"]" "a1") ("[href*='']" "") ("[rel~=me]" "a1") ("[lang|=fr]" "s1") ("[lang|=f]" "") ("[href='/X.HTML' i]" "a1") ("[href='/X.HTML']" "")
  (":root" "html") ("li:first-child" "l1") ("li:last-child" "l5") ("li:nth-child(2n+1)" "l1 l3 l5") ("li:nth-child(odd)" "l1 l3 l5") ("li:nth-child(even)" "l2 l4") ("li:nth-child(3)" "l3") ("li:nth-child(-n+2)" "l1 l2") ("li:nth-child( 2n + 2 )" "l2 l4") ("li:nth-last-child(2)" "l4") ("li:nth-child(2 of .on)" "l4")
  ("span:first-of-type" "s1") ("p:nth-of-type(2)" "p2") ("p:nth-last-of-type(1)" "p3") ("span:only-of-type" "s1") ("p:empty" "p3") ("li:not(.on)" "l1 l3 l5") ("li:not(.on, #l1)" "l3 l5") (":is(p, li).big" "p2") (":where(p) > a" "a1") ("div:has(> ul)" "d2") ("div:has(a[href])" "d1") ("p:has(+ span)" "p3") ("p:has(~ .big)" "p1") ("div:has(> li)" "")
  ("a:link" "a1") (":checked" "i2 o2") (":disabled" "fs i2 se") ("input:enabled" "i1 i3") (":required" "i3") ("span:lang(fr)" "s1") ("a:hover" "") ("#sv [id]" "lgr") ("linearGradient" "lgr") ("#\\70 1" "p1") ("html body #d1 p a" "a1") ("*" 34)))
(defvar *wrong* '("" "," "p," "p >" "> p" "p > > a" "[" "[a=" "[a=]" "a:nonsense" ":nth-child(x)" ":not(" "p p)" "#" "." "p::before(" "!" "a b , , c"))
(defun ids (l) (format nil "~{~A~^ ~}" (mapcar #'(lambda (e) (attribute e "id")) l)))
(defvar *counts* nil) (defvar *good* 0) (defvar *all* 0)
(defun right (x &rest what) (incf *all*) (if x (incf *good*) (format t "~&WRONG ~{~S ~}~%" what)))
(defun searching ()
 (setq *good* 0 *all* 0)
 (let ((d (read-html *page*)) (all 0))
  (do-nodes (n d) (if (web-document::element-p n) (incf all)))
  (loop for (s want) in *wanted* do (let ((got (handler-case (select s d) (error (e) (format nil "~A" e))))) (right (if (stringp got) nil (if (stringp want) (string= (ids got) want) (= (length got) all))) s want (if (stringp got) got (ids got)))
				      (if (consp got) (right (eq (select-first s d) (car got)) s :first))))
  (dolist (s *wrong*) (right (handler-case (progn (parse-selector s) nil) (selector-error () t)) s :should-be-wrong))
  (right (string= (node-text (select-first "title" d) :tidy t) "A small page") :title) (right (string= (document-title d) "A small page") :title-2 (document-title d))
  (right (string= (node-text (select-first "#d1" d) :tidy t) (format nil "First link~%Second~%oui")) :tidy (node-text (select-first "#d1" d) :tidy t)) (right (string= (node-text (select-first "#p1" d)) "First link") :text)
  (right (string= (ids (list (closest (select-first "#a1" d) "div"))) "d1") :closest) (right (eq (element-by-id d "l3") (select-first "#l3" d)) :by-id) (right (matches (select-first "#l2" d) "ul > .on") :matches)
  (right (equal (mapcar #'(lambda (s) (web-document::selector-weight s)) (parse-selector "p.a#b, li:not(.x #y), :where(#a) b, a::before")) '(1001001 1001001 1 2)) :weights (mapcar #'(lambda (s) (web-document::selector-weight s)) (parse-selector "p.a#b, li:not(.x #y), :where(#a) b, a::before")))
  (let ((d (read-html "<p class=Big id=X>"))) (right (and (select ".big" d) (select "#x" d)) :old-pages))	;no doctype: any case
  ;; what's changed by hand
  (let* ((e (make-element "p")) (b (document-body d))) (setf (attribute e "class") "new") (append-node e b) (append-node (make-text "hello") e) (right (equal (html-text e) "<p class=\"new\">hello</p>") :made (html-text e)) (right (eq (car (last (select "p" d))) e) :added) (remove-node e) (right (null (select ".new" d)) :removed)))
 (setq *counts* (list (list "selectors and texts" *good* *all*))))

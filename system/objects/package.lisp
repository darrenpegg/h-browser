;;; -*- Mode: Lisp; Package: WEB-OBJECTS -*-
;;; What a page's scripts see: the document's nodes, events, and the rest, as the standards describe them. It stands on the document and style layers and the script engine. What it needs of the world outside, such as a network or a window's size, whoever makes a realm hands in; so it runs without a window, too. Ours.
(defpackage "WEB-OBJECTS" (:use "COMMON-LISP" "WEB-DOCUMENT")
  (:export #:make-realm #:realm #:realm-engine #:realm-document #:run-page-script #:fire-event #:run-timers #:next-timer #:run-tasks #:mirror #:add-task #:begin-page #:feed-page #:end-page #:show-document #:media-changed #:look-around))
(in-package "WEB-OBJECTS")
(defvar *interfaces* nil) (defvar *dictionaries* nil) (defvar *enums* nil) (defvar *named-types* nil) (defvar *callbacks* nil)	;the standards' tables, from interfaces.lisp

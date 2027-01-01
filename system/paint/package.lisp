;;; -*- Mode: Lisp; Package: WEB-PAINT -*-
;;; What a laid out page looks like, as a flat list of simple marks; and one that draws such a list by itself, for tests. Uses WEB-DOCUMENT, WEB-STYLE and WEB-LAYOUT. Ours.
(defpackage "WEB-PAINT" (:use "COMMON-LISP" "WEB-DOCUMENT" "WEB-STYLE" "WEB-LAYOUT")
  (:shadow #:text)
  (:shadowing-import-from "WEB-LAYOUT" #:line)
  (:export #:paint-page #:*picture-of* #:picture-wide #:picture-high #:make-picture #:picture #:picture-data #:picture-drawing #:picture-of-drawing #:picture-told #:picture-filling #:drawing-in-page #:*drawing-at* #:drawing-tree #:size-in-page #:*picture-room*
    #:mark #:mark-kind #:mark-left #:mark-top #:mark-right #:mark-bottom #:mark-color #:mark-data #:mark-clip #:mark-fixed #:mark-radii #:spot #:spot-left #:spot-top #:spot-right #:spot-bottom #:spot-element #:spot-name #:spot-fixed
    #:draw-marks #:make-canvas #:canvas #:canvas-wide #:canvas-high #:canvas-dots #:*letter-shape*
    #:page-font-finder #:view #:make-view #:view-marks #:view-spots #:view-wide #:view-high #:view-scale #:view-scaled #:draw-view #:prepare-view #:forget-view #:dot))

;;; -*- Mode: Lisp; Package: WEB-LAYOUT -*-
;;; Where everything on a page goes. Takes a document whose elements have their styles, and gives boxes with places and lines of text. Uses WEB-DOCUMENT, WEB-STYLE and Heartwood's UNICODE. Ours.
(defpackage "WEB-LAYOUT" (:use "COMMON-LISP" "WEB-DOCUMENT" "WEB-STYLE")
  (:shadow #:text)
  (:export
    ;; what's asked of whoever uses it
    #:*instead* #:*find-font* #:*picture-size* #:make-font #:font #:font-handle #:font-ascent #:font-descent #:font-size #:advance #:make-word #:word-wides #:word-wide #:word-glyphs #:plain-letter-p #:line-alone
    ;; a page laid out
    #:lay-out-page #:forget-box #:page #:page-root #:page-wide #:page-high #:page-boxes #:page-fixed
    ;; its boxes
    #:box #:box-element #:box-style #:box-kind #:box-x #:box-y #:box-wide #:box-high #:box-children #:box-lines #:box-parent #:box-part #:box-marker #:box-placed #:box-shift-x #:box-shift-y #:box-inside #:box-scroll-wide #:box-scroll-high #:box-scroll-x #:box-scroll-y #:box-edges #:box-table
    #:line #:line-x #:line-y #:line-wide #:line-high #:line-baseline #:line-pieces
    #:piece #:piece-kind #:piece-style #:piece-x #:piece-y #:piece-wide #:piece-high #:piece-text #:piece-start #:piece-end #:piece-box #:piece-font #:piece-extra #:piece-element #:piece-first #:piece-last #:piece-baseline #:piece-places #:piece-level #:piece-words #:piece-item #:item-parent #:item-style
    #:marker #:marker-text #:marker-x #:marker-y #:marker-font #:marker-style #:marker-kind
    #:dots #:units #:print-boxes))

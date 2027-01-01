;;; -*- Mode: Lisp; Package: WEB-STYLE -*-
;;; Style sheets: read, their values understood, and which of them holds for each element. Uses WEB-DOCUMENT and nothing else of the browser's. Ours.
(defpackage "WEB-STYLE" (:use "COMMON-LISP" "WEB-DOCUMENT")
  (:export
    ;; the syntax: any text of CSS as rules, declarations and values
    #:parse-sheet #:parse-rule #:parse-contents #:parse-declarations #:parse-values #:commas
    #:rule #:rule-name #:rule-prelude-values #:rule-prelude-text #:parse-rules #:rule-values #:setting #:setting-name #:setting-value #:setting-important
    #:part #:part-kind #:part-text #:part-number #:part-word #:part-content #:an+b
    ;; values
    ;; sheets, and what an element comes to
    #:make-sheet #:sheets-of #:*join* #:sheet-imports #:sheet-fonts #:make-styler #:styler-fonts #:nearest-faces #:read-web-face #:make-web-face #:web-face #:web-face-family #:web-face-sources #:web-face-light #:web-face-heavy #:web-face-slanted #:web-face-narrow #:web-face-broad #:web-face-ranges #:web-face-ascent #:web-face-descent #:web-face-gap #:in-ranges-p #:styler-wide #:style-document #:style-element #:element-style #:style-value #:style-before #:style-after #:style-parent #:style-inline #:style-marker #:style-first-letter #:style-first-line #:style-text #:media-holds #:*letters* #:*unknown* #:*join*
    #:color #:color-p #:parse-color #:color-parts #:color-number #:resolve))

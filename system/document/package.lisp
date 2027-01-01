;;; -*- Mode: Lisp; Package: WEB-DOCUMENT -*-
;;; HTML, read to a tree, searched, changed and written again. It stands alone: plain Common Lisp that uses nothing else of the browser's, nor of Heartwood's. Ours.
(defpackage "WEB-DOCUMENT" (:use "COMMON-LISP")
  (:export
    ;; reading
    #:read-html #:read-html-part #:make-reader #:feed #:finish #:reader-document #:reader-errors
    ;; from octets to characters
    #:decode #:find-encoding #:guess-encoding
    ;; nodes
    #:node #:branch #:document #:fragment #:element #:text #:comment #:processing #:doctype
    #:node-parent #:node-next #:node-previous #:node-first #:node-last #:children #:do-children #:do-nodes #:node-document
    #:document-mode #:document-encoding #:root-element #:document-head #:document-body #:document-title
    #:slot-named #:custom #:make-custom #:custom-state #:custom-is #:custom-definition #:custom-queue #:custom-states #:custom-control #:custom-internals #:element-custom #:element-kind-name-p
    #:element-name #:element-space #:element-tag #:element-contents #:attribute #:attributes #:remove-attribute #:has-class
    #:data #:processing-target #:doctype-name #:doctype-public #:doctype-system
    ;; changing
    #:make-document #:make-element #:make-text #:make-comment #:insert-node #:append-node #:remove-node #:copy-node
    ;; searching, and what's in it
    #:select #:select-first #:matches #:closest #:parse-selector #:selector-error #:element-by-id #:node-text
    ;; for a layer that has many selectors at once
    #:element-p #:text-p #:parent-element #:element-note #:element-laid #:selector-compounds #:selector-weight #:compound-name #:compound-any-case #:compound-ids #:compound-classes #:compound-tests #:compound-met #:compound-part #:compound-link #:fits-all #:quirky #:*quirks* #:*plain-tests*
    ;; for a layer that gives scripts the tree
    #:document-p #:fragment-p #:leaf-p #:comment-p #:processing-p #:doctype-p #:node-p #:branch-p #:node-mirror #:node-top #:document-kind #:document-aim #:*state-of* #:state-of #:fragment-host #:shadow-root-p #:shadow-root-mode #:shadow-root-focus #:new-shadow-root #:element-shadow #:whole-top #:slot-of #:slotted #:shown-children #:shown-parent #:compound-host #:compound-slotted #:*host* #:*scope* #:name #:name-text #:name-foreign #:node-attributes #:node-name #:node-space #:blank-p
    ;; writing
    #:html-text #:write-html #:print-tree))

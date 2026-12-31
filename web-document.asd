;;; For another Common Lisp: (asdf:load-asd "/…/h-browser/web-document.asd") (asdf:load-system "web-document"), then (web-document:read-html "<p>hello"). MIT.
(defsystem "web-document" :description "HTML read to a tree, searched with CSS's selectors, changed and written, after the WHATWG's standard" :license "MIT" :version "0.1" :serial t :pathname "system/document/"
  :components ((:file "package") (:file "names") (:file "nodes") (:file "entities") (:file "tokens") (:file "tree") (:file "encodings") (:file "characters") (:file "search") (:file "write")))

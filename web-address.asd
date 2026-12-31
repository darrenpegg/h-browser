;;; For another Common Lisp: (asdf:load-asd "/…/h-browser/web-address.asd") (asdf:load-system "web-address"), then (web-address:parse-address "../a.html" "https://example.com/b/"). MIT.
(defsystem "web-address" :description "The web's addresses (URLs), after the WHATWG's standard" :license "MIT" :version "0.1" :components ((:file "system/address/address")))

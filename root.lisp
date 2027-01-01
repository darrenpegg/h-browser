(apps:define-root "h-browser"
  :version "0.1"
  :heartwood "0.1"
  :needs ("h-script")
  :files ("system/address/address.lisp" "system/document/package.lisp" "system/document/names.lisp" "system/document/nodes.lisp" "system/document/entities.lisp" "system/document/tokens.lisp" "system/document/tree.lisp"
	  "system/document/encodings.lisp" "system/document/characters.lisp" "system/document/search.lisp" "system/document/write.lisp"
	  "system/style/package.lisp" "system/style/syntax.lisp" "system/style/numbers.lisp" "system/style/color-names.lisp" "system/style/color.lisp"
	  "system/style/property.lisp" "system/style/properties.lisp" "system/style/fonts.lisp" "system/style/sheet.lisp" "system/style/cascade.lisp" "system/style/html.lisp"
	  "system/layout/package.lisp" "system/layout/kept.lisp" "system/layout/boxes.lisp" "system/layout/lines.lisp" "system/layout/blocks.lisp" "system/layout/tables.lisp" "system/layout/flex.lisp" "system/layout/grid.lisp" "system/layout/page.lisp"
	  "system/paint/package.lisp" "system/paint/marks.lisp" "system/paint/drawings.lisp" "system/paint/canvas.lisp" "system/paint/screen.lisp" "system/paint/changes.lisp"
	  "system/objects/package.lisp" "system/objects/interfaces.lisp" "system/objects/binding.lisp" "system/objects/events.lisp" "system/objects/nodes.lisp" "system/objects/elements.lisp" "system/objects/ranges.lisp"
	  "system/objects/html.lisp" "system/objects/custom.lisp" "system/objects/styles.lisp" "system/objects/web.lisp" "system/objects/streams.lisp" "system/objects/sockets.lisp" "system/objects/frames.lisp" "system/objects/window.lisp" "system/objects/watch.lisp" "system/objects/fonts.lisp"
	  "system/store/store.lisp" "system/net/cookies.lisp" "system/net/caching.lisp" "system/net/net.lisp" "system/net/socket.lisp" "system/page/page.lisp" "system/page/translating.lisp" "system/page/scripts.lisp"))

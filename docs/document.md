---
title: Reading HTML
about: The document layer, WEB-DOCUMENT, for the browser or for any program that wants something out of a page.
kind: guide
order: 2
files: system/document/package.lisp system/document/names.lisp system/document/nodes.lisp system/document/entities.lisp system/document/tokens.lisp system/document/tree.lisp system/document/encodings.lisp system/document/characters.lisp system/document/search.lisp system/document/write.lisp
---

# Reading HTML

`WEB-DOCUMENT` turns HTML into a tree, as browsers do: whatever's broken is repaired in the way the standard says, so nothing is ever refused. You can search the tree with CSS's selectors, take its text, change it and write it again.

It stands alone. It uses nothing but Common Lisp: none of the browser's other layers, and nothing of Heartwood's. In another Lisp:

```text
(asdf:load-asd "/path/to/h-browser/web-document.asd")
(asdf:load-system "web-document")
```

## Getting something out of a page

```lisp
(defvar *page* (web-document:read-html "<title>Fruit</title><ul id=l><li class=red>Apple <b>1</b><li>Pear <b>2</b></ul><a href='/more'>More"))
(web-document:document-title *page*)                                       ; => "Fruit"
(mapcar #'web-document:node-text (web-document:select "li b" *page*))      ; => ("1" "2")
(web-document:attribute (web-document:select-first "a[href]" *page*) "href") ; => "/more"
(web-document:node-text (web-document:element-by-id *page* "l") :tidy t)   ; => "Apple 1
                                                                           ;     Pear 2"
```

`read-html` takes a text, or octets as they came from a file or the network. With octets it finds the encoding by itself; `:encoding` is what the server said, if it said something.

| Function | What it gives |
|---|---|
| `(select SELECTOR TOP)` | all elements below TOP that it means, in order |
| `(select-first SELECTOR TOP)` | the first, or NIL |
| `(matches ELEMENT SELECTOR)` | whether it's one |
| `(closest ELEMENT SELECTOR)` | itself or the nearest around it |
| `(node-text NODE)` | the text in it, as it's written; with `:tidy t` as it would be read |
| `(attribute ELEMENT NAME)` | its value or NIL; it can be set with `setf` |
| `(html-text NODE)` | HTML again |

A selector that can't be read gives a `selector-error`. One that's used often can be read once: `(parse-selector "li > b")` gives what all of these take too.

## Walking through the tree

A node is a `document`, `element`, `text`, `comment`, `doctype`, `processing` or `fragment`. `node-parent`, `node-next`, `node-previous`, `node-first` and `node-last` go from one to another; `do-children` goes through a node's own, `do-nodes` through all below it.

```lisp
(let ((n 0)) (web-document:do-nodes (x *page* n) (if (typep x 'web-document:element) (incf n)))) ; => 10
```

## Changing it

```lisp
(let ((li (web-document:make-element "li")))
  (web-document:append-node (web-document:make-text "Plum") li)
  (web-document:append-node li (web-document:element-by-id *page* "l"))
  (length (web-document:select "li" *page*)))                              ; => 3
```

## While it's still coming

A page needn't be there as a whole. `make-reader`, then `feed` with each piece, then `finish`; what's been read so far is in `reader-document`.

```lisp
(let ((r (web-document:make-reader)))
  (web-document:feed r "<p>one<p>tw") (web-document:feed r "o")
  (length (web-document:select "p" (web-document:finish r))))              ; => 2
```

`feed` takes characters. Octets in pieces come with the net layer.

## What isn't there yet

- Encodings with several octets to a character other than UTF-8 and UTF-16: Shift-JIS, EUC, Big5, GB18030.
- Shadow trees written in HTML (a program can make them: `new-shadow-root`, `element-shadow`, `slot-of`, `slotted`, `shown-children`), and which form a control belongs to when it isn't inside one.
- A record of changes, for the layers above.

## How it's tested

`sh tests/fetch.sh` gets the public suites, `sh tests/run.sh` runs them. All of html5lib's tokens and all of web-platform-tests' trees come out right, whole and in pieces, but six that need a script to run. The counts are in `tests/scores.txt`.

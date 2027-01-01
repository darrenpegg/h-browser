---
title: Style, layout and paint
about: From a tree of nodes to a list of what to draw - the three layers, what they hand on, and what they don't know yet.
kind: guide
order: 4
files: system/style/package.lisp system/style/fonts.lisp system/layout/package.lisp system/layout/kept.lisp system/paint/package.lisp system/paint/marks.lisp system/paint/drawings.lisp system/paint/canvas.lisp system/paint/screen.lisp system/paint/changes.lisp
---

# Style, layout and paint

All three are plain Common Lisp but for `screen.lisp`, which draws on Heartwood's screen.

- **Style** (`WEB-STYLE`): `sheets-of` finds a document's sheets, `make-styler` puts them together for a width and height, `style-document` gives each element its computed values, and `style-value` reads one.
- **Layout** (`WEB-LAYOUT`): `lay-out-page` gives a page: boxes with places, and lines of text in pieces. Blocks, floats, tables, flexible boxes, grids and positioned boxes. It asks its user for fonts and pictures' sizes by `*find-font*` and `*picture-size*`.
- **Paint** (`WEB-PAINT`): `paint-page` gives a list of marks in the order they're drawn, and the spots a pointer can meet: links and named places. The marks are drawn either by `canvas.lisp`, into octets, which is what the tests compare, or by `screen.lisp`, on the graphics card.

## Fonts

A page may bring its fonts: `@font-face`, in TrueType, OpenType, WOFF or WOFF2, also those that hold every weight and width in one file. `system/style/fonts.lisp` reads the rules and says which of a family's fonts is nearest to what's asked for (`nearest-faces`).

None is fetched until a letter needs it, and of those that are for some characters only, just the ones that the page's text has. Until it's there, the text is shown with the next font in the list, or one of the system's; then the page is laid out anew. A font from another site is only used if that site allows it, as the standard has it. One that can't be read counts as missing, and the next source is tried.

Not there yet: `size-adjust`, `font-display` (it's always as with `swap`), `font-feature-settings`, `font-synthesis`, color fonts.

## Drawings

SVG is read and drawn by Heartwood (its `docs/drawings.md`), sharp at whatever size it's seen. `system/paint/drawings.lisp` has the browser's side:

- **A file**, in `<img>`, `<object>` or as a background, is a picture that knows its outlines. It needn't say how large it is; `picture-told` says what it does say, and `picture-filling` gives it as it is when it fills a box, since a drawing keeps its proportions as `preserveAspectRatio` has it.
- **An `<svg>` in the page** is written out as a file of its own would be, with the styles that the page's sheets give, `currentColor` and all, and with what it uses from elsewhere in the page or from other files (`<use href="icons.svg#name">`). The same text again is the same drawing, so a change somewhere else costs nothing.

A drawing can't fetch anything itself, runs no scripts, and doesn't move. Not there yet: HTML inside one (`foreignObject`), links and the pointer on its parts, `transform` on the whole, `#xywh` and views in an address.

## When a page changes

A page with scripts changes all the time, a little at a time. Each layer does again only what the change reaches, and falls back to doing all of it when it can't tell.

- **Style:** the styler knows what its rules ask for: classes, IDs, attributes, places among siblings, `:has()`. `effect` says whose style a change can touch, and `style-again` styles those. It also remembers what a selector's earlier parts answered for each element (`*answers*`), so after a change it asks them again and goes on only where an answer is another. A new style sheet styles the whole page anew.
- **Layout:** `kept.lisp` lets `lay-out-page` take over the boxes of elements in which nothing has changed, with the places in them, when it's given the same `stamp` again. The window, the fonts and the answers about pictures must be the same; the page layer makes a new stamp when they aren't. Whatever changes an element calls `forget-box`.
- **Paint:** `changes.lisp` compares a new list of marks with the last one and gives the boxes that differ, up to eight. The window draws those alone, or everything when they cover more than 60% of it.

Several pages are worked on at the same time, each by a process of its own, and a page's first look is a process besides. So nothing that a layer writes while it works may be a global: it's bound by the call, or kept in the page's own objects.

## Tests

`tests/again.lisp`, run by `tests/run.sh`, changes pages by chance and compares what's done in part with what the whole gives: styles, boxes, and the dots drawn. It also styles several pages side by side.


`sh tests/looks.sh` lays out and paints the web platform's picture tests, each beside the page it must look like. `tests/looks.txt` holds those that are right; one that's lost is told.

## Not known yet

Vertical writing, subgrids and masonry, transforms other than moves, masks (what has one isn't painted), filters on what isn't a drawing, blending, animations, container queries, `position: sticky`, `::first-line`.

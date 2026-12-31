---
title: The window
about: The Browser app, living pages and the first network layer - how to use them, and what's to come.
kind: guide
order: 5
files: apps/browser/app.lisp apps/browser/browser.lisp apps/browser/marking.lisp system/page/page.lisp system/page/translating.lisp system/net/net.lisp
---

# The window

F1 W opens the browser. Open Address takes an address or a file's name; Open File asks for a file. A click follows a link, and the mouse line says where it leads. Back, Forward, Reload; Stop (Command-.) fetches nothing more and leaves what's there; Larger, Smaller and Usual Size change the scale and lay the page out anew.

Dragging over text marks it, with Shift where it begins on a link, and Command-C copies it: a paragraph is one line, and what stands beside an article isn't in it. With nothing marked Command-C copies the whole page's text.

## A living page

`web-page:open-page` starts a process for a page. It fetches, reads, styles, lays out and paints, and hands the window a finished view, so a slow site holds up nothing. The window tells it a new size by `tell-page`. It's shown without its pictures first, and after a second and a half without the sheets that are late; what comes later leads to another view. Sixteen things are fetched at the same time, each by a process of its own that also reads the picture, and six of them from the same machine: both are in Settings, under Browser. Every wait can be ended: another address, a closed window or Stop ends its connections at once. A page from the network can't ask for the computer's files.

## In your language

With **Read in your language** on, under Browser in the settings, a page in another language is translated into Heartwood's. **Translate**, in the menu, does it for the page that's shown, or shows it again as it was written. It's off at first, since the model needs a few gigabytes of memory while it works.

- Which language a page is in is told from its text; what the page says of itself only counts when the text is too short.
- A language model on this machine does it: nothing leaves it. Which one can be set as *Model that translates*. What's in the window comes first, then what's below it, and the page changes as it goes.
- A paragraph goes as a whole, with its links as numbered marks, so that a sentence may have another order. A translation that has lost a mark is asked for once more, and else the paragraph stays as it was.
- The document isn't changed: the translation only takes the text's place while the page is laid out (`web-layout:*instead*`). The page's scripts see their own text, and the site isn't told.
- Programs (`code`, `pre`), what a page marks as not to be translated, and whatever has been written in a field stay out of it. A list to choose from, and `alt` texts, aren't translated yet.
- Translations are remembered until Heartwood ends, so that a page one comes back to is there at once. They aren't written to the disk.

A page can't do more by it than change its own words: what the model answers is only ever text.

## The network

`web-net:fetch` gives what's at a `file:`, `data:`, `about:`, `http:` or `https:` address. Connections stay open for the next thing from the same machine, and pages come packed: Heartwood's `http:request` does both. [Cookies and the cache](net.md) are its own.

## Tests

`sh tests/window.sh` tries the window, hidden, with the pages in `tests/pages` and no network.

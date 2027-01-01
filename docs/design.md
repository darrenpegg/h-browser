---
title: The browser's design
about: The layers, what each takes and gives, the rules between them, and the order they're built in.
kind: design
order: 1
---

# The browser's design

Agreed on 2026-12-30. Built so far: [addresses](address.md), [the document](document.md), [style, layout and paint](drawing.md), a first network layer, living pages and window ([the window](window.md)), and [scripts in pages](scripts.md). Pictures are read by Heartwood itself, so there's no folder for them. What was decided is at the end.

## What it's for

A fast, open browser made of parts, in Heartwood. Reading comes first: pages, then sites, then sites that need scripts. It's written in Common Lisp, by us, from the published standards (WHATWG's HTML, DOM, URL, Fetch and Encoding; W3C's CSS; ECMA-262; the RFCs for HTTP).

Not in the first versions: video and sound, WebGL, WebRTC, extensions, copy-protected media, printing. Some large web apps may never run fully.

## The rules

1. **A layer uses only those below it.** What an upper one has to be told goes by a function that it handed down, or by a message.
2. **Each layer has one package, and only what it exports is used by others.** The exports are its interface, and they're documented.
3. **Each layer runs and is tested alone**, in a terminal, with no window and no network. It can print what it made as text.
4. **Between processes there's only plain data**, sent as messages. No locks, nothing shared.
5. **Whatever comes from the network is hostile.** Every reader has limits: length, depth, memory, time. Something broken gives a poorer page, never an error that ends the tab.
6. **What's useful without a browser works without one.** Addresses and the document layer are plain Common Lisp, for any program that wants to read something out of HTML.
7. **What isn't supported is left out in a known way**, and counted, so that we see what real pages need most.

## The layers

| | Folder | Package | Takes | Gives |
|---|---|---|---|---|
| 0 | `system/address/` | `WEB-ADDRESS` | a text | an address, its parts, one joined to another |
| 1 | `system/store/` | `WEB-STORE` | octets, a text to find them by | them again: [an interface](net.md), so it can be a folder, memory, or another machine |
| 1 | `system/net/` | `WEB-NET`, `WEB-COOKIES`, `WEB-CACHING` | an address and what's asked | octets, their type, where they came from at last |
| 2 | `system/pictures/` | `WEB-PICTURES` | octets | pixels, by Heartwood's own readers |
| 3 | `system/document/` | `WEB-DOCUMENT` | octets of HTML | a tree of nodes, which can be changed and tells of it |
| 4 | `system/style/` | `WEB-STYLE` | the tree, style sheets | each node's computed values |
| 5 | `system/layout/` | `WEB-LAYOUT` | the tree, its values, a width | boxes with places, and lines of text |
| 6 | `system/paint/` | `WEB-PAINT` | boxes | a list of what to draw; then a picture |
| 7 | `system/script/` | `WEB-SCRIPT` | JavaScript's text | something that runs. It knows nothing of pages |
| 8 | `system/page/` | `WEB-PAGE` | an address | a living page: all of the above put together, the event loop, and what scripts may call |
| 9 | `apps/browser/` | `BROWSER` | the user | tabs, address, history, bookmarks, downloads |

Net, pictures, document and script don't use one another. So they can be built and tested in any order, even at the same time.

### 1 Net
HTTP, redirects, cookies, a cache on disk, `gzip`, `data:` and `file:`, and which site may read what of another's (CORS).

- *There already:* HTTP/1.1 by TLS, connections that stay open for the next request, and `gzip`, in Heartwood itself, since other apps want them; [cookies, and a cache that can be kept anywhere](net.md).
- *Missing:* HTTP/2, brotli, and which site may read what of another's. HTTP/3, over QUIC, later.

### 2 Pictures
The readers are Heartwood's, in its `formats/image/`: PNG, JPEG, GIF, WebP, BMP and ICO, moving ones too, turned as the camera was held and in sRGB. They were made on 2026-12-30. What's left for this layer is what a browser adds: which pictures are kept and for how long, a moving one's clock, pictures shown while they arrive, and unpacking in a process of its own, away from the page. AVIF later.

SVG's own reader and drawer are in Heartwood, as a format that any program can use. What's here is only how a page's styles and sizes get to it, in the paint layer (`drawings.lisp`).

### 3 Document
Bytes to characters, characters to tokens, tokens to a tree, with the standard's exact repair of broken HTML. Nodes, attributes, events, and a record of what was changed, so that upper layers do again only what they must.

### 4 Style
Reading CSS; selectors; which rule wins; inheritance; variables; media queries. Selectors are compiled to Lisp functions if measuring shows it's worth it. What it can't read it skips, as CSS demands.

### 5 Layout
Blocks and lines first, then floats and positions, flexbox, tables, grid. Text needs its own care: where lines may break, fonts for characters that the first one lacks, and later letters that join (Arabic, Indic) and text from right to left.

- *There already:* TrueType and OpenType outlines, and Japanese and Chinese fonts.
- *To be made in Heartwood itself:* kerning.
- *Since then:* joining of letters, and fonts that come with a page (WOFF, WOFF2, and those that hold all weights in one).

When a page changes, only the boxes the change can reach are made and laid out again: see [style, layout and paint](drawing.md).

### 6 Paint
Boxes to a flat list: rectangles, text, pictures, clips, layers. The list is plain data, so it can be made in one process and drawn in another, and scrolling only draws it again elsewhere. Drawn by Heartwood's 2D layer on the GPU; without one, by the processor, which the tests compare with.

### 7 Script
JavaScript as a language, with nothing of the web in it. Three parts: a reader, a plain and quick way to run code at once, and Ebony for functions that run often.

Not everything is compiled as it comes. Measured on this Mac, Ebony takes 0.1 ms for a function of 10 statements, 1 ms for 100, and 47 ms for 1,000: pages bring megabytes, most of which never runs. Objects get hidden shapes, so that a property is found without a search. Heartwood's garbage collector looks after them.

### 8 Page
Puts it together. It has the event loop, timers, fetch, forms, storage, and the objects that scripts see. These objects are made from the standards' own interface descriptions (Web IDL) by a tool, not by hand. [How it's done](scripts.md).

### 9 Browser
A CLIM app, so it looks right in every skin and speaks every language of the system.

## Processes

| Process | Has |
|---|---|
| Browser | the windows, history, bookmarks. It draws the lists that pages send |
| Net, one | connections, cookies, cache |
| Page, one for each tab | tree, style, layout, scripts. The web demands that these take turns |
| Workers | pictures unpacked; later, layout in parts |

A slow page then never holds up the windows or another tab, and a tab can be ended by itself.

## Safety

Chrome puts each site in a process of the operating system, so that a script that breaks out still can't reach much. Heartwood has one flat memory for all: a mistake of ours in the compiler, or in a reader, could let a page reach everything, files too.

What we do about it:

- Code made from a page's scripts always has its checks on, for bounds, types and stack. No page's code is ever compiled without them.
- Readers of hostile data are plain Lisp with checks, no C, and are tested with thousands of spoiled files.
- Pages get only the functions that the page layer hands them: never Lisp's reader, `eval`, files, or other packages.
- Since a page and the rest speak only by plain messages, a page can move to a separate process of the operating system, or a protected space, without being written anew. That's the real answer, and should come before anyone logs in with it.

Until then: scripts can be switched off for all pages or one, and the browser doesn't offer to keep passwords.

## The order

Each step ends with something to look at.

| | Step | It's done when |
|---|---|---|
| 1 | A page from a file: document, style and layout with blocks and text, paint, one window | a plain article looks right beside another browser |
| 2 | The network: links, back and forward, pictures, cookies, cache | Wikipedia can be read |
| 3 | Floats, positions, flexbox, tables, forms, tabs | Hacker News, documentation and blogs work; a search form can be sent |
| 4 | JavaScript alone | most of the language's own test suite passes |
| 5 | Scripts in pages: DOM, events, fetch, timers | sites that build themselves with a script show up |
| 6 | Grid, page fonts, animations; Ebony for functions that run often | speed is measured against other browsers |
| 7 | A page in a space of its own | then logging in is reasonable |

Steps 1 to 3 and step 4 don't depend on each other.

## Tests

The standards have public suites: `web-platform-tests` for nearly everything, `html5lib-tests` for tokens, `css-parsing-tests`, `test262` for JavaScript. `tests/fetch.sh` gets them at a fixed version into `suites/`, which isn't kept in the repository. `tests/run.sh` runs what we have so far, in Heartwood or in SBCL; the counts are in `tests/scores.txt`, and may only go up.

Beside them: pages of our own with pictures of how they should look, spoiled input for each reader, and times for a few large saved pages.

## Others' code

As in Heartwood: written from the standards. Other browsers' sources aren't copied. Code under a license as free as MIT's could be used with its notice, if we decide so for a certain part.

## What was decided

- Reading first, all web apps later.
- Only on this machine for now; no public repository yet.
- Connections that stay open, `gzip` and kerning go to Heartwood.
- Wikipedia is the first site to work; then on through the public tests.
- HTTP/3 (QUIC) can wait.
- Fast, made of parts and open; the parser and its tree can be used alone.
- Unicode's tables are a part of Heartwood (`formats/text/`): domains, normal forms, and where lines may break.

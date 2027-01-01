---
title: Scripts in pages
about: What a page's scripts see and may do, how to allow them, the messages between a page and its window, the limits, and the tests.
kind: guide
order: 7
files: system/page/scripts.lisp system/objects/package.lisp system/objects/interfaces.lisp system/objects/binding.lisp system/objects/nodes.lisp system/objects/events.lisp system/objects/elements.lisp system/objects/ranges.lisp system/objects/html.lisp system/objects/custom.lisp system/objects/styles.lisp system/objects/web.lisp system/objects/streams.lisp system/objects/sockets.lisp system/objects/frames.lisp system/objects/window.lisp system/objects/watch.lisp system/objects/fonts.lisp tools/make-interfaces.lisp
---

# Scripts in pages

No page's scripts run until you allow them. **Scripts Here**, in the browser's menu, allows them for the site that's shown and reads the page again; the same command takes it back. Settings has the choice under Browser: don't run, run on the sites you chose, or run everywhere. **Show Console** lists what the page's scripts said, and what went wrong in them.

With scripts, a page also has fields one can type in, boxes to tick, lists to choose from and forms to send. A page without them only shows its fields.

## The parts

| Part | |
|---|---|
| h-script | JavaScript, and nothing of the web. A project of its own |
| `system/objects/interfaces.lisp` | the names, types and arguments of all that scripts may find, made from the standards' own descriptions by `tools/make-interfaces.lisp` |
| `system/objects/` | what stands behind the names: nodes, events, elements, ranges, forms, styles, addresses, `fetch`, timers, history, the window. It knows neither the network nor the screen, and asks its host |
| `system/page/scripts.lisp` | the host: turns, the network, layout, what the mouse and the keys do |

`web-objects:make-realm` takes the host as a function of what's asked and its arguments: `:fetch`, `:store`, `:offset-box`, `:alert` and so on, all in `host-of` in scripts.lisp. What the host doesn't answer isn't there for scripts. So the objects can be used without a window, as the tests do.

## Turns

A page is one process. It takes a message or a timer, runs what belongs to it, and shows the page anew if something changed, at most 40 times a second. A script that asks for a place or a size has the page laid out at once, as it is then.

A turn may last 10 seconds (`*longest-turn*`), and the system's memory may grow by 1 GB in it (`*most-room*`). A script that wants more is stopped, the console says so, and the page goes on. An answer that the reader has to give, to `alert` or `confirm`, doesn't count.

## What scripts can't do

- Reach Lisp, files or other programs. They have the functions in `host-of`, and no others.
- Read another site's answers unless that site allows it: `fetch` and `XMLHttpRequest` follow the Fetch standard's rules, with the question beforehand where it's needed.
- Read cookies that are marked for the network only, or keep anything from a `file:` page.
- Open windows by themselves.

## Messages

A window tells the page by `web-page:tell-page`, in pixels of the page:

| Message | |
|---|---|
| `(:pointer kind x y button buttons mods clicks)` | KIND is `:move`, `:down` or `:up` |
| `(:keys key code mods repeat)` | names as in the UI Events standard: `"a"`, `"Enter"` |
| `(:left)` `(:scrolled x y)` `(:size w h scale)` | the mouse is gone, the reader scrolled, another size |
| `(:step n)` `(:aim address)` `(:run text)` | back or forward within the page, to a place in it, a script by hand |

The page tells its window, by the function that `open-page` was given, besides `:view` and `:saying`:

| Message | |
|---|---|
| `(:go address replace how)` `(:back n)` `(:address address replace)` | to another page, through the history, only another address |
| `(:scroll x y)` `(:key key)` | it wants to be there; a key that it had no use for |
| `(:console kind text)` | for the console |
| `(:typing yes)` | after a click: whether a field of the page is being written in, so that it needs the keyboard |
| `(:alert text box)` `(:confirm text box)` `(:prompt text default box)` `(:choose texts box)` | the answer goes to the mailbox BOX |

## Elements of a page's own

`customElements.define` makes a new kind of element, or a kind of `<button>` and the like with `is`. custom.lisp keeps the kinds of a page and makes their elements, whether the HTML reader, a script or a copy asks for one. An element that was there before its kind is made into it when the kind is defined.

What happens to such an element is told to its class (`connectedCallback` and the others) when the script's call that caused it is done, not in the middle of it. `with-reactions` in binding.lisp does that around every function that may change the tree. A page that defines no kinds pays nothing for it but one look.

`attachInternals` gives what a control needs: a value for its form, what's wrong with it, its labels and states. `:defined` and `:state()` work in styles.

Not there: registries besides the window's, and elements in frames, whose scripts don't run.

## What isn't there

Scripts inside frames; workers; `sendBeacon`; drawing on a canvas; animations. A script that asks whether they're there is told that they aren't.

Of what's there, some is not whole. **Shadow trees** are shown, with styles of their own, `:host`, `::slotted()`, slots and events; those written in HTML (`shadowrootmode`), `adoptedStyleSheets`, `::part()` and `slotAssignment` aren't read. **Streams**: `fetch` gives its answer in one piece at the end, and a stream can't be sent. **Sockets** send and get texts and octets; nothing is packed. A **BroadcastChannel** reaches the same page only, not other windows.

## Tests

`sh tests/scripts.sh` runs the web platform tests that test themselves, without a window, and compares the numbers with `tests/scripts.txt`. What needs real places on the page, or the tests' own server, counts as wrong there. `sh tests/window.sh` clicks, types, scrolls and sends a form in a hidden window.

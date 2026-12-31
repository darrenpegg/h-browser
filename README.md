# h-browser

**A web browser written from scratch in Common Lisp.** It isn't built on Chromium, WebKit or Gecko, and none of their code is in it: reading HTML, CSS, layout, drawing, cookies, the cache and what a page's scripts see are all its own, written from the web's standards.

It's an app for [Heartwood](https://github.com/darrenpegg/heartwood), a Lisp system for macOS, Windows and Linux, and runs in its windows. Scripts are run by [h-script](https://github.com/darrenpegg/h-script), a JavaScript and WebAssembly engine, also in Lisp.

![A page with headings, cards, a table in several languages and a button, in the browser's window](docs/pictures/window.png)

**It's a work in progress**, at version 0.1, made first of all for reading. Wikipedia, Hacker News and CNN can be read; much of what the largest web applications need isn't there yet.

**It's young, so be careful with it.** Nobody has examined its safety from outside. Don't use it for a bank, or wherever something would be lost if it went wrong. A page's scripts are switched off until you allow them, for one site or for all.

**It's been written with a lot of AI**: most of the code, tests and documentation is by Claude, Anthropic's model, working with a person who decides what it should be and tries it out.

## Trying it

Get [Heartwood](https://github.com/darrenpegg/heartwood#readme) working first; its page says what your system needs. Then put these two beside it:

```text
git clone https://github.com/darrenpegg/heartwood
git clone https://github.com/darrenpegg/h-script
git clone https://github.com/darrenpegg/h-browser
cd heartwood
make run
```

In Heartwood press **F1, then A** for Applications, and click **Add Root**: first the folder `h-script`, then `h-browser`. From then on they're loaded whenever Heartwood starts. **F1, then W** opens the browser; click Open Address and type one.

So far it's been built and tested on a Mac with an Apple processor. It should work on Windows and Linux, but hasn't been tried there.

## What works

| Part | How far it is |
|---|---|
| [Addresses](docs/address.md) | done |
| [Reading HTML](docs/document.md) | done, but for East Asian encodings other than UTF-8 |
| [Style, layout, drawing](docs/drawing.md) | most of what pages use: blocks, floats, tables, flexible boxes, grids, text in both directions; 7,982 of the 11,962 public picture tests we run |
| [Network, pages, window](docs/window.md) | a first version: HTTP/1.1, TLS, gzip, pictures, forms, and a page translated into your language by a model on your machine |
| [Cookies and the cache](docs/net.md) | there; its storage can be replaced |
| [Scripts in pages](docs/scripts.md) | a first version, switched off at first |

Not there yet, among others: fonts that come with a page, custom elements, animations, video and sound, canvas drawing, SVG, HTTP/2, tabs.

## Using a part of it

It's made in layers, each a package that knows only those below it. The first two are plain Common Lisp and work without Heartwood, to get something out of a page. In SBCL:

```lisp
(asdf:load-asd "/path/to/h-browser/web-document.asd")
(asdf:load-system "web-document")
(web-document:select "a[href]" (web-document:read-html "<p>See <a href=/x>this"))
```

How it's all put together: [docs/design.md](docs/design.md).

## Tests

They want the three folders side by side, and Heartwood built. `sh tests/fetch.sh` gets the public test suites, which aren't in here.

| | |
|---|---|
| `sh tests/run.sh` | reading, styles, addresses, cookies, and changing pages |
| `sh tests/looks.sh` | the public picture tests |
| `sh tests/scripts.sh` | the public tests of what scripts see |
| `sh tests/window.sh` | clicks, types and scrolls in a hidden window |
| `sh tests/starts.sh` | Heartwood loads it as it does when it starts |

## License

[MIT](LICENSE). A few tables are made from the standards' own texts, under their licenses: see [NOTICE](NOTICE).

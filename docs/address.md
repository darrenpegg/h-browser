---
title: Addresses
about: The address layer, WEB-ADDRESS. Reads, joins, changes and writes URLs.
kind: guide
order: 3
files: system/address/address.lisp
---

# Addresses

`WEB-ADDRESS` reads the web's addresses as the URL standard says, which is what browsers do. Like the document layer it stands alone, for any Common Lisp (`web-address.asd`).

```lisp
(web-address:address-text (web-address:parse-address "../b.html?x=1#top" "https://Example.com/a/c/")) ; => "https://example.com/a/b.html?x=1#top"
(web-address:parse-address "http://exa mple.com/")                        ; => NIL
(web-address:address-host (web-address:parse-address "http://0x7f.1/"))   ; => "127.0.0.1"
```

| Function | What it's for |
|---|---|
| `(parse-address TEXT BASE)` | an address, or NIL if it's none. BASE is what a part of one is joined to |
| `(address-text A)` | the whole as a text; `:fragment nil` leaves out what's after `#` |
| `address-scheme` `-host` `-port` `-path` `-query` `-fragment` `-user` `-password` | its parts. The port's NIL if it's the usual one |
| `(address-origin A)` | scheme, host and port: pages with the same may see each other |
| `(address-part A PART)`, `(change-address A PART VALUE)` | the parts as scripts name them, `:pathname` for one |
| `query-values`, `query-text` | what a form sends, to names and values and back |
| `percent-encode`, `percent-decode` | `%20` and the like |

```lisp
(web-address:query-values "q=two+words&n=5")                              ; => (("q" . "two words") ("n" . "5"))
(web-address:percent-encode "a/b c")                                      ; => "a%2Fb%20c"
```

## Domains with letters of any language

`Bücher.example` is `xn--bcher-kva.example` to the network. In Heartwood the package `UNICODE` does this, with Unicode's own tables. In another Lisp load the five files of Heartwood's `formats/text/` first (`unicode`, `tables`, `normal`, `breaks`, `domains`); without them such names are only made small and written as `xn--…`, which is right for most of them but not checked.

All of the public tests for addresses come out right.

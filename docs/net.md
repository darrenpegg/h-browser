---
title: Getting things, cookies and the cache
about: How a page's things are fetched, which cookies go along, what's kept and for how long, and how to keep it somewhere else.
kind: part
order: 5
files: system/store/store.lisp, system/net/net.lisp, system/net/socket.lisp, system/net/cookies.lisp, system/net/caching.lisp
tests: tests/net.lisp, tests/window.lisp
---

# Getting things, cookies and the cache

`(web-net:fetch address)` gives a `found`: octets, their type, the status, where they were in the end, and `found-from`: `:there`, `:cache`, or `:renewed` if the machine there said that what's kept is the same still.

| | |
|---|---|
| `:page` | the address of the page that asks, if it isn't a page itself that's wanted |
| `:from` | for a page: the one whose link it was |
| `:mode` | `:usual`; `:any`, what's kept will do however old it is (going back); `:ask`, only if the machine there says it's the same still (Reload); `:reload`, get it anew; `:no-store`, and keep nothing |
| `:method` `:headers` `:body` | as in Heartwood's `http:request` |

Each step of a redirect is a request of its own here, so cookies that come on the way count, and each step is kept by its own rules.

## Four parts

- **`WEB-STORE`** keeps octets under a text, with notes. It knows nothing of the web.
- **`WEB-CACHING`** has only the rules of RFC 9111: may this be kept, is it still good, how is it asked for again.
- **`WEB-COOKIES`** has a jar, and the rules of RFC 6265 and its successor.
- **`WEB-NET`** puts them together. Nothing else uses a store directly.

The first three run in any Common Lisp.

## Keeping it somewhere else

A store is anything with methods for `store-get`, `store-notes`, `store-put`, `store-note`, `store-remove`, `store-keys`, `store-size`, `store-clear`, `store-close`, and `store-most`, the most it may hold.

There are `memory-store`, `folder-store`, and `shared-store`, which gives any other one a process, so that many can ask it by messages. A store may lose anything at any time: whoever asks must be ready for nothing.

`web-net:*open-store*` is a function that's given a name (`"cache"`, `"cookies"`) and a size, and gives a store that many processes can use at once. Set it, and everything's kept elsewhere, on shared storage for instance:

```text
(setq web-net:*open-store*
      #'(lambda (name most) (web-store:share-store #'(lambda () (make-instance 'my-store :most most)) name)))
```

## What's on the disk

`browser/cache/` and `browser/cookies/` beside Heartwood's settings. Each thing is a file with a number for its name; the file `list` says what they are, one line for each change. A file that isn't what the list says counts as not there. So the machine may stop at any moment, and two Heartwoods may have the same folder open: at worst something's fetched again.

The cache holds 500 MB unless the settings say otherwise; what wasn't used for longest goes first. It's kept apart by the site that asked, so no site can find out by the clock what you've seen on another.

## Cookies

The settings say who may have them: the page's own site (that's how it begins), everyone, or nobody. *Forget Cookies* removes all.

- **They aren't encrypted on the disk.** [The design](design.md) says why nobody should log in with this browser yet.
- **Which domains belong to many people** (`co.uk`, `github.io`) is told by a rule and a few names, not by the public list that other browsers use: its license isn't as free as ours. A site under an unusual ending of that kind could share cookies with its neighbors. `shared-domain-p` is the place to improve it.

## Sockets

`web-net:run-socket` opens a WebSocket (RFC 6455) and stays with it till it's closed, in the process that calls it. A mailbox brings what's to be sent; a function is told what has come. It knows nothing of scripts: `system/objects/sockets.lisp` makes the object that they see, and the page layer joins the two.

- What the other side sends is checked as it comes: a frame that breaks the protocol, or a message of more than 100 MB, ends the connection.
- A page that came by TLS can only open one with TLS. Cookies go along under the same rules as with any request.
- It looks for something to send 20 times a second, so a message may wait up to 50 ms.

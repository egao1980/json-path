# json-path

RFC 9535 JSONPath queries over the [json-protocol](https://github.com/egao1980/json-protocol) value mapping. Results as values or as normalized paths.

**Status:** alpha. RFC 9535 in full, the five standard functions (`match` / `search` via I-Regexp → cl-ppcre), normalized paths. Passes all 753 cases of the JSONPath Compliance Test Suite plus the API tests. API: [docs/BRIEF.md](docs/BRIEF.md) (egao1980/json-protocol#33).

```lisp
(json-path:query "$.store.book[?@.price < 10].title" document)  ; => ("Sayings of the Century" ...)
(json-path:query-paths "$..author" document)                    ; => ("$['store']['book'][0]['author']" ...)
(json-path:query-nodes "$[?match(@.id, 'a.c')]" '((("id" . "abc"))))
;; => (("$[0]" . (("id" . "abc"))))
(let ((path (json-path:compile-path "$..price")))               ; compile once, reuse
  (json-path:query path document))
```

Bad queries signal `json-path:json-path-syntax-error` with the query and a 0-based position.

Part of [cl-stack](https://github.com/egao1980/cl-stack).

## License

MIT — see [LICENSE](LICENSE). `tests/cts/` is the JSONPath Compliance Test Suite, BSD-2 — see [tests/cts/LICENSE](tests/cts/LICENSE).

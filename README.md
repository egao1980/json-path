# json-path

RFC 9535 JSONPath queries over the [json-protocol](https://github.com/egao1980/json-protocol) value mapping. Results as values or as normalized paths.

**Status:** contract only. The API and the acceptance tests (the JSONPath Compliance Test Suite plus API tests) are fixed in [docs/BRIEF.md](docs/BRIEF.md); the implementation is not written yet (egao1980/json-protocol#33).

```lisp
(json-path:query "$.store.book[?@.price < 10].title" document)  ; => ("Sayings of the Century" ...)
(json-path:query-paths "$..author" document)                    ; => ("$['store']['book'][0]['author']" ...)
```

Part of [cl-stack](https://github.com/egao1980/cl-stack).

## License

MIT — see [LICENSE](LICENSE). `tests/cts/` is the JSONPath Compliance Test Suite, BSD-2 — see [tests/cts/LICENSE](tests/cts/LICENSE).

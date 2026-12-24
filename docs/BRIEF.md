# json-path: capability brief

RFC 9535 JSONPath for cl-stack (egao1980/json-protocol#33). Parse and evaluate queries over the json-protocol value mapping; results as values and as normalized paths.

## Home (decided)

Own repo `egao1980/json-path`, system `json-path`.

- json-patch was the other option. It is dependency-free and maps null and false both to NIL. JSONPath has to tell them apart (`$[?@==null]`, `$[?@==false]`), so it sits on json-protocol's mapping instead.
- Not a protocol: no backends, only the algorithm (like json-patch).

## API (locked)

Package `json-path`, nickname `stack-json-path`. Everything below is exported; nothing else is public.

| Symbol | Meaning |
| --- | --- |
| `(compile-path string)` | Parse a query. Returns a `json-path` object. A query that is not well-formed or not valid (RFC 9535 §2.1, function well-typedness in §2.4.3) signals `json-path-syntax-error`. |
| `json-path`, `json-path-p` | The compiled query's type and predicate. |
| `(json-path-query path)` | The query string a `json-path` was compiled from. |
| `(query path value)` | The nodelist's values, a fresh list in nodelist order. PATH is a string (compiled on the fly) or a `json-path`. |
| `(query-paths path value)` | The nodelist's normalized paths (§2.7), strings, same order as `query`. |
| `(query-nodes path value)` | The nodelist as `(normalized-path . value)` conses, same order. |

- PATH that is neither a string nor a `json-path`: `type-error`.
- Values are the document's own objects (`eq`), never copies.
- An empty nodelist is NIL.

## Value mapping (locked)

Whatever `json-protocol:json-kind` says, through public json-protocol API only (`json-kind`, `json-members` / `do-json-members`, `json-member-name`):

- `:null` is null, `T` true, `NIL` false (never an empty array or object).
- Objects: hash-tables and alists. Members come in `json-members` order: an alist keeps its order, a hash-table goes by code point. Member names are `json-member-name` of the key (`:foo` → `"foo"`).
- Arrays: vectors (strings excepted) and proper lists that are not alists.
- Numbers: any real; comparison with `=` / `<` (so `1` equals `1.0`).
- Strings compare by code point (`json-protocol:code-point<` for ordering).

## Semantics (locked)

- RFC 9535 in full: root, child and descendant segments; name, wildcard, index, slice and filter selectors; comparisons, logical operators, existence tests; singular queries.
- Function extensions: the five in §2.4.4 to §2.4.8 (`length`, `count`, `match`, `search`, `value`). Well-typedness is checked by `compile-path`. No user registry in this slice.
- `match` / `search`: I-Regexp (RFC 9485) translated to cl-ppcre, as schema-protocol-json does for ECMA-262. `\p{…}` / `\P{…}` through unicode-protocol. A pattern that is not a valid I-Regexp makes the function return LogicalFalse (no error).
- Integers in index and slice selectors: the I-JSON range (±(2^53−1)); outside it is a syntax error.
- Normalized paths: `$`, then `['name']` or `[index]` per node; escapes as §2.7 (`\'`, `\\`, `\b \f \n \r \t`, other controls `\u00xx` lowercase).

## Conditions (locked)

- `json-path-error` (`error`), reader `json-path-error-message` (string).
- `json-path-syntax-error` (`json-path-error`): readers `json-path-syntax-error-query` (the query string) and `json-path-syntax-error-position` (0-based character index of the error, or NIL).
- No restarts: a bad query has no sensible local recovery.

## Tests (acceptance)

- `tests/cts-test.lisp`: the JSONPath Compliance Test Suite (`tests/cts/cts.json`, jsonpath-standard/jsonpath-compliance-test-suite at 9c3681e, BSD-2, `tests/cts/LICENSE`). Every case must pass: invalid selectors signal `json-path-syntax-error`; valid ones match `result` + `result_paths`, or one pair of `results` + `results_paths`. Documents are decoded with json-backend-jzon.
- `tests/api-test.lisp`: the API and mapping rules above.

## Non-goals (this slice)

- User-defined function extensions, JSONPath in json-patch operations, streaming evaluation, ordered (alist) decoding of documents.

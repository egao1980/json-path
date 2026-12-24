---
system: json-path
test-system: json-path/tests
brief: docs/BRIEF.md
---

Implement RFC 9535 JSONPath in `src/` (egao1980/json-protocol#33): `compile-path`, `query`, `query-paths`, `query-nodes`, the `json-path` type and the two conditions, exactly as `docs/BRIEF.md` locks them.

- Parser: the full RFC 9535 grammar (§2.1–2.6), well-typedness of the five standard functions, I-JSON integer range for indices and slices. Errors are `json-path-syntax-error` with the query and a 0-based position.
- Evaluator: over the json-protocol mapping, through its exported API only (`json-kind`, `json-members` / `do-json-members`, `json-member-name`, `code-point<`). No `json-protocol::` internals.
- `match` / `search`: I-Regexp (RFC 9485) → cl-ppcre; `\p{…}` via unicode-protocol. Add both to the `json-path` system's `:depends-on` with version floors from the registry.
- Normalized paths per §2.7.

Done when `tests/` passes: all 753 compliance cases (`tests/cts-test.lisp`) and `tests/api-test.lisp`. Do not edit `tests/`, this file or `docs/BRIEF.md`.

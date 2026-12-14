# Tooling implementation plan: formatter, LSP, editor grammars

This plan covers the P2 item "Formatter (`ravel fmt`) and LSP ... plus editor
grammars" in `TODO.md`. It is ordered by dependency: the formatter comes first
because the LSP reuses it for `textDocument/formatting`; editor grammars are
independent and can be done in parallel.

## Constraints found in the current tree

- `src/dune` lists modules explicitly; every new module needs to be registered.
- `src/lexer.ml` discards `#` comments, and `Token.t` has no comment kind.
  `Ast.to_string` prints a whole program on a few lines. A formatter built
  purely from the AST would silently delete comments, which the existing
  `examples/*.rvl` rely on, so comment tokens are necessary.
- `ravel.opam` currently depends only on `ocaml` (>= 4.13) and `dune`.
  CI builds with OCaml 4.14 and 5.2.
- `Ast.program` records positions only for definitions and the top-level
  expression, so editor features are limited to top-level granularity.
  Expression-level positions are explicitly out of scope (removed from P3).

## Milestone 1 — Formatter (`ravel fmt`)

1. Add `Token.TComment of string` and have `Lexer.tokenize` emit comment
   tokens instead of skipping them. `Parser` ignores them, so parsing behavior
   is unchanged. `Token.t` already carries start/end positions.
2. Add `src/formatter.ml`: consume the token stream and emit canonical layout:
   - one `data`/`def` declaration per line, blank line between groups;
   - newline + two-space indent for `let ... in`, `dup ... in`, `drop ... in`,
     and `fun(...) =` bodies;
   - spaces after commas, around `=` and `|`, no trailing whitespace;
   - keep `#` comments as full lines (or trailing after a declaration);
   - final newline.
3. Add a `Format` mode to the CLI (`src/cli.ml`): `--fmt` prints the formatted
   source and stops; also accept `ravel fmt FILE` as a subcommand alias.
   Formatter errors surface through the existing `Ravel_error.report`.
4. Tests (`test/test_format.ml`, registered in `test/dune` / `test_main.ml`):
   - idempotence: `format (format src) = format src`;
   - parse equivalence: `Ast.to_string (parse (format src))` equals
     `Ast.to_string (parse src)` with positions ignored;
   - comment preservation on representative sources and on every file in
     `examples/` and `test/cases/`.

**Done when** `ravel fmt examples/bst.rvl` is stable on a second run, parses to
the same AST, and keeps all comments.

## Milestone 2 — Editor grammars

1. `editors/ravel.tmLanguage.json`: TextMate grammar for keywords
   (`data`, `def`, `fun`, `let`, `in`, `dup`, `as`, `drop`, `succ`), `#`
   comments, integers, constructor names (uppercase), and function/pattern
   variables. No build dependencies.
2. `editors/tree-sitter-ravel/`: `grammar.js` mirroring `README.md`'s syntax,
   plus a `test/corpus/` corpus generated from the examples. Add a short
   README explaining `tree-sitter generate && tree-sitter test` and how to
   point an editor at the grammar. Keep this optional: Node is not part of the
   OCaml build or CI.
3. Link both from `README.md`.

**Done when** both grammars highlight/parse every example file without errors.

## Milestone 3 — LSP server (`ravel-lsp`)

1. New executable target in `src/dune` (`public_name ravel-lsp`) in a new
   `src/lsp/` directory, linked against `ravel_lib`.
2. Add `yojson` to `ravel.opam` and the executable's libraries. Implement the
   JSON-RPC framing by hand (`Content-Length: N\r\n\r\n` + body); do not
   reimplement a JSON parser.
3. Request handling, kept deliberately small:
   - `initialize` / `shutdown` / `exit`: advertise the capabilities below;
   - `textDocument/didOpen`, `didChange`: keep the document text in memory,
     run `Parser.parse` + `Type_checker.check`, publish `publishDiagnostics`
     (parse errors use their exact line/column; type errors use the definition
     or top-level position from the AST; compiler errors are file-level);
   - `textDocument/formatting`: call `Formatter` from milestone 1;
   - `textDocument/documentSymbol`: list `data` types and top-level functions
     with their `pos` ranges;
   - `textDocument/hover`: for a top-level function name, show the inferred
     signature from `Type_checker.check`.
   All Ravel exceptions must be converted to diagnostics; the server must
   never die because a document has a type error.
4. Tests: unit tests for framing/JSON handling, plus a stdio integration test
   that sends `initialize` + `didOpen` and asserts the `publishDiagnostics`
   payload (a small script under `test/` using Python's standard library, so
   no extra OCaml test dependencies).
5. Makefile target and README instructions for common editors.

**Done when** opening an invalid file in an editor shows a parse/type
diagnostic at the right line, formatting through the LSP matches
`ravel fmt`, and hover on a top-level function shows its signature.

## Risks / decisions to confirm

- **Comment preservation** drives the token-based formatter design; without it
  we would lose the explanations in the shipped examples.
- **`yojson` dependency** is the only new opam package; it is widely available
  on OCaml 4.14/5.2 and avoids hand-rolled JSON parsing.
- **No expression-level positions**: diagnostics for nested expressions will
  point at their enclosing definition, and hover is limited to top-level
  names. Improving this would require annotating `Ast.expr` (out of scope).
- `ravel fmt` is added as both a CLI mode and a subcommand alias; if we later
  add more subcommands, replace the flat flag parser with a real subcommand
  dispatcher.

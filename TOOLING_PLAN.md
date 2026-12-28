# Tooling implementation plan: formatter, LSP, editor grammars

This plan covers the P2 item "Formatter (`ravel fmt`) and LSP ... plus editor
grammars" in `TODO.md`. The previous version started with the formatter; that
was premature. The P1 language foundations and syntax freeze are now
implemented, so the formatter, grammars, and LSP can target the settled
surface language.

## Prerequisites (P1 — completed)

The P1 prerequisites are implemented in the tree; see `TODO.md` and
`TYPE_SYSTEM.md`:

1. Type-checker soundness for declared constructor fields.
2. Exhaustiveness validation in the checker and rejection of undeclared
   constructors by default (with the legacy `TDyn` opt-out flag).
3. Call-graph SCC generalization, parametric ADTs, core `Bool`, and the
   embedded standard-library modules (`lib/*.rvl`, imported with qualified
   names).
4. The settled syntax: `import`, parametric `data`, `if`/`then`/`else`,
   infix operators, `match`, and string/integer literals.
5. Expression-level positions remain out of scope (removed from P3 by an
   earlier decision). Diagnostics therefore point at the enclosing definition
   or top-level expression, and hover is limited to top-level names. The LSP
   docs must state this limitation; it is not a reason to block tooling.

## Constraints found in the current tree

- `src/dune` lists modules explicitly; every new module needs to be registered.
- `src/lexer.ml` discards `#` comments, and `Token.t` has no comment kind.
  `Ast.to_string` prints a whole program on a few lines. A formatter built
  purely from the AST would silently delete comments, which the existing
  `examples/*.rvl` rely on, so comment tokens are necessary.
- `ravel.opam` currently depends only on `ocaml` (>= 4.13) and `dune`.
  CI builds with OCaml 4.14 and 5.2.
- `Ast.program` records positions only for definitions and the top-level
  expression. `Ast.to_string` is still not a valid test oracle for parse
  equivalence because it loses distinctions such as variables versus
  zero-argument constructors; compare ASTs with positions ignored instead.

## Milestone 1 — Formatter (`ravel fmt`)

1. Add `Token.TComment of string` and have `Lexer.tokenize` emit comment
   tokens instead of skipping them. `Parser` ignores them, so parsing behavior
   is unchanged. `Token.t` already carries start/end positions. Define and
   document the rule for comments inside expressions (attach to the following
   token; reject mid-token comments) before writing the emitter.
2. Add `src/formatter.ml`: consume the token stream and emit canonical layout:
   - one `data`/`def` declaration per line, blank line between groups;
   - newline + two-space indent for `let ... in`, `dup ... in`, `drop ... in`,
     `match`, and `fun(...) =` bodies;
   - spaces after commas, around `=` and `|`, no trailing whitespace;
   - keep `#` comments as full lines or trailing after a declaration;
   - final newline.
   Cover the settled P1 syntax (`import`, parametric `data`, `match`,
   `if/then/else`, and infix operators), not just the old grammar.
3. Add a `Format` mode to the CLI (`src/cli.ml`): `--fmt` prints the formatted
   source and stops; also accept `ravel fmt FILE` as a subcommand alias.
   Formatter errors surface through the existing `Ravel_error.report`.
4. Tests (`test/test_format.ml`, registered in `test/dune` / `test_main.ml`):
   - idempotence: `format (format src) = format src`;
   - parse equivalence: compare ASTs structurally with positions ignored,
     not via `Ast.to_string` (which loses the variable/constructor
     distinction);
   - comment preservation on representative sources and on every file in
     `examples/` and `test/cases/`, including a Japanese comment to exercise
     non-ASCII text.

**Done when** `ravel fmt examples/bst.rvl` is stable on a second run, parses
to the same AST, and keeps all comments.

## Milestone 2 — Editor grammars

1. `editors/ravel.tmLanguage.json`: TextMate grammar for keywords
   (`data`, `def`, `fun`, `let`, `in`, `dup`, `as`, `drop`, `succ`, plus the
   P1 syntax keywords), `#` comments, integers, constructor names
   (uppercase), and function/pattern variables. No build dependencies.
2. `editors/tree-sitter-ravel/`: `grammar.js` mirroring the final syntax in
   `README.md`, plus a `test/corpus/` corpus generated from the examples.
   Add a short README explaining `tree-sitter generate && tree-sitter test`
   and how to point an editor at the grammar. Keep this optional: Node is not
   part of the OCaml build or CI.
3. Link both from `README.md`.

**Done when** both grammars highlight/parse every example file without errors
under the final syntax.

## Milestone 3 — LSP server (`ravel-lsp`)

1. New executable target in `src/dune` (`public_name ravel-lsp`) in a new
   `src/lsp/` directory, linked against `ravel_lib`.
2. Add `yojson` to `ravel.opam` and the executable's libraries. Implement the
   JSON-RPC framing by hand (`Content-Length: N\r\n\r\n` + body); do not
   reimplement a JSON parser.
3. Request handling, kept deliberately small:
   - `initialize` / `shutdown` / `exit`: advertise the capabilities below;
   - `textDocument/didOpen`, `didChange`: keep the document text in memory and
     run the full checking pipeline (parser + type checker, including the
     exhaustiveness check moved from the compiler). Publish
     `publishDiagnostics`: parse errors use their exact line/column, type
     errors use the definition or top-level position from the AST, and
     compiler errors are file-level. Running only `Parser.parse` and
     `Type_checker.check` would miss errors that today appear only during
     compilation.
   - `textDocument/formatting`: call `Formatter` from milestone 1;
   - `textDocument/documentSymbol`: list `data` types and top-level functions
     with their `pos` ranges;
   - `textDocument/hover`: for a top-level function name, show the inferred
     signature from `Type_checker.check`.
   All Ravel exceptions must be converted to diagnostics; the server must
   never die because a document has a type error.
4. Position conversion: LSP positions are 0-based line/character with UTF-16
   code-unit columns, while Ravel positions are 1-based with byte columns.
   Put conversion in one small module and test it with a document containing
   Japanese comments/names (multi-byte UTF-8 and surrogate pairs).
5. Tests: unit tests for framing/JSON and position conversion, plus a stdio
   integration test that sends `initialize` + `didOpen` and asserts the
   `publishDiagnostics` payload (a small script under `test/` using Python's
   standard library, so no extra OCaml test dependencies).
6. Makefile target and README instructions for common editors, including the
   definition-level granularity of diagnostics and hover.

**Done when** opening a non-exhaustive or ill-typed file in an editor shows a
parse/type diagnostic at the right line, formatting through the LSP matches
`ravel fmt`, hover on a top-level function shows its signature, and Japanese
text produces correct columns.

## Risks / decisions to confirm

- **Ordering**: the P1 soundness, exhaustiveness, SCC/parametric ADT, and
  syntax prerequisites are complete, so milestones 1–3 can proceed directly.
- **Comment preservation** drives the token-based formatter design; without it
  we would lose the explanations in the shipped examples.
- **`yojson` dependency** is the only new opam package; it is widely available
  on OCaml 4.14/5.2 and avoids hand-rolled JSON parsing.
- **No expression-level positions**: diagnostics for nested expressions will
  point at their enclosing definition, and hover is limited to top-level
  names. This was an explicit earlier decision; improving it would require
  annotating `Ast.expr` and is not planned.
- `ravel fmt` is added as both a CLI mode and a subcommand alias; if we later
  add more subcommands, replace the flat flag parser with a real subcommand
  dispatcher.

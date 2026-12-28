# Changelog

## Unreleased

- Integrate the Hindley–Milner type checker into the run pipeline, with
  `--check`, `--dump-types`, and `--no-type-check`.
- Report parse errors with file/line/column and a source excerpt; type errors
  now carry the position of the definition or top-level expression.
- Add `--max-steps` to bound interaction-net reduction and handle Ctrl-C
  with a clean diagnostic (exit status 130).
- Add type-checker tests and document the type system in `TYPE_SYSTEM.md`.
- Add parametric ADTs (`data List a = Nil | Cons(a, List a)`) with quantified
  constructor schemes, while preserving legacy unparameterized declarations.
- Move exhaustiveness checking into the type checker and reject undeclared
  constructors by default (`--allow-undeclared-constructors` remains as the
  legacy `TDyn` escape hatch).
- Generalize top-level functions per call-graph SCC instead of as one group.
- Replace the global agent scan with an active-pair set and only reduce pairs
  with defined rules; add confluence coverage for `work_pool.rvl`.
- Implement native checked-integer `Nat` values and O(1) arithmetic primitives
  (`add`, `mul`, `eq`, `lt`, `succ`, `show_nat`), eliminating unary growth and
  stack overflows on large literals.
- Add string literals, native `String` values, `concat`, `print` (captured
  output), and output reporting in the driver/CLI.
- **Breaking:** remove the implicit prelude and `--no-prelude`. Only core
  `Bool`/`True`/`False`, `Nat`, and `String` remain built in; `Bool` is a
  built-in core type family that cannot be redeclared.
- **Breaking:** replace prelude types and helpers with importable standard
  library modules embedded at build time from `lib/*.rvl`: `List`, `Option`,
  `Result`, `Math`, `Map`, `Stack`, `Queue`, `Sort`, `Search`, and `String`.
  Public names are module-qualified (`List.map`, `Option.Option`,
  `Option.get_or`, `Math.max`, `String.print_line`, and so on).
- Expand every standard-library module with common helpers: `Math`
  (`xor`, `sub`, `clamp`, `square`, `fact`, `div`, `mod`, `gcd`, and more),
  `Option`/`Result` combinators (`map2`, `filter`, `fold`, `flatten`,
  `map_err`, `or_else`), `List` utilities (`concat`, `flat_map`,
  `fold_right`, `product`, `count`, `any`, `all`, `take`, `skip`, `range`,
  `replicate`, `zip_with`, `intersperse`), `Map` operations (`delete`,
  `update`, `map_values`, `keys`, `values`, `fold`, `merge`, `height`),
  `Stack`/`Queue` helpers (`push_all`, `enqueue_all`, `map`, `reverse`,
  `size`, `clear`), `Sort` (`sort_desc`, `is_sorted`, `merge`, `dedup_sorted`,
  `unique_sorted`), `Search` (`find_index`, `head`, `last`, `nth`, min/max,
  count/remove), and `String` (`print_nat`, `print_list`, `concat_all`,
  `join_lines`, `surround`, `quote`, `parens`, `pad_left`, `pad_right`).
- Add multi-file modules: `import Foo` resolves a sibling `Foo.rvl` first and
  falls back to the embedded standard library, qualifies names, flattens
  dependencies, and reports missing/cyclic/invalid modules. Imports inside an
  embedded library resolve only against the embedded library.
- Add syntax sugar: `if`/`then`/`else` over core `Bool`, infix `+`, `*`, `==`,
  `<` with precedence, `match ... with ...`, and nullary/multi-clause pattern
  support; `match` desugars through generated top-level helpers.
- Add `SEMANTICS.md` documenting interaction-net rules, compilation, strict
  evaluation, confluence, and optimality limits; add tests for parametric
  ADTs, the standard library, strings/output, syntax sugar, modules, native
  arithmetic, and performance/confluence regressions.
- Track planned work in `TODO.md`.

## 1.0.1 (2026-08-09)

- Initial release

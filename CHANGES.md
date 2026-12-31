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
- Fix scheduler scaling: replace linear active-pair scans with a persistent
  order-statistic treap (`min_elt_opt` for `first`, uniform rank via `kth` for
  `random`), lazily dropping ruleless inert pairs.
- Fix pattern compiler scaling: branch only on constructors relevant to the
  current column and compile a single shared default branch.
- Make readback, value printing, trace rendering, and legacy unary `Nat`
  conversion iterative to avoid OCaml stack overflows on deep values/traces.
- Make shadowing consistent between `--check` and runtime, allow user
  definitions to shadow primitive names, and hide generated `$...` names from
  values, traces, and diagnostics.
- Sequence `print` and file/stdin effects with a linear `$World` token so
  output order is stable across reduction strategies; CLI output now streams
  and preserves output printed before a runtime error. Prefix all
  compiler/runtime-internal agent symbols with `$` so user constructors cannot
  collide with them.
- Record the per-step interaction log only when tracing is requested, while
  still counting steps for every run; keep trace rendering iterative.
- Expand native primitives: `sub`, `div`, `mod`, `sum_to`, `neq`, `leq`, `gt`,
  `geq`, string equality/ordering/length/slice, file and stdin I/O, and
  `argc`/`argv`; `Math` and `String` wrappers now build on these primitives.
- Support first-class primitive values (for example `List.fold(xs, 0, add)`);
  direct overloaded comparisons accept `Nat` or `String` and default
  unconstrained variables to `Nat`, while first-class comparison values use
  the sound `(Nat, Nat) -> Bool` scheme (use `str_eq`/`str_lt` for strings).
- Add operators `-`, `/`, `%`, `>`, `<=`, `>=`, `!=`; function types in `data`
  fields (`(Nat) -> Nat`, `(Nat, Nat) -> Nat`); and nested unparenthesized
  `match` arms.
- Add short-circuiting `&&`/`||` operators (parsed into `Bool` matches) with
  precedence below comparisons, so `False && loop(0)` and `True || loop(0)`
  terminate. `Math.and`/`Math.or` remain ordinary strict helpers unaffected by
  imports or shadowing.
- CLI: accept `-- PROGRAM_ARGS...` and update `--help` syntax/options text.
- Add regression tests for scheduler/pattern performance, stack-safe rendering,
  shadowing, internal-name sanitization, operators/function types/nested
  matches, first-class primitives, overloaded comparisons, short-circuiting,
  I/O, print ordering, partial output before errors, and CLI arguments.
- Add `examples/functions_and_operators.rvl` as a concise tour of the new
  syntax and first-class primitive features.
- Publish releases only from pushed `v*` version tags or manual dispatch with
  an existing tag; the workflow no longer bumps versions or pushes tags from
  `main`. It verifies the tag, publishes the GitHub release, and submits the
  opam package from the `tuesdayjz/opam-repository` fork, with tokens scoped
  to publish/submit steps and actions pinned to full commit SHAs.

## 1.0.1 (2026-08-09)

- Initial release

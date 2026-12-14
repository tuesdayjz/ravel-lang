# TODO

Roadmap beyond the current release. P0 items (type-checker integration,
uniform error reporting with source positions, type-checker tests, and a
reduction step limit) are implemented; everything below is planned work.

## P1 — Make programs practical

- [ ] **Standard library**: lists, options, booleans, comparison, arithmetic
      helpers shipped as a prelude (or built-in rules). `add` is currently
      the only built-in.
- [ ] **Strings and output**: string literals, `print` / other primitives as
      interaction-net rules. Today values are constructor trees only and the
      only output is `value_to_string` of the final normal form.
- [ ] **Efficient arithmetic**: `Nat` is unary (`Z`/`S`), so even modest
      numbers build enormous nets. Add a binary/builtin natural with its own
      reduction rules, or native `+`/`*`.
- [ ] **Modules / multi-file programs**: `import` (or similar) plus top-level
      name namespacing. Programs are single-file today.
- [ ] **Ergonomic syntax sugar**: `if`/`then`/`else` over `data Bool`,
      infix operators (`+`, `==`, `<`), `match` expressions, string/integer
      literal sugar.

## P2 — Developer experience

- [ ] **REPL** (`ravel repl`): interactive evaluation with net inspection.
- [ ] **Documentation**: language reference, tutorial, reading `--trace`
      output, `TYPE_SYSTEM.md` companion guides.
- [ ] **Formatter** (`ravel fmt`) and **LSP** (reuse `--dump-types`),
      plus editor grammars (tree-sitter / TextMate). See `TOOLING_PLAN.md`
      for the implementation plan.
- [ ] **Examples gallery**: expand `examples/` with one focused sample per
      feature (stdlib-style ADTs, closures, pattern matching, `dup`/`drop`,
      declared families, type signatures) and exercise them as regression
      fixtures in `test/cases`, not just as demos.
- [ ] **Debugging aids**: DOT/Graphviz export for `--dump-net`, step-count
      profiling, per-rule firing statistics.
- [ ] **Release engineering**: keep `CHANGES.md` updated, publish to the opam
      repository, version tags, container/binary distribution.
- [ ] **Wall-clock timeout** (`--timeout N`): abort reduction after N seconds,
      complementing the deterministic `--max-steps` bound. Uses wall time, so
      results depend on machine load; requires adding the `Unix` dependency.
- [ ] **CI hardening**: macOS runner, `dune build @fmt`, coverage, and a
      performance regression harness.

## P3 — Language / research features

- [ ] **Parallel reduction**: interaction nets are inherently parallel;
      multi-core scheduling would be a differentiator.
- [ ] **Richer type system**: partial linear-use checking for `dup`/`drop`,
      row polymorphism, type-class-like resolution for ad-hoc polymorphism
      (`compare` over user data types).
- [ ] **Polymorphic mutually recursive groups**: the current generalization
      treats variables shared with other group members as ambient, so
      mutually recursive functions come out monomorphic.
- [ ] **Type-checker strictness options**: warn on unused variables
      (`reused_variable.rvl` / `unused_variable.rvl` fixtures exist but are
      not enforced), reject undeclared constructors instead of the `TDyn`
      escape hatch.

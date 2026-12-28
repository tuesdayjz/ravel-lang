# TODO

Roadmap beyond the current release. P0 items (type-checker integration,
uniform error reporting with source positions, type-checker tests, and a
reduction step limit), the P1 foundations below, and the P1.5 standard-library
checkpoint are implemented. Everything under P2/P3 is planned work. The P1
ordering was a dependency order: type-system and runtime foundations landed
before the standard library and syntax sugar built on them; the library was
moved out of the prelude before starting the P2 REPL.

## P1 — Make programs practical

Ordered foundations first; do not start later items before earlier ones.

- [x] **Type-checker soundness**: add the field variables of declared
      constructors to the ambient set used by top-level generalization.
      Regression test: `typecheck_constructor_field_not_generalized` rejects
      `add(unbox(Box(fun(y) = y)), 1)`.
- [x] **Exhaustiveness in the checker**: move exhaustiveness validation into
      the type-checking phase so `--check` catches non-exhaustive matches too.
      Undeclared constructors are rejected by default;
      `--allow-undeclared-constructors` retains the legacy `TDyn` opt-out.
- [x] **Call-graph SCC generalization**: split top-level functions into SCCs
      and generalize in dependency order. Covered by
      `typecheck_scc_generalization_allows_independent_uses` and
      `typecheck_polymorphic_let`.
- [x] **Parametric ADTs**: `data List a = Nil | Cons(a, List a)` and
      `data Option a = None | Some(a)` are supported. Constructor schemes
      quantify their type parameters; unification compares `TAdt` arguments.
      Legacy unparameterized `data T = C` declarations without field types
      keep the old monomorphic behavior. Covered by
      `typecheck_parametric_adt_signatures`, `typecheck_parametric_constructor_mismatch`,
      and `eval_parametric_tree`.
- [x] **Active-pair queue**: the net maintains a `PairSet` of active pairs
      updated on every connect/remove instead of scanning all agents, and the
      reducer picks only from reducible pairs. `add(100000000, 1)` is a
      constant-size native interaction rather than a unary net, and
      `sum_to(200)` scales linearly. Covered by `eval_native_arithmetic`,
      `eval_huge_native_nat`, `eval_sum_to_scaling`, and `confluence_work_pool`.
- [x] **Formal semantics document**: `SEMANTICS.md` records the agent model,
      reduction rules, compilation pipeline, current strict evaluation
      strategy (`drop loop(0) in 1` does not terminate), confluence, and the
      sharing/optimal-reduction limitation. The confluence regression test
      `confluence_work_pool` reduces `work_pool.rvl` to `86` in `116` steps
      under `first` and `random` seeds 1 and 7.
- [x] **Standard library helpers**: originally delivered as an embedded
      prelude; superseded by the P1.5 checkpoint below, which keeps only core
      `Bool` in the language and moves helpers into importable modules.
- [x] **Strings and output**: string literals, native `String` payloads,
      `concat`, `print` (returning `Nat(0)`), `show_nat`, and captured output
      via `Driver.run_result.output`; `String.print_line` is a library helper.
      Covered by `eval_strings_output` and
      `typecheck_string_and_output_primitives`.
- [x] **Efficient arithmetic**: `Nat` values are native checked OCaml `int`
      payloads; surface `0`/`succ(...)` and zero/successor patterns remain.
      Primitive add/mul/eq/lt/succ/show_nat rules run on payloads in `O(1)`
      interactions (checked overflow raises a runtime error). Covered by
      `eval_native_arithmetic`, `eval_huge_native_nat`, and
      `eval_sum_to_scaling`.
- [x] **Modules / multi-file programs**: `import Foo` resolves sibling
      `Foo.rvl` first, then the embedded standard library, qualifies its
      types/constructors/functions with `Foo.`, and flattens modules in
      dependency order. Qualified references work in values, constructors,
      patterns, and types. Missing, cyclic, and top-level-expression modules
      are reported as compile errors. Covered by `eval_modules`,
      `eval_modules_nested_imports`, `module_with_main_rejected`,
      `missing_module_reported`, and `cyclic_module_import_reported`.
- [x] **Ergonomic syntax sugar**: `if`/`then`/`else` over core `Bool`,
      infix `+`, `*`, `==`, `<` with precedence (`*` > `+` > comparisons),
      single-scrutinee `match ... with ... | ...`, string/int literals, and
      `match` desugaring to generated top-level helper functions (sharing the
      normal clause/exhaustiveness/typing pipeline). Covered by
      `eval_syntax_sugar`, `typecheck_match_non_exhaustive`, and
      `typecheck_if_condition_is_bool`.

## P1.5 — Standard library checkpoint (before P2)

- [x] **Core `Bool` only**: `Bool`/`True`/`False` are built-in alongside
      `Nat` and `String`; `src/prelude.ml` and `--no-prelude` are removed.
      Structure declarations such as `data Flag = Flag(Bool)` work, while
      redeclaring `Bool`, `True`, or `False` is rejected.
- [x] **Embedded standard library**: ordinary Ravel sources in `lib/*.rvl`
      are embedded at build time by `tools/gen_stdlib.ml` (no hand-copied
      source table). Modules: `List`, `Option`, `Result`, `Math`, `Map`,
      `Stack`, `Queue`, `Sort`, `Search`, and `String`, exposed through
      qualified APIs (`List.map`, `Option.Option`, `Map.insert`, and so on),
      with expanded helper APIs for collections, maps, sorting, searching,
      strings, and arithmetic.
- [x] **Resolution and migration**: sibling `.rvl` files take precedence over
      embedded modules; embedded transitive imports resolve only against the
      embedded library. Tests/examples use explicit qualified imports, and
      `examples/stdlib_tour.rvl` exercises several modules together. Covered
      by `test/test_library.ml`, `eval_stdlib_list_option`,
      `eval_logic_arith`, `eval_modules`, and the examples gallery.

## P2 — Developer experience

- [ ] **REPL** (`ravel repl`): interactive evaluation with net inspection.
- [ ] **Documentation**: language reference, tutorial, and a guide to reading
      `--trace` output, complementing the existing `TYPE_SYSTEM.md` and
      `SEMANTICS.md`.
- [ ] **Formatter** (`ravel fmt`) and **LSP** (reuse `--dump-types`),
      plus editor grammars (tree-sitter / TextMate). See `TOOLING_PLAN.md`
      for the implementation plan. The P1 syntax is settled, so these can
      start without blocking on further language work.
- [ ] **Examples gallery**: expand `examples/` with one focused sample per
      feature (standard-library modules, ADTs, closures, pattern matching,
      `dup`/`drop`, declared families, type signatures) and exercise them as
      regression fixtures in `test/cases`, not just as demos.
- [ ] **Debugging aids**: DOT/Graphviz export for `--dump-net`, step-count
      profiling, per-rule firing statistics.
- [ ] **Release engineering**: keep `CHANGES.md` updated, publish to the opam
      repository, version tags, container/binary distribution.
- [ ] **Wall-clock timeout** (`--timeout N`): abort reduction after N seconds,
      complementing the deterministic `--max-steps` bound. Uses wall time, so
      results depend on machine load; requires adding the `Unix` dependency.
- [ ] **CI hardening**: macOS runner, `dune build @fmt`, coverage, and a
      wall-clock performance regression harness (deterministic step-count
      regressions are already covered in `test/test_eval.ml`).

## P3 — Language / research features

- [ ] **Parallel reduction**: interaction nets are inherently parallel;
      multi-core scheduling would be a differentiator. Builds on the
      active-pair queue from P1.
- [ ] **Optimal reduction**: make sharing real so reduction matches the
      interaction-net ideal (Lévy-optimal reduction) instead of duplicating
      work. The runtime installs `Dup`/`Dup` annihilation and commutation
      rules, but compiler-generated nets do not exercise them: values flow
      from the constructor side and closure bodies are re-netted at each
      application, so duplicated work is rebuilt rather than shared. Requires
      a compiled form that shares closure nets; add tests that compare shared
      step counts against the current implementation. Depends on the P1
      active-pair set and `SEMANTICS.md`.
- [ ] **Optimal evaluation strategy**: move from the current strict strategy,
      where `drop loop(0) in 1` diverges (documented in `SEMANTICS.md`), to a
      demand-driven (call-by-need) strategy so discarded computations are
      never reduced and that program evaluates to `1`. Implement it in the net
      wiring/compilation, not as a host-language shortcut, and update the
      formal semantics document.
- [ ] **Richer type system**: partial linear-use checking for `dup`/`drop`,
      row polymorphism, type-class-like resolution for ad-hoc polymorphism
      (`compare` over user data types).
- [ ] **Type-checker strictness options**: warn on unused variables
      (`reused_variable.rvl` / `unused_variable.rvl` fixtures exist but are
      not enforced). Rejecting undeclared constructors is P1, not P3.

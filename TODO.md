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
- [x] **Active-pair queue**: the net maintains a persistent order-statistic
      treap `PairSet` updated on every connect/remove instead of scanning all
      agents, and the reducer picks only from reducible pairs. `first` uses
      the minimum pair and `random` selects by uniform rank, both `O(log W)`;
      pairs with no rule are permanently inert and dropped lazily.
      `add(100000000, 1)` is a constant-size native interaction rather than a
      unary net, and `sum_to(200)` scales linearly. Covered by
      `eval_native_arithmetic`, `eval_huge_native_nat`, `eval_sum_to_scaling`,
      `confluence_work_pool`, and `eval_fib_18_performance`.
- [x] **Formal semantics document**: `SEMANTICS.md` records the agent model,
      reduction rules, compilation pipeline, current strict evaluation
      strategy (`drop loop(0) in 1` does not terminate) with the direct
      `Math.and`/`Math.or` short-circuit exception, world-token effect ordering,
      confluence, and the sharing/optimal-reduction limitation. The confluence
      regression test `confluence_work_pool` reduces `work_pool.rvl` to `86`
      in `117` steps under `first` and `random` seeds 1 and 7.
- [x] **Standard library helpers**: originally delivered as an embedded
      prelude; superseded by the P1.5 checkpoint below, which keeps only core
      `Bool` in the language and moves helpers into importable modules.
- [x] **Strings and output**: string literals, native `String` payloads,
      `concat`, `print` (returning `Nat(0)`), `show_nat`, string
      length/slice/equality/comparison primitives, and captured output via
      `Driver.run_result.output`; `String.print_line` and the rest of `String`
      are library helpers over native primitives. Print ordering is threaded
      through a linear `World` token, so output is source-ordered under every
      reduction strategy and CLI output is streamed before later runtime
      errors. Covered by `eval_strings_output`,
      `typecheck_string_and_output_primitives`, `eval_print_order_and_output`,
      and `library_cli`.
- [x] **Efficient arithmetic**: `Nat` values are native checked OCaml `int`
      payloads; surface `0`/`succ(...)` and zero/successor patterns remain.
      Primitive `add`, `mul`, `sub`, `div`, `mod`, `sum_to`, comparison,
      `succ`, and `show_nat` rules run on payloads in `O(1)` interactions
      (checked overflow raises a runtime error; division by zero returns `0`).
      Comparisons are overloaded over `Nat` and `String`; `Math` wrappers reuse
      the native primitives. Covered by `eval_native_arithmetic`,
      `eval_huge_native_nat`, `eval_sum_to_scaling`, `eval_operator_suite`, and
      `eval_native_string_and_math_helpers`.
- [x] **Modules / multi-file programs**: `import Foo` resolves sibling
      `Foo.rvl` first, then the embedded standard library, qualifies its
      types/constructors/functions with `Foo.`, and flattens modules in
      dependency order. Qualified references work in values, constructors,
      patterns, and types. Missing, cyclic, and top-level-expression modules
      are reported as compile errors. Covered by `eval_modules`,
      `eval_modules_nested_imports`, `module_with_main_rejected`,
      `missing_module_reported`, and `cyclic_module_import_reported`.
- [x] **Ergonomic syntax sugar**: `if`/`then`/`else` over core `Bool`,
      infix `+`, `-`, `*`, `/`, `%`, `==`, `!=`, `<`, `<=`, `>`, `>=` with
      precedence (`* / %` > `+ -` > comparisons), single-scrutinee
      `match ... with ... | ...` including nested unparenthesized arms,
      function types in `data` fields (`(Nat) -> Nat`, `(Nat, Nat) -> Nat`),
      string/int literals, and `match` desugaring to generated top-level helper
      functions (sharing the normal clause/exhaustiveness/typing pipeline).
      Covered by `eval_syntax_sugar`, `eval_operator_suite`,
      `eval_nested_unparenthesized_match`, `eval_function_type_in_data`,
      `typecheck_match_non_exhaustive`, `typecheck_function_type_fields`,
      `parse_new_operators_and_precedence`, and `parse_function_types_in_data`.
- [x] **Pattern compiler scaling**: decision-tree switches branch only on
      constructors relevant to the current column and share one compiled
      default branch instead of testing every constructor in a family.
      Covered by `eval_pattern_default_branch_and_wide_match`.
- [x] **Stack-safe rendering**: readback, value printing, trace rendering,
      and legacy unary `Nat` conversion are iterative, so deep results and
      long traces do not overflow the OCaml stack. Covered by
      `iterative_readback_value_and_trace`.
- [x] **First-class primitives**: primitive names are valid first-class
      values (`List.fold(xs, 0, add)`, `apply2(eq, ...)`) with polymorphic
      comparison schemes; `--check` and runtime resolve shadowed bindings
      consistently. Covered by `eval_first_class_primitives`,
      `eval_shadowing_restores_outer_binding`, and
      `typecheck_first_class_primitive`.
- [x] **Short-circuit boolean helpers**: direct `Math.and`/`Math.or` calls
      lower to matches so the right operand is only demanded when needed;
      `Math.and(False, loop(0))` terminates under a small step budget.
      Covered by `eval_short_circuit_boolean_helpers`.
- [x] **I/O and CLI program arguments**: `read_line`, `read_stdin`,
      `read_file`, `write_file`, `argc`, and `argv` are native world-threaded
      primitives; the CLI streams output and accepts `-- PROGRAM_ARGS...`.
      Covered by `eval_file_io_primitives` and `library_cli`.
- [x] **Diagnostics hygiene**: generated `$match_*`, `$function:*`,
      `$closure:*`, and `$prim:*` names are sanitized in values, traces, and
      user-facing errors. Covered by `internal_names_hidden_in_values_and_traces`.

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

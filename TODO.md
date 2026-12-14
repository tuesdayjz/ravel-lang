# TODO

Roadmap beyond the current release. P0 items (type-checker integration,
uniform error reporting with source positions, type-checker tests, and a
reduction step limit) are implemented; everything below is planned work.
The ordering within P1 is a dependency order: the type-system and runtime
foundations come before the standard library and syntax sugar that build on
them. Tooling waits for the syntax to settle.

## P1 — Make programs practical

Ordered foundations first; do not start later items before earlier ones.

- [ ] **Type-checker soundness**: add the field variables of declared
      constructors to the ambient set used by top-level generalization. Today
      `def unbox(Box(x)) = x` infers `forall a. Box -> a`, so
      `add(unbox(Box(fun(y) = y)), 1)` passes `--check` and gets stuck at
      runtime. Add a regression test for this case.
- [ ] **Exhaustiveness in the checker**: move
      `Compiler.validate_exhaustiveness` into the type-checking phase so
      `--check` catches non-exhaustive matches too. Decide the `TDyn` policy:
      reject undeclared constructors by default, with an opt-out flag if
      backward compatibility is needed. Today `add(Foo, 1)` passes `--check`
      and gets stuck at runtime.
- [ ] **Call-graph SCC generalization**: split top-level functions into SCCs
      and generalize in dependency order. The current single group makes even
      unrelated functions monomorphic relative to each other (`id` shared
      between `a(0)` and `b(Nil)` conflicts). This is a prerequisite for a
      usable standard library.
- [ ] **Parametric ADTs**: allow `data List a = Nil | Cons(a, List a)` so list
      element types are not global. Needed before the standard library.
- [ ] **Active-pair queue**: `Interaction_net.step` scans every agent on each
      step; `sum_to` grows super-linearly in wall time (n=80: 6,722 steps /
      2.3 s; n=200: 129 s). Maintain a queue/set of active pairs instead, and
      add a performance regression harness. Also investigate `Stack_overflow`
      on `add(100000000, 1)`. This prepares for parallel reduction.
- [ ] **Formal semantics document**: record the reduction rules, the current
      strict evaluation strategy (`drop loop(0) in 1` does not terminate), and
      the observed behavior that `Dup`/`Dup` interactions never fire (values
      flow from the constructor side; closure bodies are re-netted on each
      application, so this is not optimal reduction). The target strategies
      are tracked as "Optimal reduction" and "Optimal evaluation strategy" in
      P3. Add a confluence
      regression test: `work_pool.rvl` takes 380 steps under `first` and
      `random` (seeds 1 and 7); interaction nets are strongly confluent up to
      renaming when each symbol pair has at most one rule.
- [ ] **Standard library**: lists, options, booleans, comparison, arithmetic
      helpers shipped as a prelude (or built-in rules). `add` is currently
      the only built-in. Depends on SCC generalization and parametric ADTs.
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
      literal sugar. Freeze the final syntax before starting tooling.

## P2 — Developer experience

- [ ] **REPL** (`ravel repl`): interactive evaluation with net inspection.
- [ ] **Documentation**: language reference, tutorial, reading `--trace`
      output, `TYPE_SYSTEM.md` companion guides, and the formal semantics
      document from P1.
- [ ] **Formatter** (`ravel fmt`) and **LSP** (reuse `--dump-types`),
      plus editor grammars (tree-sitter / TextMate). See `TOOLING_PLAN.md`
      for the implementation plan. Blocked on the syntax freeze in P1;
      TextMate grammar can start earlier if it is kept in sync.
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
      multi-core scheduling would be a differentiator. Builds on the
      active-pair queue from P1.
- [ ] **Optimal reduction**: make sharing real so reduction matches the
      interaction-net ideal (Lévy-optimal reduction) instead of duplicating
      work. Today `Dup`/`Dup` interactions never fire (values always flow from
      the constructor side) and closure bodies are re-netted at each
      application, so the same argument is rebuilt rather than shared.
      Requires proper `Dup` interaction rules and a compiled form that shares
      closure nets; add tests that compare shared step counts against the
      current implementation. Depends on the P1 active-pair queue and formal
      semantics document.
- [ ] **Optimal evaluation strategy**: move from the current strict strategy,
      where `drop loop(0) in 1` diverges, to a demand-driven (call-by-need)
      strategy so discarded computations are never reduced and that program
      evaluates to `1`. Implement it in the net wiring/compilation, not as a
      host-language shortcut, and document the resulting strategy in the
      formal semantics document.
- [ ] **Richer type system**: partial linear-use checking for `dup`/`drop`,
      row polymorphism, type-class-like resolution for ad-hoc polymorphism
      (`compare` over user data types).
- [ ] **Type-checker strictness options**: warn on unused variables
      (`reused_variable.rvl` / `unused_variable.rvl` fixtures exist but are
      not enforced). Rejecting undeclared constructors is P1, not P3.

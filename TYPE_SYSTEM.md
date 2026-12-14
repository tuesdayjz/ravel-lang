# Ravel's type system

Ravel runs a Hindley–Milner (Algorithm W) type checker on the parsed program
_before_ closure conversion and interaction-net compilation. The checker lives
in `src/type_checker.ml`; the type representation and unifier live in the
AST-independent `src/types.ml`.

## Known soundness gaps (P1 blockers)

The checker currently accepts programs that later get stuck at runtime;
these are tracked in `TODO.md` and must be fixed before the language can be
described as sound:

- **Constructor field variables are generalized.** `data Box = Box` gives the
  field a single shared variable; `def unbox(Box(x)) = x` currently infers
  `forall a. Box -> a`, so `add(unbox(Box(fun(y) = y)), 1)` passes `--check`
  and then fails with `No rule defined for $closure >< Add`. The field
  variables of declared constructors must be added to the ambient set used by
  generalization.
- **Undeclared constructors are `TDyn`.** `add(Foo, 1)` type-checks and gets
  stuck at runtime. This is intentional today, but the default should become
  "reject undeclared constructors" (with an opt-out flag if needed).
- **Exhaustiveness is not checked by `--check`.** Non-exhaustive matches are
  rejected only by `Compiler.validate_exhaustiveness`, so they pass `--check`
  and fail during compilation. This check needs to move to the checker.
- **All top-level functions form one generalization group.** Even unrelated
  functions unify through shared placeholders (`def a(y) = id(0)` and
  `def b(y) = id(Nil)` conflict). Grouping must be split into call-graph SCCs,
  generalized in dependency order.

## Types

| Type | Meaning |
| --- | --- |
| `Nat` | Built-in unary naturals (`Z`/`S`, written `0`/`succ(...)`) |
| `TAdt name` | Nominal, non-parametric `data` family |
| `TArrow(args, result)` | Multi-argument function: Ravel supplies all arguments at once |
| `TDyn` | Unchecked escape hatch (undeclared constructor families) |
| `TVar` | Mutable unification variable |

Schemes (`forall a b. ty`) are used for let-bound and top-level bindings.
Instantiation replaces quantified variables with fresh ones; generalization
quantifies variables that are free in the binding but not in the environment.

## Constructors

The checker reuses `Compiler.collect_program_constructors` and
`Compiler.build_constructor_families`, so it sees the same constructors and
families as the backend:

- `Z : Nat`, `S : (Nat) -> Nat`;
- constructors declared in a `data` block return that family's `TAdt`;
- undeclared constructors return `TDyn`, which unifies with anything and never
  binds the variable on the other side. Field types are shared globally per
  constructor, making declared families monomorphic, as in the compiler's
  existing arity checks. `TDyn` is an unchecked escape hatch, not a sound type
  (see "Known soundness gaps" above).

## Bindings and recursion

Top-level functions are currently grouped by name regardless of declaration
order (the interaction-net backend is order-independent too). Each group member
gets a fresh monomorphic placeholder; all clauses of all members are checked
against those placeholders; then each placeholder is generalized with the
other placeholders treated as ambient. This is the usual treatment of a
mutually recursive `let rec ... and ...` group, but applying it to the whole
program makes even independent functions monomorphic with respect to each
other (see "Known soundness gaps"). The plan is to split the call graph into
SCCs and generalize each SCC after its dependencies.

Inside expressions:

- `let` generalizes with respect to the environment (let-polymorphism);
- lambda parameters, `dup` binders, and pattern binders are monomorphic;
- `dup` gives both names the same type; `drop` only checks its value;
- `add` is built in and requires two `Nat` arguments;
- pattern matching unifies each pattern with the corresponding parameter type
  and rejects duplicate parameter names.

There is no linear-usage typing: using a variable zero, one, or many times is
always allowed, because the compiler inserts `Era`, wires, or `Dup` trees from
the use count.

## Diagnostics and tooling

Type errors are reported as compile errors with the position of the definition
or top-level expression being checked, for example:

```text
$ ravel --check -e 'def f(x, x) = x

f(0, 0)'
<expr>: type error at line 1, column 1: in function 'f': parameter 'x' is bound more than once
```

Parse errors carry an exact line/column and a source excerpt instead:

```text
<expr>:1:9: parse error: expected ',' or ')' in function pattern list
1 | def f(0 = 0
            ^
```

CLI flags:

- `ravel --check FILE.rvl` — parse and type-check only;
- `ravel --dump-types FILE.rvl` — print inferred signatures (e.g. `id : forall a. (a) -> a`) and stop;
- `ravel --no-type-check FILE.rvl` — bypass the checker and use the backend's
  own arity/name checks only.

## Known limitations

- Positions are recorded per definition and per top-level expression, not per
  sub-expression.
- Every top-level function is effectively monomorphic with respect to every
  other: generalization treats all other placeholders as ambient.
- No local type annotations, type classes, or polymorphic `data` parameters.
- `TDyn` makes undeclared constructor families entirely unchecked (this keeps
  existing programs valid; declaring a `data` block opts into full checking).
- Non-exhaustive patterns are only rejected during compilation, not by
  `--check`.

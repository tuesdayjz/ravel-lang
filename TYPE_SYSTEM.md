# Ravel's type system

Ravel runs a Hindley–Milner (Algorithm W) static type checker on the program
after module flattening and desugaring, and before closure conversion and
interaction-net compilation. The checker lives in
`src/type_checker.ml`; the type representation and unifier live in the
AST-independent `src/types.ml`. Primitive names, arities, and type schemes are
centralized in `src/primitives.ml`.

## Types

| Type | Meaning |
| --- | --- |
| `TNat` | Built-in natural numbers, stored as checked machine integers at runtime |
| `TString` | Built-in strings |
| `TAdt (name, args)` | Nominal algebraic data type with type arguments, e.g. `List.List Nat` or `Map.Tree a`; core `Bool` is `TAdt ("Bool", [])` |
| `TArrow (arg_types, result)` | Multi-argument function value or function-typed data field; Ravel supplies all arguments at once |
| `TVar` | Mutable unification variable |
| `TDyn` | Unchecked escape hatch for undeclared constructors (`--allow-undeclared-constructors`) |

`Bool` is a core built-in type with the constructors `True` and `False`; it
is always available alongside `Nat` and `String` and cannot be redeclared.
Schemes `forall a b. ty` are used for let-bound and top-level bindings.
Instantiation replaces quantified variables with fresh variables;
generalization quantifies variables free in the binding but not in the ambient
environment.

## Constructors and parametric data

The checker reuses the compiler's constructor discovery and family tables so
the static and dynamic views of constructor names and arities agree. For a
declaration with explicit field types such as

```ravel
data Pair a b = Pair(a, b)
data List a = Nil | Cons(a, List a)
data Box = Box((Nat) -> Nat)
data Binary = Binary((Nat, Nat) -> Nat)
```

the type parameters become fresh variables per constructor and are quantified
in the constructor scheme:

```text
Pair : forall a b. (a, b) -> Pair a b
Nil  : forall a. List a
Cons : forall a. (a, List a) -> List a
```

The core `True` and `False` constructors have scheme `Bool` (nullary fields);
the checker seeds them, along with `Z`/`S`, into its constructor table and
rejects user declarations that reuse `Bool`, `True`, or `False`. Data fields
can use `Bool` directly, as in `data Flag = Flag(Bool)`.

Unification compares `TAdt` names nominally and recursively unifies their type
arguments. Type definitions are checked for duplicate names, duplicate type
parameters, and unknown field types. Imported library types are ordinary
qualified names in schemes, e.g. `List.List a`, `Option.Option a`,
`Result.Result a e`, and `Map.Tree a`.

Legacy declarations without explicit field parentheses
(`data Option = None | Some`) keep their old behavior: constructor field
variables are shared globally and treated as ambient during generalization.
This preserves old programs but means such constructors are monomorphic
rather than parametric. Explicit field types opt into the parametric scheme.

Undeclared constructors are rejected by default with a compile error.
Passing `--allow-undeclared-constructors` restores the legacy unchecked
`TDyn` behavior; `TDyn` unifies with anything and never binds the opposite
type variable. It is intentionally unsound and only an escape hatch.

## Primitive operations

`src/primitives.ml` defines the signatures and runtime symbols for built-ins:

| Primitive | Type |
| --- | --- |
| `add`, `mul`, `sub`, `div`, `mod` | `(Nat, Nat) -> Nat` |
| `sum_to` | `(Nat) -> Nat` |
| `eq`, `neq`, `lt`, `leq`, `gt`, `geq` | `(a, a) -> Bool` at direct call sites for `a` = `Nat` or `String`; first-class scheme `(Nat, Nat) -> Bool` |
| `print` | `(String) -> Nat` |
| `concat` | `(String, String) -> String` |
| `show_nat` | `(Nat) -> String` |
| `str_eq`, `str_lt` | `(String, String) -> Bool` |
| `str_length` | `(String) -> Nat` |
| `str_slice` | `(String, Nat, Nat) -> String` |
| `read_line`, `read_stdin` | `() -> String` |
| `read_file` | `(String) -> String` |
| `write_file` | `(String, String) -> Nat` |
| `argc` | `() -> Nat` |
| `argv` | `(Nat) -> String` |

`succ(expr)` is typed as `Nat -> Nat`. Infix operators are lowered by the
parser: `+`, `-`, `*`, `/`, and `%` become `add`, `sub`, `mul`, `div`, and
`mod`; `==`, `!=`, `<`, `<=`, `>`, and `>=` become `eq`, `neq`, `lt`, `leq`,
`gt`, and `geq`. `if c then a else b` and the short-circuiting `&&`/`||` operators are lowered
to matches over `Bool` (`True`/`False`) before type checking, in precedence
order `* / %` > `+ -` > comparisons > `&&` > `||`.

Primitives are also first-class environment entries, so a bare primitive name
such as `add` or `eq` infers its scheme and can be passed to higher-order
functions. For overloaded comparisons, a direct call unifies both operand
types, accepts `Nat` or `String`, and defaults an unconstrained type variable
to `Nat`. First-class comparison values are restricted to the sound
monomorphic scheme `(Nat, Nat) -> Bool` (a single polymorphic scheme would
admit unsupported types); use `str_eq` or `str_lt` for first-class string
comparisons. User `def`s and `let`-bound names may shadow primitive names;
the checker consults the local/top-level environment before the primitive
table, matching the compiler's resolution. `Math.and` and `Math.or` are
ordinary strict library functions and are not desugared by name; only the
`&&` and `||` syntax short-circuits, so importing or shadowing `Math` cannot
change operator semantics.

## Bindings and recursion

Top-level functions are grouped by name and ordered by a call-graph SCC
computation (Tarjan's algorithm). Each SCC gets fresh monomorphic placeholder
types, every clause of every function in the SCC is checked against those
placeholders, and the placeholders are then generalized once the SCC's
dependencies have already been checked and generalized. This allows unrelated
functions to be polymorphic with respect to each other while keeping mutually
recursive definitions monomorphic within their SCC.

Inside expressions:

- `let` generalizes with respect to the environment (let-polymorphism);
- lambda parameters, `dup` binders, and pattern binders are monomorphic;
- `dup` gives both names the same type; `drop` only checks its value;
- pattern matching unifies each pattern with the corresponding parameter type
  and rejects duplicate parameter binders;
- application checks that the callee has an arrow of the argument count and
  unifies argument types with the domains;
- primitive applications check exact arity and unify each argument with its
  expected type.

There is no linear-usage typing: using a variable zero, one, or many times is
always allowed, because the compiler inserts `$Era`, wires, or `Dup` trees
from the use count.

## Exhaustiveness

`if` and `match` expressions are desugared into generated top-level helper
functions before checking. The checker then runs the compiler's decision-tree
and exhaustiveness validation (`Compiler.check_exhaustiveness`), so `--check`
rejects non-exhaustive function clauses and non-exhaustive `match` arms before
evaluation. For an ADT column, every constructor of the family must be covered
or a variable/wildcard fallback present.

## Diagnostics and tooling

Type errors are raised as compile errors carrying the position of the
definition or top-level expression being checked, for example:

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

- `ravel --check FILE.rvl` — parse, desugar, type-check, and check
  exhaustiveness only;
- `ravel --dump-types FILE.rvl` — print inferred signatures of visible
  top-level functions and stop;
- `ravel --no-type-check FILE.rvl` — bypass the checker and rely on the
  backend's own arity/name/exhaustiveness checks;
- `ravel --allow-undeclared-constructors FILE.rvl` — legacy `TDyn` escape
  hatch for undeclared constructors.

## Known limitations

- Positions are recorded per definition and per top-level expression, not per
  sub-expression.
- No local type annotations, type classes, or row polymorphism.
- `TDyn` (only with `--allow-undeclared-constructors`) makes undeclared
  constructor families unchecked.
- Legacy unparameterized `data T = C | D` constructors without explicit field
  types remain monomorphic; use `data T a = C | D(a)` for parametric types.
- Built-in arithmetic and string primitives are monomorphic, and overloaded
  comparisons are special-cased over `Nat` and `String` only; there are no
  general type classes, so comparing user-defined data types requires an
  explicit helper.
- There is no linear-use or unused-variable enforcement yet.

# Ravel

Ravel is a small functional language that compiles to interaction nets.

## Features

- Parametric algebraic data types: `data List a = Nil | Cons(a, List a)`,
  including function-typed fields such as `data Box = Box((Nat) -> Nat)`
- Deep, multi-argument pattern matching and nested `match` expressions
- Static Hindley–Milner type inference with polymorphic top-level functions
- First-class named functions, lambdas, lexical closures, and primitive values
- Infix operators (`+`, `-`, `*`, `/`, `%`, `==`, `!=`, `<`, `<=`, `>`, `>=`,
  `&&`, `||`), short-circuiting boolean logic, `if`/`then`/`else`, and literals
- Native arithmetic (`Nat` stored as a machine integer with checked overflow),
  native string operations and comparisons, and short-circuiting `&&`/`||`
- Strings, `concat`, `print`, `show_nat`, and a captured output buffer
- File and standard-input/output primitives plus CLI program arguments
- Core booleans (`Bool`, `True`, `False`) plus built-in `Nat` and `String`
- Embedded standard library modules loaded with `import`: `List`, `Option`,
  `Result`, `Math`, `Map`, `Stack`, `Queue`, `Sort`, `Search`, `String`
- Multi-file programs via sibling `import`s, with local files overriding
  same-named standard library modules
- Automatic sharing and erasure via labeled `Dup` and `$Era` agents
- Explicit `dup` and `drop` for low-level control
- Deterministic (`first`) or `random` interaction-net reduction

## Syntax

```text
program      ::= import* typedef* definition* expr
import       ::= import MODULE_NAME
typedef      ::= data TYPE_NAME type_param* = constructor ('|' constructor)*
type_param   ::= NAME
constructor  ::= CONSTRUCTOR | CONSTRUCTOR(type, ...)
type         ::= TYPE_NAME type_atom* | NAME | (type)
               | type_atom -> type
               | (type, type, ...) -> type
definition   ::= def NAME(pattern[, pattern ...]) = expr

pattern      ::= 0
               | succ(pattern)
               | CONSTRUCTOR(pattern, ...)
               | CONSTRUCTOR
               | NAME
               | _

expr         ::= INT | STRING
               | NAME | CONSTRUCTOR | succ(expr)
               | expr(expr, ...) | CONSTRUCTOR(expr, ...)
               | fun(NAME[, NAME ...]) = expr
               | let NAME = expr in expr
               | dup expr as NAME, NAME in expr
               | drop expr in expr
               | if expr then expr else expr
               | match expr with [|] pattern -> expr (| pattern -> expr)*
               | expr + expr | expr - expr | expr * expr | expr / expr
               | expr % expr | expr == expr | expr != expr
               | expr < expr | expr <= expr | expr > expr | expr >= expr
               | expr && expr | expr || expr
               | (expr)
```

`*`, `/`, and `%` bind tighter than `+` and `-`, which bind tighter than the
comparison operators, which bind tighter than `&&`, which binds tighter than
`||`. Operators in each group associate left-to-right. `&&` and `||` are
short-circuiting boolean operators: the right operand is evaluated only when
the left operand does not determine the result. Variable application is
written `f(x, y)`; `f` alone is a first-class value. `if c then a else b`,
`&&`, and `||` desugar to matches over the core `Bool` type (`True`/`False`).
Nested `match` arms may be unparenthesized when indented past the enclosing
arm's `|` column.

A `data` declaration groups constructor names and can be parameterized:

```ravel
data List a = Nil | Cons(a, List a)
```

The older unparameterized form `data Option = None | Some` remains accepted:
constructors without explicit field parentheses have their arities inferred
from use sites. Parameterized declarations must give explicit field types;
a bare constructor there has zero fields. Constructor names must start with
an uppercase letter; type variables are lowercase identifiers.

### Standard library

Only `Bool`/`True`/`False` and the built-in `Nat` and `String` types are
always available; there is no implicit prelude of data types or helpers.
Everything else is an ordinary Ravel module under `lib/` that is embedded
into the compiler at build time. Import modules explicitly and use their
qualified names:

```ravel
import List
import Option
import Math
import String

let nums = List.Cons(3, List.Cons(1, List.Cons(2, List.Nil))) in
let doubled = List.map(nums, fun(x) = x * 2) in
let total = List.sum(doubled) in
let best = Math.max(total, List.length(nums)) in
let answer = Option.get_or(Option.Some(best), 0) in
String.print_line(concat("best=", show_nat(answer)))
```

| Module | Public API |
| --- | --- |
| `List` | type `List a`, `Nil`, `Cons`; `is_empty`, `length`, `append`, `concat`, `map`, `flat_map`, `fold`, `fold_right`, `sum`, `product`, `filter`, `count`, `any`, `all`, `reverse`, `head_or`, `tail`, `last_or`, `nth_or`, `take`, `skip`, `range`, `replicate`, `zip_with`, `intersperse` |
| `Option` | type `Option a`, `None`, `Some`; `map`, `map2`, `get_or`, `or_else`, `bind`, `filter`, `fold`, `flatten`, `is_some`, `is_none`, `equal` |
| `Result` | type `Result a e`, `Ok`, `Err`; `map`, `map_err`, `bind`, `get_or`, `get_err_or`, `or_else`, `fold`, `flatten`, `is_ok`, `is_err` |
| `Math` | `not`, `and`, `or`, `xor`, `is_zero`, `leq`, `geq`, `gt`, `neq`, `pred`, `sub`, `diff`, `max`, `min`, `clamp`, `square`, `power`, `fact`, `sum_to`, `is_even`, `is_odd`, `div`, `mod`, `gcd` |
| `Map` | type `Tree a`, `Empty`, `Node`; `is_empty`, `insert`, `lookup`, `get_or`, `contains`, `size`, `height`, `keys`, `values`, `map_values`, `update`, `min_key`, `max_key`, `fold`, `merge`, `delete` |
| `Stack` | type `Stack a`, `Stack`; `from_list`, `to_list`, `is_empty`, `size`, `push`, `push_all`, `peek`, `drop`, `map`, `reverse`, `contains_nat`, `clear` |
| `Queue` | type `Queue a`, `Queue`; `from_list`, `to_list`, `is_empty`, `size`, `enqueue`, `enqueue_all`, `peek`, `drop`, `map`, `reverse`, `clear` |
| `Sort` | `insert`, `insertion_sort`, `sort_desc`, `is_sorted`, `merge`, `dedup_sorted`, `unique_sorted` over `List Nat` |
| `Search` | `index_of`, `find_index`, `contains`, `find`, `head`, `last`, `nth`, `min_nat`, `max_nat`, `count_nat`, `remove_nat` over lists |
| `String` | `length`, `slice`, `equal`, `less`, `print_line`, `print_nat`, `print_nat_line`, `repeat`, `join`, `concat_all`, `join_lines`, `print_list`, `surround`, `quote`, `parens`, `pad_left`, `pad_right` |

Types and constructors are qualified too: `List.List a`, `List.Nil`,
`Option.Option a`, `Option.Some(x)`, `Map.Tree a`, and so on. Core `Bool`,
`True`, `False`, `Nat`, `String`, and primitives remain unqualified. Helpers
whose names mention `Nat` (for example `Search.min_nat`, `Stack.contains_nat`,
or `Sort` and `Map` key operations) are specialized to naturals; the remaining
list, option, result, stack, and queue helpers are polymorphic.

Built-in primitives are `add`, `mul`, `sub`, `div`, `mod`, `sum_to`,
comparisons `eq`, `neq`, `lt`, `leq`, `gt`, `geq` (overloaded over `Nat` and
`String` at direct call sites), string operations `concat`, `show_nat`,
`str_eq`, `str_lt`, `str_length`, `str_slice`, output `print`, I/O `read_line`,
`read_stdin`, `read_file`, `write_file`, and argv access via `argc`/`argv`,
plus `succ(...)` for naturals. Primitives are first-class values, so they can
be passed to higher-order functions (for example `List.fold(xs, 0, add)`).
First-class comparison values are sound but monomorphic: `eq`, `neq`, `lt`,
`leq`, `gt`, and `geq` have scheme `(Nat, Nat) -> Bool` when passed as values,
so use `str_eq` and `str_lt` for first-class string comparisons. `sub`
saturates at zero, `div`/`mod` by zero return `0`, and checked arithmetic
overflow raises a runtime error. `print` returns `Nat(0)` and records its
string in the net's output; `String.print_line` appends a newline. Effectful
operations are sequenced by a linear `$World` token threaded through the
compiled net, so output order follows program order regardless of reduction
strategy. Output is streamed by the CLI and preserved if a later step fails.

`&&` and `||` are core syntax, not library functions: the parser lowers them to
short-circuiting `match` expressions over `Bool`, so `False && loop(0)` and
`True || loop(0)` terminate. Importing, redefining, or shadowing `Math` never
changes their semantics. `Math.and` and `Math.or` are ordinary strict `Bool`
helpers.

### Modules

`import MODULE_NAME` first looks for a sibling `MODULE_NAME.rvl` beside the
importing file, then falls back to the embedded standard library. Dotted
module names such as `import Foo.Bar` resolve to `Foo.Bar.rvl`. Imported
top-level types, constructors, and functions are namespaced with the module
name:

```ravel
# Vec.rvl
import List

data Pair a b = Pair(a, b)
def swap(Pair(a, b)) = Pair(b, a)
def sum_pair(Pair(a, b)) = add(a, b)

# Main.rvl
import Vec
import List

data Box = Box(Vec.Pair Nat Nat)

def unbox(Box(Vec.Pair(a, b))) = add(a, b)

let values = Vec.sum_pair(Vec.swap(Vec.Pair(2, 3))) in
unbox(Box(Vec.Pair(values, 10)))
```

Module files contain only `import`, `data`, and `def` declarations (no
top-level expression). Qualified references work for values (`Vec.name`),
constructors (`Vec.Pair`), and types (`Vec.Pair Nat Nat`). Nested imports are
flattened in dependency order; cyclic imports and modules with a top-level
expression are compile errors.

A local sibling file takes precedence over an embedded standard library module
of the same name. Imports inside an embedded library resolve only against the
embedded library, so local files cannot change standard-library internals.

## Example

```ravel
data Option a = None | Some(a)

def map_option(None, _f) = None

def map_option(Some(value), f) = Some(f(value))

def twice(f, value) = f(f(value))

def make_adder(offset) = fun(value) = add(offset, value)

let add_two = make_adder(2) in
twice(add_two, 3)
```

Variables do not require manual resource management. The compiler inserts:

- `$Era` for zero uses
- a direct wire for one use
- a fresh labeled `Dup` tree for multiple uses

Explicit `dup` and `drop` remain supported. Evaluation is currently strict
apart from short-circuiting `&&`/`||` (implemented as `Bool` matches):
`drop loop(0) in 1` diverges, and `Math.and`/`Math.or` are strict functions.

## Build and test

Install the opam-managed dependencies, then build with Dune:

```sh
opam install . --deps-only --with-test
make
make test
```

Install for the current user:

```sh
make install
```

## Releasing

Releases are published by `.github/workflows/release.yml`. The workflow never
runs automatically on pushes to `main` and does not create tags, choose
versions, or bump patch numbers. It is triggered only by:

- pushing a `v*` tag, which must match `vMAJOR.MINOR.PATCH`; or
- manually dispatching the workflow with the name of an existing tag.

Add a repository secret named `GH_TOKEN` containing a classic GitHub personal
access token with the `repo` and `workflow` scopes. It is exposed only to the
GitHub-release and opam-submission steps; the `workflow` scope is required
because the upstream opam repository contains workflow files. GitHub Actions
are pinned to full commit SHAs, and the workflow uses read-only default
`GITHUB_TOKEN` permissions.

To issue a release:

1. Update `CHANGES.md` with the release notes under a concrete version heading
   (for example, `## 1.1.0 (2026-12-31)`), commit the change, and push it to
   `main` normally.
2. Create and push the matching annotated tag:
   `git tag -a v1.1.0 -m "Ravel 1.1.0"` and `git push origin v1.1.0`. Pushing
   the tag starts the workflow. Alternatively, after creating the tag, start
   the workflow manually and supply `v1.1.0` as the tag input.
3. The workflow checks out the tagged commit, runs the build, test suite, and
   `dune-release lint`, builds the release archive, publishes the GitHub
   release, creates the opam package, and opens a pull request against
   `ocaml/opam-repository` from the `tuesdayjz/opam-repository` fork. Existing
   GitHub releases are skipped on retries, while the opam submission step can
   be rerun after fixing credentials.

## Run

```sh
ravel examples/closures.rvl
ravel -e 'let f = fun(x) = succ(x) in f(4)'
```

Programs are type-checked before evaluation. Useful options:

```sh
ravel --check examples/closures.rvl             # type-check only
ravel --dump-types examples/closures.rvl        # print inferred signatures
ravel --no-type-check examples/closures.rvl     # bypass the type checker
ravel --max-steps 1000 examples/closures.rvl    # bound reduction steps
ravel --trace examples/closures.rvl             # result, step count, trace
ravel --dump-ast examples/closures.rvl
ravel --dump-net examples/closures.rvl
ravel --strategy random --seed 42 examples/closures.rvl
ravel -e 'argc()' -- hello world              # program arguments after --
```

Typed programs reduce to a normal form and print the final value after any
captured `print` output. `--trace` reports the result, number of interactions,
and the fired rule trace. The per-step interaction log is recorded only when
`--trace` is requested; un-traced runs still count steps without retaining a
log. All generated/runtime-internal names use a `$` prefix (for example
`$match_*`, `$World`, `$Era`, `$Dup`, `$Root`, `$function:*`, `$prim:*`);
because the lexer cannot produce `$`, user constructors such as `Lit`, `Sub`,
`Div`, `Mod`, `Gt`, `World`, `Argv`, `Dup`, `Era`, `Root`, or `Succ` cannot
collide with them. Internal names are hidden from values, traces, and
user-facing errors.

## Documentation

- `TYPE_SYSTEM.md` — inferred types, constructor schemes, SCC generalization,
  exhaustiveness diagnostics, and known limits
- `SEMANTICS.md` — interaction-net agents, reduction rules, compilation,
  strict evaluation, confluence, and optimality limits
- `TODO.md` — roadmap
- `TOOLING_PLAN.md` — planned formatter/LSP/editor tooling

## Examples

- `examples/closures.rvl` — closures and higher-order functions
- `examples/adt_tree_lookup.rvl` — recursive ADTs and optional results
- `examples/deep_patterns.rvl` — nested constructor matching
- `examples/multi_argument_patterns.rvl` — matching across arguments
- `examples/bst.rvl` — binary search tree using declared data families
- `examples/fact.rvl` — recursive arithmetic
- `examples/logic_arith.rvl` — arithmetic predicates and booleans via `Math`
- `examples/work_pool.rvl` — independent concurrent reductions
- `examples/parametric_result.rvl` — parametric `Result` ADT, `match`, `if`,
  infix operators, and generic mapping
- `examples/list_stats.rvl` — `List`, `Option`, `Math`, and `String` helpers
  with higher-order functions
- `examples/receipt.rvl` — string building, `show_nat`, and `String.print_line`
- `examples/stdlib_tour.rvl` — combined tour of `List`, `Option`, `Math`,
  `Sort`, `Search`, and `String`
- `examples/functions_and_operators.rvl` — function-typed data fields,
  first-class primitives, nested `match`, operators, and short-circuiting
  `&&`/`||`
- `examples/modules/shapes.rvl` — imports, qualified types/constructors/
  functions, and data declarations using `examples/modules/Geometry.rvl`

Test fixtures under `test/cases/` cover parametric trees, the standard library
modules, strings/output, syntax sugar, native arithmetic, and multi-file
modules.

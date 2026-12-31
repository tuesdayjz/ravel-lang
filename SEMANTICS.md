# Ravel operational semantics

This document describes how Ravel programs are translated to interaction nets
and how those nets reduce. It covers the rules implemented in
`src/interaction_net.ml` and `src/compiler.ml`, including the current strict
evaluation strategy and its limitations.

## 1. Nets and agents

A Ravel value net is an undirected graph of **agents** connected port-to-port
by **wires**:

- Every agent has a unique integer id, a **symbol**, an **arity**, and an
  optional payload.
- Port `0` is the **principal port**. Ports `1..arity` are auxiliary ports.
- A wire joins exactly two ports. There may be at most one wire per port.
- An **active pair** is a pair of distinct agents whose principal ports are
  connected. Only active pairs can reduce.
- One agent is the `$Root` (arity 1); its auxiliary port is connected to the
  result port of the translated program and is used for readback.

The implementation stores agents in an `IntMap` and wires in a `PortMap`. A
persistent order-statistic treap (`PairSet`) stores the current active pairs
and is updated by `Interaction_net.connect` and `Interaction_net.remove_agent`,
so reduction neither scans all agents nor all active pairs to find the next
interaction. `first` selects the least active pair in `O(log W)`, and
`random` selects a uniformly ranked pair in `O(log W)`; pairs whose symbols
have no rule are permanently inert for a fixed rulebook and are dropped from
the set lazily as the scheduler encounters them.

### Symbols and payloads

| Kind | Symbols | Payload |
| --- | --- | --- |
| Naturals | `Nat` (arity 0) | native OCaml `int` (`PNat n`, `n >= 0`) |
| Strings | `String` (arity 0) | `PString text` |
| User data | constructor names, e.g. `List.Nil`, `List.Cons`, `Map.Node`, plus core `True`/`False` | none |
| Functions | `$function:<name>` (arity 0) | none |
| Closures | `$closure:<id>` (arity = captured values) | none |
| Application | `$apply:<n>` (arity `n + 1`) | none |
| Pattern switches | `$match...` (arity = inputs + result) | none |
| Primitive values | `$prim:<name>` (arity 0) | none |
| Arithmetic primitives | `$Succ`, `$Add`, `$Mul`, `$Sub`, `$Div`, `$Mod`, `$SumTo` | none |
| Comparison primitives | `$Eq`, `$Neq`, `$Lt`, `$Leq`, `$Gt`, `$Geq` | none |
| String primitives | `$Concat`, `$ShowNat`, `$StrLength`, `$StrSlice` | none |
| I/O primitives | `$Print`, `$ReadLine`, `$ReadStdin`, `$ReadFile`, `$WriteFile`, `$Argc`, `$Argv` | none |
| Primitive continuations | `$AddConst`, `$MulConst`, `$SubConst`, `$DivConst`, `$ModConst`, `$EqConst`, `$NeqConst`, `$LtConst`, `$LeqConst`, `$GtConst`, `$GeqConst`, `$ConcatConst`, `$StrSliceStart`, `$StrSliceStop` | first operand payload |
| Effect sequencing | `$World` (arity 0), `$PrintWait`, `$ReadLineWait`, `$ReadStdinWait`, `$ReadFileWait`, `$WriteFileWait`, `$WriteFileConst` | pending text/path where needed |
| Sharing | `Dup[label]` (arity 2), `$Era` (arity 0) | label on `Dup` |

All compiler- and runtime-internal agent symbols are prefixed with `$`, which
the lexer cannot produce. User constructors therefore never collide with them;
only the built-in `Nat` and `String` values, core `True`/`False` constructors,
and user constructor names are unprefixed. Constructor and closure agents also
have **structural value rules** for labeled `Dup` and `$Era`. `True` and `False`
are core `Bool` constructors; `Nat` and `String` are built-in value symbols
with native payloads.

## 2. Reduction relation

One **interaction step** selects one active pair, removes both agents, and
wires the new agents created by their rule to the old auxiliary-port partners.
If a selected active pair has no rule, it is stuck. The reducer only selects
reducible active pairs; ruleless pairs left by unchecked ill-typed programs
are treated as inert subterms.

Interaction rules are registered by unordered symbol pairs; every symbol pair
has at most one rule. The rule families are:

### 2.1 Structural sharing

For any registered value symbol `C` of arity `k`:

- `C(value) >< $Era` erases each of the `k` fields with `$Era`.
- `C(value) >< Dup[l]` creates two fresh copies of `C` with the same payload,
  wires their principal ports to the two outputs of the `Dup`, and recursively
  duplicates every field with fresh `Dup[l]` agents.
- `Dup[l] >< Dup[l]` annihilates both duplicators and connects corresponding
  auxiliary ports.
- `Dup[l1] >< Dup[l2]` with `l1 <> l2` commutes: each duplicator is copied
  across the other so their outputs cross.

Registered value symbols include constructors, native `Nat` and `String`,
`True`, `False`, `$function:*`, and `$closure:*`.

### 2.2 Native naturals and primitive operations

Let `n` be the payload of the `Nat` agent connected to the principal port of a
primitive agent. Primitive agents have the first operand on the principal port,
remaining operands on auxiliary ports `1..k-1`, and the result on auxiliary
port `k` (where `k` is the primitive's arity).

- `Nat(n) >< $Succ` produces `Nat(n + 1)`.
- `Nat(n) >< $Add`:
  - if `n = 0`, connects the second operand directly to the result port;
  - otherwise creates `$AddConst` carrying `n`, connects its principal port to
    the second operand and its auxiliary port to the result.
- `Nat(m) >< $AddConst(n)` produces `Nat(n + m)`.
- `Nat(n) >< $Mul`:
  - if `n = 0`, produces `Nat(0)` and erases the second operand;
  - otherwise creates `$MulConst` carrying `n` and forces the second operand.
- `Nat(m) >< $MulConst(n)` produces `Nat(n * m)`.
- `Nat(n) >< $Sub`, `$Div`, and `$Mod` use the same pending-continuation
  protocol as `$Add`/`$Mul`. `Sub` saturates at zero, and `Div`/`Mod` by zero
  return `0`.
- `Nat(n) >< $Eq` / `$Neq` / `$Lt` / `$Leq` / `$Gt` / `$Geq` create a pending
  comparison carrying `n`; when the second operand arrives, they produce
  `True` or `False`. `String(s) ><` any of these comparisons uses the same
  protocol with lexicographic string ordering.
- `Nat(n) >< $ShowNat` produces `String(string_of_int n)` and
  `Nat(n) >< $SumTo` produces `Nat(n * (n + 1) / 2)` with overflow checks.
- `String(text) >< $StrLength` produces `Nat(length text)`.
  `String(text) >< $StrSlice` first collects the clamped `start` and `stop`
  `Nat` operands through `$StrSliceStart`/`$StrSliceStop`, then produces the
  substring.

All arithmetic uses checked OCaml `int` operations; overflow raises a Ravel
runtime error rather than wrapping or building an enormous unary net. The
surface syntax `0` and `succ(e)` translates to these native `Nat` values,
while `0` and `succ(p)` patterns dispatch directly on the numeric payload.
Comparisons and string operations are similarly constant-size native
interactions. Readback, value printing, and trace rendering walk values and
logs iteratively, so deeply nested results cannot exhaust the OCaml stack.

### 2.3 Strings and output

- `String(prefix) >< $Concat` creates `$ConcatConst(prefix)` and forces the
  second operand.
- `String(suffix) >< $ConcatConst(prefix)` produces `String(prefix ^ suffix)`.

Effectful primitives carry a linear `$World` token. The compiler threads one
fresh `$World` through every expression, application, and pattern branch; each
effect consumes the incoming token and produces a fresh outgoing one:

- `String(text) >< $Print` (arity 3: string principal port, result, world-in,
  world-out) splits into `$PrintWait`. The wait cannot fire until the previous
  `$World` arrives; it then emits `text`, produces `Nat(0)` on the result port,
  and returns a fresh `$World`. Since the next effect waits on that token,
  prints and file/read effects commit in program order rather than arbitrary
  active-pair firing order, independent of `--strategy`.
- `$ReadLine`, `$ReadStdin`, `$ReadFile`, and `$WriteFile` use the same
  wait-with-world protocol (`$ReadLineWait`, `$ReadStdinWait`, `$ReadFileWait`,
  `$WriteFileWait`, `$WriteFileConst`). `$WriteFile` first receives its path
  (from the string principal interaction), then waits for `$World`, forces the
  content string, writes the file, and produces `Nat(0)` plus a fresh `$World`.
- `$Argc` and `$Argv` read the program argument list supplied by the CLI;
  `$Argv` takes an index and returns the corresponding string (or `""` when out
  of range). The nullary reads and `$Argc` are triggered by `$nullary` agents.

The `print` primitive has type `(String) -> Nat`; `String.print_line` appends
a newline before printing.

### 2.4 Functions, closures, and pattern matching

- `$apply:n` has principal port connected to the callee; its `n` argument
  ports are auxiliary `1..n`, and its result port is auxiliary `n + 1`.
- `$function:f >< $apply:n` fires the compiled decision tree of `f` with the
  argument ports and result port.
- `$closure:id >< $apply:n` supplies the closure's captured ports and argument
  ports to the closure body. The body is compiled again (re-netted) on every
  application.
- Pattern decision trees use generated switch agents. A switch branches only
  on the constructors relevant to its column and shares a single compiled
  default branch across all unmatched constructor families, avoiding a linear
  scan over every constructor. A switch connected to a constructor agent
  compares constructor symbols and either passes the fields through or falls
  through to the default. A switch connected to a native `Nat` dispatches on
  `n = 0` versus `n > 0`, producing `Nat(n - 1)` for the `succ` branch.

The compiler chooses between direct wiring, `$Era`, and a binary tree of
labeled `Dup` agents for each lexical binding based on its syntactic use
count. Explicit `dup` creates a `Dup` and explicit `drop` attaches `$Era`.

## 3. Compilation pipeline

1. **Module flattening** (`src/modules.ml`): resolve each `import Foo` to a
   sibling `Foo.rvl` first, then to the embedded standard library generated
   from `lib/*.rvl`. Qualify top-level names with `Foo.` and splice
   declarations into one program. Embedded modules resolve their own imports
   only against the embedded library.
2. **Parsing and desugaring** (`src/parser.ml`, `src/desugar.ml`): the parser
   lowers `if` and short-circuiting `&&`/`||` operators into `Ast.Match` nodes
   over core `Bool`, with precedence `* / %` > `+ -` > comparisons > `&&` >
   `||`. The right operand appears only in the branch that demands it, so
   `False && loop(0)` and `True || loop(0)` terminate. `Desugar` lowers
   `match`, `succ`, and primitive applications into generated top-level
   `$match_*` helper functions. `Math.and` and `Math.or` are not rewritten by
   name: they remain ordinary strict library functions, so importing or
   shadowing `Math` cannot change operator semantics. Reusing top-level function
   compilation gives pattern matching the same decision-tree, exhaustiveness,
   and type-checking path.
3. **Static checking** (`src/type_checker.ml`): Hindley–Milner inference with
   core `Bool`/`True`/`False`, call-graph SCC generalization, parametric
   constructor schemes (including function-typed fields), primitive signatures,
   overloaded `Nat`/`String` comparisons at direct call sites, monomorphic
   Nat-only first-class comparison schemes, `Bool` checks for `if`/`&&`/`||`,
   and exhaustiveness checking.
4. **Closure conversion** (`src/compiler.ml`): lambdas become `Closure` AST
   nodes carrying an id, parameters, and captured variables.
5. **Net construction**: each definition becomes a `$function` agent and a
   decision tree; the main expression is compiled to a net fragment attached to
   `$Root`. Lexical shadowing is resolved per binding occurrence, primitive
   names can be shadowed by user definitions, and the linear `$World` token is
   threaded through every compiled fragment. All generated and runtime-internal
   names use a `$` prefix that the lexer cannot produce, so they cannot collide
   with user constructors and are sanitized in error messages, values, and
   traces.

A value is read back by following wires from the `$Root` observation port:
`Nat` becomes `VNat`, `String` becomes `VString`, and other agents become
constructor trees `VConstr(name, fields)`.

## 4. Reduction strategy

The reducer repeatedly finds the active pairs that have rules and chooses one:

- **first** (default): the least pair in the ordered `PairSet`
  (`min_elt_opt`), skipping inert pairs lazily;
- **random**: a uniformly random reducible active pair selected by treap rank
  (`kth`), with the generator seeded by `--seed`, again skipping inert pairs
  lazily.

One step removes both agents and applies the selected rule. The reducer always
counts steps, but it records the per-step interaction log only when
`record_log` is enabled (`--trace` in the CLI or `~trace:true` in the driver).
Un-traced runs keep the step count with an empty log, so they do not retain
per-interaction history. There is no parallel scheduler yet; parallel reduction
is tracked in `TODO.md`.

### Strict evaluation

Compilation is strict in arguments and in `let`/`dup`/`drop` values. A function
argument is compiled to its own net fragment and connected eagerly, and there
is no thunk or call-by-need mechanism. Consequently a discarded computation is
still reduced if its net can fire, and

```ravel
def loop(x) = loop(x)

drop loop(0) in 1
```

does not terminate; it only stops with `--max-steps`. The `&&` and `||`
operators are the one short-circuiting exception, implemented by lowering to a
match over `Bool` rather than by call-by-need evaluation. `Math.and` and
`Math.or` are ordinary strict calls. The target call-by-need strategy is
tracked separately in `TODO.md` (P3).

## 5. Confluence

Each unordered pair of symbols has at most one reduction rule (the rules for
labeled `Dup` agents are distinguished by label equality). Interaction nets
with such rules are strongly confluent: any two one-step reductions from the
same net can be joined, so every maximal reduction reaches the same normal
form up to renaming of agents. Unchecked ill-typed nets excepted, reduction
order therefore does not affect the returned value; effect ordering is
separately fixed by the `$World` token, so print order is also
strategy-independent.

The regression test `confluence_work_pool` in `test/test_eval.ml` reduces
`test/cases/eval/work_pool.rvl` under the `first` strategy and under `random`
with seeds 1 and 7. All three runs return `86` after `117` interactions.

## 6. Known limitations (current implementation)

- **Strictness:** no call-by-need; see `drop loop(0) in 1` above.
- **Not optimal reduction:** although `Dup`/`Dup` annihilation and commutation
  rules are installed, the compiler routes produced values toward `Dup`
  agents, and closure bodies are re-netted on every application. This does
  not implement Lévy-optimal sharing; `Dup` interactions carry labels but the
  compiled graph does not exploit sharing across repeated closure bodies.
- **Sequential reduction:** one active pair fires per step. The active-pair
  set makes a parallel scheduler possible but none is implemented yet.
- **Short-circuit syntax only:** only the `&&` and `||` operators short-circuit
  (through parser lowering to `Bool` matches); all function calls, including
  `Math.and` and `Math.or`, evaluate their arguments strictly.
- **Unchecked programs:** with `--no-type-check` or
  `--allow-undeclared-constructors`, malformed primitive interactions can
  produce ruleless active pairs; they are left inert, and readback may fail if
  such a pair blocks the root. `--no-type-check` does not change the
  operational semantics of well-typed nets.

(* Type-checker tests. Sources are inline strings so each case documents the
   exact program (and, for error cases, the exact position) it exercises. *)

let infer source = Type_checker.check (Parser.parse source)
let infer_legacy source =
  Type_checker.check ~allow_undeclared_constructors:true (Parser.parse source)

let run () =
  Test_support.run_test "typecheck_identity_signature" (fun () ->
      Test_support.assert_signatures "typecheck_identity_signature"
        [ ("id", "forall a. (a) -> a") ]
        (infer "def id(x) = x\n\nid(0)"));

  Test_support.run_test "typecheck_multi_clause_nat_function" (fun () ->
      Test_support.assert_signatures "typecheck_multi_clause_nat_function"
        [ ("plus", "(Nat, Nat) -> Nat") ]
        (infer
           "def plus(0, y) = y\n\ndef plus(succ(x), y) = succ(plus(x, y))\n\nplus(1, 2)"));

  Test_support.run_test "typecheck_mutual_recursion" (fun () ->
      Test_support.assert_signatures "typecheck_mutual_recursion"
        [ ("even", "(Nat) -> Nat"); ("odd", "(Nat) -> Nat") ]
        (infer
           "def even(0) = succ(0)\n\ndef even(succ(n)) = odd(n)\n\ndef odd(0) = 0\n\ndef odd(succ(n)) = even(n)\n\neven(4)"));

  Test_support.run_test "typecheck_scc_generalization_allows_independent_uses" (fun () ->
      Test_support.assert_signatures
        "typecheck_scc_generalization_allows_independent_uses"
        [
          ("id", "forall a. (a) -> a");
          ("a", "forall a. (a) -> Nat");
          ("b", "forall a. (a) -> L");
        ]
        (infer
           "data L = Nil\n\ndef id(x) = x\n\ndef a(y) = id(0)\n\ndef b(y) = id(Nil)\n\na(0)"));

  Test_support.run_test "typecheck_polymorphic_let" (fun () ->
      Test_support.assert_signatures "typecheck_polymorphic_let" []
        (infer "let id = fun(x) = x in id(0)"));

  Test_support.run_test "typecheck_undeclared_constructor_rejected" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_undeclared_constructor_rejected" "undeclared constructor 'Pair'"
        (fun () -> ignore (infer "def wrap(x) = Pair(x, 0)\n\nwrap(1)")));

  Test_support.run_test "typecheck_undeclared_constructor_legacy_dynamic" (fun () ->
      (* The legacy escape hatch keeps [TDyn] for undeclared constructors, so
         the return slot of [wrap] stays free and generalizes. *)
      Test_support.assert_signatures "typecheck_undeclared_constructor_legacy_dynamic"
        [ ("wrap", "forall a b. (a) -> b") ]
        (infer_legacy "def wrap(x) = Pair(x, 0)\n\nwrap(1)"));

  Test_support.run_test "typecheck_constructor_field_not_generalized" (fun () ->
      (* Regression: a declared constructor's field type is shared globally.
         It must not be generalized, or values can be smuggled through a
         constructor at one type and observed at another. *)
      Test_support.expect_compile_error_contains
        "typecheck_constructor_field_not_generalized"
        "type mismatch"
        (fun () ->
          ignore
            (infer
               "data Box = Box\n\ndef unbox(Box(x)) = x\n\nadd(unbox(Box(fun(y) = y)), 1)")));

  Test_support.run_test "typecheck_declared_data_family" (fun () ->
      Test_support.assert_signatures "typecheck_declared_data_family"
        [ ("get", "(Option) -> Nat") ]
        (infer
           "data Option = None | Some\n\ndef get(Some(x)) = x\n\ndef get(None) = 0\n\nget(None)"));

  Test_support.run_test "typecheck_non_exhaustive_in_check" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_non_exhaustive_in_check" "non-exhaustive for data type 'Nat'"
        (fun () -> ignore (infer "def only_zero(0) = 0\n\nonly_zero(0)")));

  Test_support.run_test "typecheck_non_exhaustive_declared_data_in_check" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_non_exhaustive_declared_data_in_check"
        "non-exhaustive for data type 'List'"
        (fun () ->
          ignore
            (infer
               "data List = Nil | Cons\n\ndef is_empty(Nil) = 0\n\nis_empty(Nil)")));

  Test_support.run_test "typecheck_undefined_variable" (fun () ->
      Test_support.expect_compile_error "typecheck_undefined_variable"
        "type error at line 1, column 1: undefined variable 'x'"
        (fun () -> ignore (infer "x")));

  Test_support.run_test "typecheck_undefined_function" (fun () ->
      Test_support.expect_compile_error "typecheck_undefined_function"
        "type error at line 1, column 1: undefined function 'foo'"
        (fun () -> ignore (infer "foo(0)")));

  Test_support.run_test "typecheck_inconsistent_arities" (fun () ->
      Test_support.expect_compile_error "typecheck_inconsistent_arities"
        "type error at line 3, column 1: function 'g' is defined with inconsistent arities (1 vs 2)"
        (fun () -> ignore (infer "def g(0) = 0\n\ndef g(0, 0) = 0\n\ng(0)")));

  Test_support.run_test "typecheck_duplicate_pattern_binder" (fun () ->
      Test_support.expect_compile_error "typecheck_duplicate_pattern_binder"
        "type error at line 1, column 1: in function 'd': parameter 'x' is bound more than once"
        (fun () -> ignore (infer "def d(x, x) = x\n\nd(0, 0)")));

  Test_support.run_test "typecheck_application_arity_mismatch" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_application_arity_mismatch" "argument count mismatch"
        (fun () -> ignore (infer "def f(x) = x\n\nf(1, 2)")));

  Test_support.run_test "typecheck_error_inside_definition_body" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_error_inside_definition_body" "'add' second argument"
        (fun () -> ignore (infer "def f(x) = add(x, fun(y) = y)\n\nf(0)")));

  Test_support.run_test "typecheck_parametric_adt_signatures" (fun () ->
      Test_support.assert_signatures "typecheck_parametric_adt_signatures"
        [
          ("swap", "forall a b. (Pair b a) -> Pair a b");
          ("tree_map", "forall a b. ((a) -> b, Tree a) -> Tree b");
        ]
        (infer
           "data Pair a b = Pair(a, b)\ndata Tree a = Leaf(a) | Branch(Tree a, Tree a)\ndef swap(Pair(x, y)) = Pair(y, x)\ndef tree_map(f, Leaf(x)) = Leaf(f(x))\ndef tree_map(f, Branch(l, r)) = Branch(tree_map(f, l), tree_map(f, r))\nswap(Pair(1, 2))"));

  Test_support.run_test "typecheck_parametric_constructor_mismatch" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_parametric_constructor_mismatch" "type mismatch"
        (fun () ->
          ignore
            (infer
               "data Box a = Box(a)\ndef unbox(Box(x)) = x\nadd(unbox(Box(1)), unbox(Box(\"x\")))\n")));

  Test_support.run_test "typecheck_match_non_exhaustive" (fun () ->
      Test_support.expect_compile_error_contains "typecheck_match_non_exhaustive"
        "non-exhaustive for data type 'Bool'"
        (fun () ->
          ignore
            (infer
               "def choose(x) = match x with True -> 1\nchoose(True)")));

  Test_support.run_test "typecheck_if_condition_is_bool" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_if_condition_is_bool" "type mismatch"
        (fun () ->
          ignore (infer "if 1 then 0 else 1")));

  Test_support.run_test "typecheck_string_and_output_primitives" (fun () ->
      Test_support.assert_signatures
        "typecheck_string_and_output_primitives"
        [
          ("join", "(String) -> String");
          ("say", "(String) -> Nat");
          ("render", "(Nat) -> String");
        ]
        (infer
           "def join(x) = concat(x, x)\ndef say(x) = print(x)\ndef render(n) = show_nat(n)\n0"));

  Test_support.run_test "typecheck_run_result_carries_signatures" (fun () ->
      let result = Driver.run_string "def id(x) = x\n\nid(0)" in
      Test_support.assert_signatures "typecheck_run_result_carries_signatures"
        [ ("id", "forall a. (a) -> a") ]
        result.Driver.types);

  Test_support.run_test "type_check_can_be_disabled" (fun () ->
      (* [add(1, fun(x) = x)] is a type error, but the compiler itself is
         happy with it: with checking disabled the program runs, the stuck
         [Add] interaction is simply never reached by readback. *)
      let source = "def f(a, b) = a\n\nf(0, add(1, fun(y) = y))" in
      Test_support.expect_compile_error_contains
        "type_check_can_be_disabled (enabled)" "'add' second argument"
        (fun () -> Driver.run_string source);
      let result = Driver.run_string ~type_check:false source in
      Test_support.assert_nat_value_equal "type_check_can_be_disabled (disabled)" 0
        result.Driver.value);

  Test_support.run_test "max_steps_limit" (fun () ->
      Test_support.expect_runtime_error "max_steps_limit" "step limit exceeded"
        (fun () -> Driver.run_string ~max_steps:1 "add(1, 2)");
      Test_support.expect_runtime_error "max_steps_limit exact boundary"
        "step limit exceeded"
        (fun () -> Driver.run_string ~max_steps:2 "add(1, 2)");
      let exact = Driver.run_string ~max_steps:3 "add(1, 2)" in
      Test_support.assert_nat_value_equal "max_steps_limit exact boundary" 3
        exact.Driver.value;
      let two_step = Driver.run_string ~max_steps:2 "succ(0)" in
      Test_support.assert_nat_value_equal "max_steps_limit two-step exact" 1
        two_step.Driver.value;
      let result = Driver.run_string ~max_steps:10000 "add(1, 2)" in
      Test_support.assert_nat_value_equal "max_steps_limit (within budget)" 3
        result.Driver.value);

  Test_support.run_test "typecheck_overloaded_comparison_over_strings" (fun () ->
      Test_support.assert_signatures
        "typecheck_overloaded_comparison_over_strings"
        [ ("same", "(String) -> Bool"); ("below", "(Nat) -> Bool") ]
        (infer
           "def same(x) = eq(x, \"a\")\n\ndef below(x) = lt(x, 3)\n\n0"));

  Test_support.run_test "typecheck_function_type_fields" (fun () ->
      Test_support.assert_signatures "typecheck_function_type_fields"
        [ ("run", "(B, Nat) -> Nat") ]
        (infer
           "data B = B((Nat) -> Nat)\n\ndef run(B(f), x) = f(x)\n\nrun(B(fun(y) = y), 0)");
      Test_support.expect_compile_error_contains
        "typecheck_function_type_fields mismatch" "type mismatch"
        (fun () ->
          ignore
            (infer
               "data B = B((Nat) -> Nat)\n\nB(fun(x) = \"bad\")")));

  Test_support.run_test "typecheck_first_class_primitive" (fun () ->
      Test_support.assert_signatures "typecheck_first_class_primitive"
        [ ("apply2", "forall a b c. ((b, c) -> a, b, c) -> a") ]
        (infer
           "def apply2(f, x, y) = f(x, y)\n\napply2(eq, 1, 1)");
      Test_support.expect_compile_error_contains
        "typecheck_first_class_comparison_rejects_bool" "type mismatch"
        (fun () ->
          ignore (infer "let e = eq in if e(True, True) then 1 else 2"));
      Test_support.expect_compile_error_contains
        "typecheck_first_class_comparison_rejects_string" "type mismatch"
        (fun () ->
          ignore (infer "def apply2(f, x, y) = f(x, y)\n\napply2(eq, \"a\", \"a\")"));
      let first_class_string =
        infer "def apply2(f, x, y) = f(x, y)\n\napply2(str_eq, \"a\", \"a\")"
      in
      Test_support.assert_signatures "typecheck first-class str_eq"
        [ ("apply2", "forall a b c. ((b, c) -> a, b, c) -> a") ]
        first_class_string);

  Test_support.run_test "typecheck_logical_operators_require_bool" (fun () ->
      Test_support.expect_compile_error_contains
        "typecheck_logical_and_lhs" "type mismatch"
        (fun () -> ignore (infer "1 && True"));
      Test_support.expect_compile_error_contains
        "typecheck_logical_or_rhs" "type mismatch"
        (fun () -> ignore (infer "False || 1")))

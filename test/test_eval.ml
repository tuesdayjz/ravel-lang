let cases_dir = "test/cases/eval"

let run () =
  Test_support.run_test "eval_builtin_add" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/builtin_add.rvl") in
      Test_support.assert_nat_value_equal "eval_builtin_add" 5 result.value);

  Test_support.run_test "eval_recursive_plus" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/recursive_plus.rvl") in
      Test_support.assert_nat_value_equal "eval_recursive_plus" 5 result.value);

  Test_support.run_test "eval_double_with_dup" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/double_with_dup.rvl") in
      Test_support.assert_nat_value_equal "eval_double_with_dup" 6 result.value);

  Test_support.run_test "eval_automatic_dup_drop" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/automatic_dup_drop.rvl") in
      Test_support.assert_nat_value_equal "eval_automatic_dup_drop" 10 result.value);

  Test_support.run_test "eval_closures" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/closures.rvl") in
      Test_support.assert_nat_value_equal "eval_closures" 13 result.value);

  Test_support.run_test "eval_duplicated_closure_capture" (fun () ->
      let result =
        Driver.run_file (cases_dir ^ "/duplicated_closure_capture.rvl")
      in
      Test_support.assert_nat_value_equal "eval_duplicated_closure_capture" 11
        result.value);

  Test_support.run_test "eval_catchall_clause" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/catchall_clause.rvl") in
      Test_support.assert_nat_value_equal "eval_catchall_clause" 4 result.value);

  Test_support.run_test "eval_wildcard_argument" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/wildcard_argument.rvl") in
      Test_support.assert_nat_value_equal "eval_wildcard_argument" 4 result.value);

  Test_support.run_test "eval_constructor_value" (fun () ->
      let result =
        Driver.run_file ~allow_undeclared_constructors:true
          (cases_dir ^ "/constructor_value.rvl")
      in
      Test_support.assert_value_string_equal "eval_constructor_value"
        "Cons(1, Nil)" result.value);

  Test_support.run_test "eval_declared_option" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/declared_option.rvl") in
      Test_support.assert_nat_value_equal "eval_declared_option" 5 result.value);

  Test_support.run_test "eval_deep_pattern_match" (fun () ->
      let result =
        Driver.run_file ~allow_undeclared_constructors:true
          (cases_dir ^ "/deep_pattern_match.rvl")
      in
      Test_support.assert_nat_value_equal "eval_deep_pattern_match" 4 result.value);

  Test_support.run_test "eval_multi_argument_pattern_match" (fun () ->
      let result =
        Driver.run_file ~allow_undeclared_constructors:true
          (cases_dir ^ "/multi_argument_pattern_match.rvl")
      in
      Test_support.assert_nat_value_equal "eval_multi_argument_pattern_match" 3
        result.value);

  Test_support.run_test "eval_pattern_fallback" (fun () ->
      let result =
        Driver.run_file ~allow_undeclared_constructors:true
          (cases_dir ^ "/pattern_fallback.rvl")
      in
      Test_support.assert_value_string_equal "eval_pattern_fallback"
        "Cons(1, Nil)" result.value);

  Test_support.run_test "eval_mutual_recursion" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/mutual_recursion.rvl") in
      Test_support.assert_nat_value_equal "eval_mutual_recursion" 1 result.value);

  Test_support.run_test "eval_recursive_sum_to" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/recursive_sum_to.rvl") in
      Test_support.assert_nat_value_equal "eval_recursive_sum_to" 10 result.value);

  Test_support.run_test "eval_factorial" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/factorial.rvl") in
      Test_support.assert_nat_value_equal "eval_factorial" 120 result.value);

  Test_support.run_test "eval_logic_arith" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/logic_arith.rvl") in
      Test_support.assert_nat_value_equal "eval_logic_arith" 1 result.value);

  Test_support.run_test "eval_work_pool" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/work_pool.rvl") in
      Test_support.assert_nat_value_equal "eval_work_pool" 86 result.value);

  Test_support.run_test "eval_stdlib_list_option" (fun () ->
      let result =
        Driver.run_file (cases_dir ^ "/stdlib_list_option.rvl")
      in
      Test_support.assert_nat_value_equal "eval_stdlib_list_option" 28
        result.value);

  Test_support.run_test "eval_strings_output" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/strings_output.rvl") in
      Test_support.assert_nat_value_equal "eval_strings_output result" 0
        result.value;
      if result.output <> "ravel=42\n" then
        Test_support.failf "eval_strings_output: expected output %S, got %S"
          "ravel=42\n" result.output);

  Test_support.run_test "eval_syntax_sugar" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/syntax_sugar.rvl") in
      Test_support.assert_nat_value_equal "eval_syntax_sugar" 12 result.value);

  Test_support.run_test "eval_parametric_tree" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/parametric_tree.rvl") in
      Test_support.assert_nat_value_equal "eval_parametric_tree" 12 result.value;
      Test_support.assert_signatures "eval_parametric_tree signatures"
        [
          ("tree_sum", "(Tree Nat) -> Nat");
          ("tree_map", "forall a b. ((a) -> b, Tree a) -> Tree b");
        ]
        result.types);

  Test_support.run_test "eval_native_arithmetic" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/native_arithmetic.rvl") in
      Test_support.assert_nat_value_equal "eval_native_arithmetic" 1000001
        result.value;
      if Driver.step_count result > 10 then
        Test_support.failf
          "eval_native_arithmetic: expected O(1) interactions, got %d"
          (Driver.step_count result));
  Test_support.run_test "eval_modules" (fun () ->
      let result = Driver.run_file "test/cases/modules/Main.rvl" in
      Test_support.assert_nat_value_equal "eval_modules" 23 result.value;
      Test_support.assert_signatures "eval_modules signatures"
        [
          ("List.is_empty", "forall a. (List.List a) -> Bool");
          ("List.length", "forall a. (List.List a) -> Nat");
          ("List.append", "forall a. (List.List a, List.List a) -> List.List a");
          ("List.concat", "forall a. (List.List (List.List a)) -> List.List a");
          ("List.map", "forall a b. (List.List a, (a) -> b) -> List.List b");
          ( "List.flat_map",
            "forall a b. (List.List b, (b) -> List.List a) -> List.List a" );
          ("List.fold", "forall a b. (List.List a, b, (b, a) -> b) -> b");
          ("List.fold_right", "forall a b. (List.List a, b, (a, b) -> b) -> b");
          ("List.sum", "(List.List Nat) -> Nat");
          ("List.product", "(List.List Nat) -> Nat");
          ("List.filter", "forall a. (List.List a, (a) -> Bool) -> List.List a");
          ("List.count", "forall a. (List.List a, (a) -> Bool) -> Nat");
          ("List.any", "forall a. (List.List a, (a) -> Bool) -> Bool");
          ("List.all", "forall a. (List.List a, (a) -> Bool) -> Bool");
          ("List.reverse", "forall a. (List.List a) -> List.List a");
          ("List.head_or", "forall a. (List.List a, a) -> a");
          ("List.tail", "forall a. (List.List a) -> List.List a");
          ("List.last_or", "forall a. (List.List a, a) -> a");
          ("List.nth_or", "forall a. (List.List a, Nat, a) -> a");
          ("List.take", "forall a. (Nat, List.List a) -> List.List a");
          ("List.skip", "forall a. (Nat, List.List a) -> List.List a");
          ("List.range", "(Nat, Nat) -> List.List Nat");
          ("List.replicate", "forall a. (Nat, a) -> List.List a");
          ( "List.zip_with",
            "forall a b c. (List.List a, List.List b, (a, b) -> c) -> List.List c"
          );
          ("List.intersperse", "forall a. (a, List.List a) -> List.List a");
          ("Vec.swap", "forall a b. (Vec.Pair b a) -> Vec.Pair a b");
          ("Vec.sum_pair", "(Vec.Pair Nat Nat) -> Nat");
          ("Vec.double", "(Nat) -> Nat");
          ("Vec.make_adder", "(Nat) -> (Nat) -> Nat");
          ("Vec.list_total", "(List.List Nat) -> Nat");
          ("unbox", "(Box) -> Nat");
        ]
        result.types);

  Test_support.run_test "eval_modules_nested_imports" (fun () ->
      let result = Driver.run_file "test/cases/modules/Nested.rvl" in
      Test_support.assert_nat_value_equal "eval_modules_nested_imports" 1
        result.value);

  Test_support.run_test "examples_gallery" (fun () ->
      let check label path expected_output =
        let result = Driver.run_file path in
        Test_support.assert_nat_value_equal (label ^ " result") 0 result.value;
        if result.output <> expected_output then
          Test_support.failf "%s: expected output %S, got %S" label
            expected_output result.output
      in
      check "examples_gallery parametric_result"
        "examples/parametric_result.rvl" "total: 85\n";
      check "examples_gallery list_stats" "examples/list_stats.rvl"
        "count=4 total=60 best=20\n";
      check "examples_gallery receipt" "examples/receipt.rvl"
        "apples: $120\nbread: $110\nTOTAL: $230\n";
      check "examples_gallery modules" "examples/modules/shapes.rvl"
        "small circle r=2; scaled total area=128\n";
      check "examples_gallery stdlib_tour" "examples/stdlib_tour.rvl"
        "min=$12; 30 at index 2; total=99\n";
      check "examples_gallery functions_and_operators"
        "examples/functions_and_operators.rvl"
        "scaled=20 quotient=3 remainder=2 reduced=12 ok\n");

  Test_support.run_test "run_file_fixture" (fun () ->
      let result = Driver.run_file (cases_dir ^ "/builtin_add.rvl") in
      Test_support.assert_nat_value_equal "run_file_fixture" 5 result.value);

  Test_support.run_test "closure_strategy_invariance" (fun () ->
      let source =
        Test_support.read_case (cases_dir ^ "/duplicated_closure_capture.rvl")
      in
      let first = Driver.run_string ~strategy:Driver.First source in
      let random = Driver.run_string ~strategy:Driver.Random ~seed:42 source in
      Test_support.assert_value_string_equal "closure_strategy_invariance"
        (Interaction_net.value_to_string first.value) random.value);

  Test_support.run_test "strategy_invariance" (fun () ->
      let source = Test_support.read_case (cases_dir ^ "/double_with_dup.rvl") in
      let first = Driver.run_string ~strategy:Driver.First source in
      let random = Driver.run_string ~strategy:Driver.Random ~seed:42 source in
      Test_support.assert_value_string_equal "strategy_invariance value"
        (Interaction_net.value_to_string first.value) random.value;
      Test_support.assert_int_equal "strategy_invariance steps"
        (Driver.step_count first) (Driver.step_count random));

  Test_support.run_test "eval_huge_native_nat" (fun () ->
      let add = Driver.run_string "add(100000000, 1)" in
      Test_support.assert_nat_value_equal "eval_huge_native_nat add"
        100000001 add.value;
      if Driver.step_count add > 5 then
        Test_support.failf "eval_huge_native_nat add: expected <= 5 steps, got %d"
          (Driver.step_count add);
      let mul = Driver.run_string "mul(100000, 100000)" in
      Test_support.assert_nat_value_equal "eval_huge_native_nat mul"
        10000000000 mul.value;
      if Driver.step_count mul > 5 then
        Test_support.failf "eval_huge_native_nat mul: expected <= 5 steps, got %d"
          (Driver.step_count mul));

  Test_support.run_test "eval_sum_to_scaling" (fun () ->
      let result =
        Driver.run_string
          "def sum_to(0) = 0\n\ndef sum_to(succ(n)) = add(n, sum_to(n))\n\nsum_to(200)"
      in
      Test_support.assert_nat_value_equal "eval_sum_to_scaling" 19900 result.value;
      if Driver.step_count result > 2000 then
        Test_support.failf
          "eval_sum_to_scaling: expected linear interactions, got %d"
          (Driver.step_count result));

  Test_support.run_test "confluence_work_pool" (fun () ->
      let path = cases_dir ^ "/work_pool.rvl" in
      let first = Driver.run_file ~strategy:Driver.First path in
      let random1 =
        Driver.run_file ~strategy:Driver.Random ~seed:1 path
      in
      let random7 =
        Driver.run_file ~strategy:Driver.Random ~seed:7 path
      in
      List.iter
        (fun (label, (result : Driver.run_result)) ->
          Test_support.assert_nat_value_equal label 86 result.value;
          Test_support.assert_int_equal (label ^ " steps")
            (Driver.step_count first) (Driver.step_count result))
        [
          ("confluence_work_pool random seed 1", random1);
          ("confluence_work_pool random seed 7", random7);
        ]);

  Test_support.run_test "eval_nested_match_captures" (fun () ->
      let result =
        Driver.run_string
          "def pick(x) = match x with\n| 0 -> 10\n| succ(n) -> match n with\n  | 0 -> 20\n  | succ(m) -> add(m, 30)\n\nlet offset = 5 in\nmatch pick(4) with\n| succ(k) -> add(k, offset)\n| 0 -> offset\n"
      in
      Test_support.assert_nat_value_equal "eval_nested_match_captures" 36
        result.value);

  Test_support.run_test "eval_core_bool" (fun () ->
      let result =
        Driver.run_string
          "def pick(True) = True\n\ndef pick(False) = False\n\nif pick(True) then 1 else 0\n"
      in
      Test_support.assert_nat_value_equal "eval_core_bool" 1 result.value);

  Test_support.run_test "eval_native_overflow" (fun () ->
      Test_support.expect_runtime_error "eval_native_overflow add"
        "natural overflow in addition"
        (fun () ->
          ignore (Driver.run_string (Printf.sprintf "add(%d, 1)" max_int)));
      Test_support.expect_runtime_error "eval_native_overflow mul"
        "natural overflow in multiplication"
        (fun () ->
          ignore (Driver.run_string (Printf.sprintf "mul(%d, 2)" max_int))));

  Test_support.run_test "eval_duplicate_module_import" (fun () ->
      let result =
        Driver.run_string
          ~base_dir:(Sys.getcwd () ^ "/test/cases/modules")
          "import Vec\nimport Vec\n\nVec.double(4)"
      in
      Test_support.assert_nat_value_equal "eval_duplicate_module_import" 8
        result.value);

  Test_support.run_test "eval_operator_suite" (fun () ->
      let nat label source expected =
        let result = Driver.run_string source in
        Test_support.assert_nat_value_equal label expected result.value
      in
      let bool label source expected =
        let result = Driver.run_string source in
        Test_support.assert_value_string_equal label expected result.value
      in
      nat "eval_operator_suite sub" "7 - 2" 5;
      nat "eval_operator_suite precedence" "10 - 2 * 3" 4;
      nat "eval_operator_suite div" "17 / 5" 3;
      nat "eval_operator_suite mod" "17 % 5" 2;
      nat "eval_operator_suite mixed arithmetic" "(17 - 2) / 3 % 2" 1;
      bool "eval_operator_suite gt" "7 > 2" "True";
      bool "eval_operator_suite le" "2 <= 2" "True";
      bool "eval_operator_suite ge" "2 >= 3" "False";
      bool "eval_operator_suite neq" "2 != 3" "True";
      bool "eval_operator_suite string eq" "eq(\"a\", \"a\")" "True";
      bool "eval_operator_suite string lt" "\"a\" < \"b\"" "True";
      bool "eval_operator_suite string le" "\"a\" <= \"a\"" "True";
      bool "eval_operator_suite string gt" "\"a\" > \"b\"" "False";
      bool "eval_operator_suite string ge" "\"b\" >= \"b\"" "True";
      bool "eval_operator_suite string neq" "\"a\" != \"b\"" "True");

  Test_support.run_test "eval_native_string_and_math_helpers" (fun () ->
      let length =
        Driver.run_string "import String\n\nString.length(\"hello\")"
      in
      Test_support.assert_nat_value_equal "String.length" 5 length.value;
      let slice =
        Driver.run_string "import String\n\nString.slice(\"hello\", 1, 4)"
      in
      Test_support.assert_value_string_equal "String.slice" "ell" slice.value;
      let equal =
        Driver.run_string "import String\n\nString.equal(\"a\", \"a\")"
      in
      Test_support.assert_value_string_equal "String.equal" "True" equal.value;
      let less =
        Driver.run_string "import String\n\nString.less(\"b\", \"a\")"
      in
      Test_support.assert_value_string_equal "String.less" "False" less.value;
      let sub =
        Driver.run_string "import Math\n\nMath.sub(2, 7)"
      in
      Test_support.assert_nat_value_equal "Math.sub saturates" 0 sub.value;
      let div =
        Driver.run_string "import Math\n\nMath.div(17, 5)"
      in
      Test_support.assert_nat_value_equal "Math.div" 3 div.value;
      let mod_ =
        Driver.run_string "import Math\n\nMath.mod(17, 5)"
      in
      Test_support.assert_nat_value_equal "Math.mod" 2 mod_.value);

  Test_support.run_test "eval_short_circuit_logical_operators" (fun () ->
      let source expression =
        Printf.sprintf "def loop(x) = loop(x)\n\n%s" expression
      in
      let and_result =
        Driver.run_string ~max_steps:200 (source "False && loop(0)")
      in
      Test_support.assert_value_string_equal "eval_short_circuit &&"
        "False" and_result.value;
      let or_result =
        Driver.run_string ~max_steps:200 (source "True || loop(0)")
      in
      Test_support.assert_value_string_equal "eval_short_circuit ||"
        "True" or_result.value;
      let strict_result =
        Driver.run_string ~max_steps:200 (source "True && False")
      in
      Test_support.assert_value_string_equal "eval_short_circuit strict"
        "False" strict_result.value;
      let precedence_result =
        Driver.run_string ~max_steps:200 (source "False || True && False")
      in
      Test_support.assert_value_string_equal "logical precedence"
        "False" precedence_result.value);

  Test_support.run_test "eval_first_class_primitives" (fun () ->
      let fold_add =
        Driver.run_string
          "import List\n\nList.fold(List.Cons(1, List.Cons(2, List.Nil)), 0, add)"
      in
      Test_support.assert_nat_value_equal "first-class add" 3 fold_add.value;
      let compare =
        Driver.run_string
          "def apply2(f, x, y) = f(x, y)\n\napply2(eq, 1, 1)"
      in
      Test_support.assert_value_string_equal "first-class eq" "True"
        compare.value;
      let string_compare =
        Driver.run_string
          "def apply2(f, x, y) = f(x, y)\n\napply2(str_eq, \"a\", \"a\")"
      in
      Test_support.assert_value_string_equal "first-class str_eq" "True"
        string_compare.value);

  Test_support.run_test "eval_shadowing_restores_outer_binding" (fun () ->
      let result =
        Driver.run_string
          "let x = 1 in let y = (let x = add(x, 1) in x) in add(x, y)"
      in
      Test_support.assert_nat_value_equal "eval_shadowing_restores_outer_binding"
        3 result.value;
      let same =
        Driver.run_string "let x = 1 in let x = add(x, 1) in x"
      in
      Test_support.assert_nat_value_equal "eval_shadowing_consistent" 2
        same.value);

  Test_support.run_test "shadowing_check_and_runtime_agree" (fun () ->
      let source =
        "def add(x, y) = mul(x, y)\n\nlet x = 1 in\nlet y = (let x = add(x, 3) in x) in\nadd(x, y)"
      in
      let loaded = Driver.load_string source in
      ignore (Type_checker.check loaded.program);
      let result = Driver.run_loaded loaded in
      Test_support.assert_nat_value_equal
        "shadowing_check_and_runtime_agree" 3 result.value);

  Test_support.run_test "eval_function_type_in_data" (fun () ->
      let result =
        Driver.run_string
          "data B = B((Nat) -> Nat)\n\nlet b = B(fun(x) = add(x, 1)) in match b with\n| B(f) -> f(4)"
      in
      Test_support.assert_nat_value_equal "eval_function_type_in_data" 5
        result.value;
      let result_multi =
        Driver.run_string
          "data F = F((Nat, Nat) -> Nat)\n\ndef call(F(f), x, y) = f(x, y)\n\ncall(F(add), 2, 3)"
      in
      Test_support.assert_nat_value_equal "eval_function_type_in_data multi"
        5 result_multi.value);

  Test_support.run_test "eval_log_only_recorded_when_trace_requested" (fun () ->
      let untraced = Driver.run_string "add(1, 2)" in
      Test_support.assert_nat_value_equal "untraced value" 3 untraced.value;
      Test_support.assert_int_equal "untraced steps" 3
        (Driver.step_count untraced);
      if untraced.log <> [] then
        Test_support.failf "untraced log: expected empty log, got %d entries"
          (List.length untraced.log);
      let traced = Driver.run_string ~trace:true "add(1, 2)" in
      Test_support.assert_int_equal "traced steps" 3
        (Driver.step_count traced);
      if traced.log = [] then Test_support.failf "traced log: expected entries");

  Test_support.run_test "eval_internal_constructor_names_available" (fun () ->
      let result =
        Driver.run_string
          "data E = Lit(Nat) | Sub(E, E)\ndata N = Div | Mod | Gt | World | Argv | Dup | Era | Root | Succ\ndef eval(Lit(n)) = n\ndef eval(Sub(a, b)) = sub(eval(a), eval(b))\ndef tag(Div) = 1\ndef tag(Mod) = 2\ndef tag(Gt) = 3\ndef tag(World) = 4\ndef tag(Argv) = 5\ndef tag(Dup) = 6\ndef tag(Era) = 7\ndef tag(Root) = 8\ndef tag(Succ) = 9\nadd(eval(Sub(Lit(9), Lit(4))), tag(Argv))"
      in
      Test_support.assert_nat_value_equal "internal constructor names" 10
        result.value);

  Test_support.run_test "eval_nested_unparenthesized_match" (fun () ->
      let source scrutinee =
        Printf.sprintf
          "match %s with\n| True -> match False with\n  | True -> 1\n  | False -> 2\n| False -> 3\n"
          scrutinee
      in
      let true_result = Driver.run_string (source "True") in
      Test_support.assert_nat_value_equal "nested match True" 2
        true_result.value;
      let false_result = Driver.run_string (source "False") in
      Test_support.assert_nat_value_equal "nested match False" 3
        false_result.value);

  Test_support.run_test "eval_pattern_default_branch_and_wide_match" (fun () ->
      let default_result =
        Driver.run_string
          "data C = A | B | C | D\n\ndef f(A) = 1\n\ndef f(_) = 2\n\nadd(f(A), add(f(C), f(D)))"
      in
      Test_support.assert_nat_value_equal
        "eval_pattern_default_branch_and_wide_match default" 5
        default_result.value;
      let row constructor =
        String.concat ", " (List.init 10 (fun _ -> constructor))
      in
      let source =
        Printf.sprintf
          "data C = A | B | C | D\n\ndef f(%s) = 0\n\ndef f(%s) = 1\n\ndef f(%s) = 2\n\ndef f(%s) = 3\n\ndef f(%s) = 4\n\nf(%s)\n"
          (row "A") (row "B") (row "C") (row "D") (row "_") (row "B")
      in
      let wide = Driver.run_string source in
      Test_support.assert_nat_value_equal "wide pattern match" 1 wide.value);

  Test_support.run_test "eval_print_order_and_output" (fun () ->
      let source =
        "import String\n\nlet a = String.print_line(\"one\") in\nlet b = String.print_line(\"two\") in\nlet c = String.print_line(\"three\") in\nadd(a, add(b, c))"
      in
      let expected = "one\ntwo\nthree\n" in
      let check label result =
        if result.Driver.output <> expected then
          Test_support.failf "%s: expected output %S, got %S" label expected
            result.Driver.output
      in
      check "print order first" (Driver.run_string source);
      check "print order random 1"
        (Driver.run_string ~strategy:Driver.Random ~seed:1 source);
      check "print order random 7"
        (Driver.run_string ~strategy:Driver.Random ~seed:7 source));

  Test_support.run_test "eval_file_io_primitives" (fun () ->
      let path = Filename.temp_file "ravel_io_" ".txt" in
      let source =
        Printf.sprintf
          "import String\n\nlet n = write_file(%S, \"hello\") in\nlet text = read_file(%S) in\nadd(n, String.length(text))"
          path path
      in
      Fun.protect
        ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
        (fun () ->
          let result = Driver.run_string source in
          Test_support.assert_nat_value_equal "eval_file_io_primitives" 5
            result.value;
          if Driver.read_file path <> "hello" then
            Test_support.failf "eval_file_io_primitives: file content mismatch"));

  Test_support.run_test "iterative_readback_value_and_trace" (fun () ->
      let depth = 60000 in
      let net = ref Interaction_net.empty_net in
      let tail, initial =
        Interaction_net.new_agent "List.Nil" 0 !net
      in
      net := initial;
      let current = ref (tail, 0) in
      for i = 1 to depth do
        let cons, with_cons =
          Interaction_net.new_agent "List.Cons" 2 !net
        in
        let elem, with_elem =
          Interaction_net.new_nat (i mod 1000) with_cons
        in
        let connected =
          with_elem
          |> Interaction_net.connect (cons, 1) (elem, 0)
          |> Interaction_net.connect (cons, 2) !current
        in
        net := connected;
        current := (cons, 0)
      done;
      let value = Interaction_net.readback_value !net !current in
      let rendered = Interaction_net.value_to_string value in
      if String.length rendered < depth then
        Test_support.failf "iterative_readback_value_and_trace: short render";
      let unary = ref (Interaction_net.VConstr ("Z", [])) in
      for _ = 1 to depth do
        unary := Interaction_net.VConstr ("S", [ !unary ])
      done;
      (match Interaction_net.int_of_value_opt !unary with
      | Some n ->
          Test_support.assert_int_equal "iterative int_of_value_opt" depth n
      | None -> Test_support.failf "iterative int_of_value_opt: got None");
      let log = ref [] in
      for _ = 1 to 100000 do
        log := ("A", "B") :: !log
      done;
      let trace = Interaction_net.show_log !log in
      if String.length trace < 100000 then
        Test_support.failf "iterative trace rendering: trace too short");

  Test_support.run_test "internal_names_hidden_in_values_and_traces" (fun () ->
      let check label text =
        if Test_support.contains text "$" then
          Test_support.failf "%s: leaked internal symbol in %S" label text
      in
      let result = Driver.run_string "add" in
      Test_support.assert_value_string_equal "primitive value display"
        "<function>" result.value;
      let traced = Driver.run_string ~trace:true "add(1, 2)" in
      check "trace display" (Driver.trace traced);
      let message =
        Test_support.compile_error_message "match type error"
          (fun () ->
            Driver.run_string
              "match True with\n| True -> \"x\"\n| False -> 0")
      in
      if Test_support.contains message "$" then
        Test_support.failf "internal match name leaked in error: %S" message;
      if not (Test_support.contains message "match expression") then
        Test_support.failf "expected match expression subject, got %S" message);

  Test_support.run_test "eval_fib_18_performance" (fun () ->
      let source =
        "def fib(0) = 0\n\ndef fib(succ(0)) = 1\n\ndef fib(succ(succ(n))) = add(fib(succ(n)), fib(n))\n\nfib(18)"
      in
      let result = Driver.run_string source in
      Test_support.assert_nat_value_equal "eval_fib_18_performance" 2584
        result.value;
      if Driver.step_count result > 41000 then
        Test_support.failf "fib(18): expected <= 41000 steps, got %d"
          (Driver.step_count result);
      if result.log <> [] then
        Test_support.failf "fib(18): trace log should not be recorded without --trace")

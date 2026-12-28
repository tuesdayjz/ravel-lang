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
        "min=$12; 30 at index 2; total=99\n");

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

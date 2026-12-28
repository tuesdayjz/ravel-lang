let cases_dir = "test/cases/error"

let run () =


  Test_support.run_test "dup_binders_must_differ" (fun () ->
      Test_support.expect_compile_error "dup_binders_must_differ"
        "dup binders must be distinct"
        (fun () -> Driver.run_file (cases_dir ^ "/dup_binders_must_differ.rvl")));

  Test_support.run_test "undefined_function_error" (fun () ->
      Test_support.expect_compile_error "undefined_function_error"
        "type error at line 1, column 1: undefined function 'foo'"
        (fun () -> Driver.run_file (cases_dir ^ "/undefined_function.rvl")));

  Test_support.run_test "non_exhaustive_function_error" (fun () ->
      Test_support.expect_compile_error "non_exhaustive_function_error"
        "function 'only_zero' is non-exhaustive for data type 'Nat'; missing constructor(s): S, or include a variable or '_' fallback"
        (fun () -> Driver.run_file (cases_dir ^ "/non_exhaustive_function.rvl")));

  Test_support.run_test "non_exhaustive_declared_data_error" (fun () ->
      Test_support.expect_compile_error "non_exhaustive_declared_data_error"
        "function 'is_empty' is non-exhaustive for data type 'List'; missing constructor(s): Cons, or include a variable or '_' fallback"
        (fun () ->
          Driver.run_file (cases_dir ^ "/non_exhaustive_declared_data.rvl")));

  Test_support.run_test "mixed_data_families_error" (fun () ->
      (* The type checker runs first and reports the same confusion as an
         argument type mismatch; the compiler's dedicated message is what
         surfaces when type checking is bypassed. *)
      Test_support.expect_compile_error "mixed_data_families_error"
        "type error at line 6, column 1: function 'classify', argument 1: type mismatch: Option is not compatible with List"
        (fun () -> Driver.run_file (cases_dir ^ "/mixed_data_families.rvl"));
      Test_support.expect_compile_error "mixed_data_families_error_unchecked"
        "function 'classify' mixes constructors from different data types in one pattern column: List, Option"
        (fun () ->
          Driver.run_file ~type_check:false
            (cases_dir ^ "/mixed_data_families.rvl")));

  Test_support.run_test "module_with_main_rejected" (fun () ->
      Test_support.expect_compile_error_contains
        "module_with_main_rejected"
        "must not contain a top-level expression"
        (fun () ->
          Driver.run_string
            ~base_dir:(Sys.getcwd () ^ "/test/cases/modules")
            "import BadModule\n\n0"));

  Test_support.run_test "missing_module_reported" (fun () ->
      Test_support.expect_compile_error_contains "missing_module_reported"
        "cannot load module 'Missing'"
        (fun () ->
          Driver.run_string
            ~base_dir:(Sys.getcwd () ^ "/test/cases/modules")
            "import Missing\n\n0"));

  Test_support.run_test "cyclic_module_import_reported" (fun () ->
      Test_support.expect_compile_error_contains
        "cyclic_module_import_reported" "cyclic module import"
        (fun () ->
          Driver.run_string
            ~base_dir:(Sys.getcwd () ^ "/test/cases/modules")
            "import CycleA\n\n0"));

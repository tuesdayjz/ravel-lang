let cases_dir = "test/cases/parse"

let run () =
  Test_support.run_test "parse_expression_only_program" (fun () ->
      let actual = Parser.parse (Test_support.read_case (cases_dir ^ "/expression_only_program.rvl")) in
      let expected =
        {
          Ast.imports = [];
          type_definitions = [];
          definitions = [];
          main = Ast.Apply (Ast.Var "add", [ Ast.Int 2; Ast.Int 3 ]);
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_expression_only_program" expected actual);

  Test_support.run_test "parse_function_definition_program" (fun () ->
      let actual =
        Parser.parse (Test_support.read_case (cases_dir ^ "/function_definition_program.rvl"))
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions = [];
          definitions =
            [
              {
                Ast.name = "plus";
                patterns = [ Ast.PZero; Ast.PVar "y" ];
                body = Ast.Var "y";
                pos = Test_support.dummy_pos;
              };
              {
                Ast.name = "plus";
                patterns = [ Ast.PSucc "x"; Ast.PVar "y" ];
                body =
                  Ast.Succ
                    (Ast.Apply (Ast.Var "plus", [ Ast.Var "x"; Ast.Var "y" ]));
                pos = Test_support.dummy_pos;
              };
            ];
          main = Ast.Apply (Ast.Var "plus", [ Ast.Int 2; Ast.Int 3 ]);
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_function_definition_program" expected actual);

  Test_support.run_test "parse_comments_and_whitespace" (fun () ->
      let actual =
        Parser.parse (Test_support.read_case (cases_dir ^ "/comments_and_whitespace.rvl"))
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions = [];
          definitions = [];
          main = Ast.Let ("x", Ast.Int 2, Ast.Drop (Ast.Var "x", Ast.Int 0));
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_comments_and_whitespace" expected actual);

  Test_support.run_test "parse_nested_constructor_patterns" (fun () ->
      let actual =
        Parser.parse
          (Test_support.read_case (cases_dir ^ "/nested_constructor_patterns.rvl"))
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions = [];
          definitions =
            [
              {
                Ast.name = "head_or";
                patterns =
                  [
                    Ast.PConstr ("Cons", [ Ast.PVar "x"; Ast.PWildcard ]);
                    Ast.PVar "fallback";
                  ];
                body = Ast.Var "x";
                pos = Test_support.dummy_pos;
              };
              {
                Ast.name = "head_or";
                patterns = [ Ast.PConstr ("Nil", []); Ast.PVar "fallback" ];
                body = Ast.Var "fallback";
                pos = Test_support.dummy_pos;
              };
            ];
          main =
            Ast.Apply
              ( Ast.Var "head_or",
                [
                  Ast.Constr
                    ("Cons", [ Ast.Succ (Ast.Int 0); Ast.Constr ("Nil", []) ]);
                  Ast.Int 0;
                ] );
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_nested_constructor_patterns"
        expected actual);

  Test_support.run_test "parse_data_declarations" (fun () ->
      let actual =
        Parser.parse (Test_support.read_case (cases_dir ^ "/data_declarations.rvl"))
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions =
            [
              {
                Ast.type_name = "List";
                type_params = [];
                constructors =
                  [
                    { Ast.ctor_name = "Nil"; ctor_fields = None };
                    { Ast.ctor_name = "Cons"; ctor_fields = None };
                  ];
              };
              {
                Ast.type_name = "Option";
                type_params = [];
                constructors =
                  [
                    { Ast.ctor_name = "None"; ctor_fields = None };
                    { Ast.ctor_name = "Some"; ctor_fields = None };
                  ];
              };
            ];
          definitions = [];
          main = Ast.Constr ("Some", [ Ast.Constr ("Nil", []) ]);
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_data_declarations" expected actual);

  Test_support.run_test "parse_lambda_application" (fun () ->
      let actual =
        Parser.parse (Test_support.read_case (cases_dir ^ "/lambda_application.rvl"))
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions = [];
          definitions = [];
          main =
            Ast.Let
              ( "apply",
                Ast.Lambda
                  ([ "f"; "x" ], Ast.Apply (Ast.Var "f", [ Ast.Var "x" ])),
                Ast.Apply
                  ( Ast.Var "apply",
                    [
                      Ast.Lambda ([ "n" ], Ast.Succ (Ast.Var "n"));
                      Ast.Int 4;
                    ] ) );
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_lambda_application" expected actual);

  Test_support.run_test "parse_records_positions" (fun () ->
      let program = Parser.parse "def f(0) = 0\n\nf(0)" in
      (match program.Ast.definitions with
      | [ d ] ->
          Test_support.assert_position_equal "definition position"
            { Ravel_error.line = 1; column = 1 }
            d.Ast.pos
      | defs ->
          Test_support.failf "parse_records_positions: expected 1 definition, got %d"
            (List.length defs));
      Test_support.assert_position_equal "main position"
        { Ravel_error.line = 3; column = 1 }
        program.Ast.main_pos);

  Test_support.run_test "parse_error" (fun () ->
      Test_support.expect_parse_error "parse_error" (fun () ->
          Parser.parse (Test_support.read_case (cases_dir ^ "/parse_error_missing_paren.rvl"))));

  Test_support.run_test "parse_new_operators_and_precedence" (fun () ->
      let program = Parser.parse "10 - 2 * 3 / 1 % 2 > 1 <= 2 != 3" in
      let expected =
        Ast.Primitive
          ( "neq",
            [
              Ast.Primitive
                ( "leq",
                  [
                    Ast.Primitive
                      ( "gt",
                        [
                          Ast.Primitive
                            ( "sub",
                              [
                                Ast.Int 10;
                                Ast.Primitive
                                  ( "mod",
                                    [
                                      Ast.Primitive
                                        ( "div",
                                          [
                                            Ast.Primitive
                                              ("mul", [ Ast.Int 2; Ast.Int 3 ]);
                                            Ast.Int 1;
                                          ] );
                                      Ast.Int 2;
                                    ] );
                              ] );
                          Ast.Int 1;
                        ] );
                    Ast.Int 2;
                  ] );
              Ast.Int 3;
            ] )
      in
      Test_support.assert_program_equal "parse_new_operators_and_precedence"
        {
          Ast.imports = [];
          type_definitions = [];
          definitions = [];
          main = expected;
          main_pos = Test_support.dummy_pos;
        }
        program);

  Test_support.run_test "parse_logical_operators_and_precedence" (fun () ->
      let true_ = Ast.Constr ("True", []) in
      let false_ = Ast.Constr ("False", []) in
      let and_ lhs rhs =
        Ast.Match
          ( lhs,
            [
              (Ast.PConstr ("True", []), rhs);
              (Ast.PConstr ("False", []), false_);
            ] )
      in
      let or_ lhs rhs =
        Ast.Match
          ( lhs,
            [
              (Ast.PConstr ("True", []), true_);
              (Ast.PConstr ("False", []), rhs);
            ] )
      in
      let check label source expected =
        Test_support.assert_program_equal label
          {
            Ast.imports = [];
            type_definitions = [];
            definitions = [];
            main = expected;
            main_pos = Test_support.dummy_pos;
          }
          (Parser.parse source)
      in
      check "parse && binds tighter than ||" "True && False || True"
        (or_ (and_ true_ false_) true_);
      check "parse || with nested &&" "False || True && False"
        (or_ false_ (and_ true_ false_)));

  Test_support.run_test "parse_function_types_in_data" (fun () ->
      let actual =
        Parser.parse "data B = B((Nat) -> Nat)\n\ndata F = F((Nat, Nat) -> Nat)\n\n0"
      in
      let fn args result =
        Ast.TyArrow
          ( List.map (fun name -> Ast.TyName (name, [])) args,
            Ast.TyName (result, []) )
      in
      let expected =
        {
          Ast.imports = [];
          type_definitions =
            [
              {
                Ast.type_name = "B";
                type_params = [];
                constructors =
                  [
                    {
                      Ast.ctor_name = "B";
                      ctor_fields = Some [ fn [ "Nat" ] "Nat" ];
                    };
                  ];
              };
              {
                Ast.type_name = "F";
                type_params = [];
                constructors =
                  [
                    {
                      Ast.ctor_name = "F";
                      ctor_fields = Some [ fn [ "Nat"; "Nat" ] "Nat" ];
                    };
                  ];
              };
            ];
          definitions = [];
          main = Ast.Int 0;
          main_pos = Test_support.dummy_pos;
        }
      in
      Test_support.assert_program_equal "parse_function_types_in_data" expected
        actual)

type state = {
  tokens : Token.t array;
  mutable index : int;
  mutable match_boundary : int option;
}

type parsed = {
  imports : string list;
  type_definitions : Ast.type_definition list;
  definitions : Ast.definition list;
  main : Ast.expr option;
  main_pos : Ravel_error.position;
}

let current st = st.tokens.(st.index)
let current_kind st = (current st).Token.kind
let current_pos st = (current st).Token.start_pos

let advance st =
  if st.index < Array.length st.tokens - 1 then st.index <- st.index + 1

let expect st expected message =
  if expected (current_kind st) then advance st
  else Ravel_error.parse_error (current_pos st) message

let expect_ident st message =
  match current_kind st with
  | Token.TIdent name ->
      advance st;
      name
  | _ -> Ravel_error.parse_error (current_pos st) message

let expect_member_ident st message =
  match current_kind st with
  | Token.TIdent name ->
      advance st;
      name
  | Token.TDrop ->
      advance st;
      "drop"
  | _ -> Ravel_error.parse_error (current_pos st) message

let matches_lparen = function Token.TLParen -> true | _ -> false
let matches_rparen = function Token.TRParen -> true | _ -> false
let matches_equal = function Token.TEqual -> true | _ -> false
let matches_arrow = function Token.TArrow -> true | _ -> false

let base_name name =
  match String.rindex_opt name '.' with
  | Some index -> String.sub name (index + 1) (String.length name - index - 1)
  | None -> name

let starts_uppercase name =
  String.length name > 0
  &&
  match name.[0] with
  | 'A' .. 'Z' -> true
  | _ -> false

let is_constructor_name name = starts_uppercase (base_name name)

let expect_constructor_name st description =
  let name = expect_ident st (Printf.sprintf "expected %s" description) in
  if not (starts_uppercase name) then
    Ravel_error.parse_error (current_pos st)
      (Printf.sprintf "%s '%s' must begin with an uppercase letter" description
         name);
  name

let parse_qualified_ident st description =
  let first = expect_ident st (Printf.sprintf "expected %s" description) in
  let buffer = Buffer.create (String.length first) in
  Buffer.add_string buffer first;
  let rec loop () =
    match current_kind st with
    | Token.TDot ->
        advance st;
        let part = expect_member_ident st "expected identifier after '.'" in
        Buffer.add_char buffer '.';
        Buffer.add_string buffer part;
        loop ()
    | _ -> Buffer.contents buffer
  in
  loop ()

let rec parse_pattern_application_after_name st name =
  if name = "_" then
    Ravel_error.parse_error (current_pos st)
      "wildcard '_' cannot be applied as a constructor pattern";
  expect st matches_lparen "expected '(' after constructor name in pattern";
  let args =
    match current_kind st with
    | Token.TRParen -> []
    | _ ->
        let rec loop acc =
          let pattern = parse_pattern st in
          match current_kind st with
          | Token.TComma ->
              advance st;
              loop (pattern :: acc)
          | Token.TRParen -> List.rev (pattern :: acc)
          | _ ->
              Ravel_error.parse_error (current_pos st)
                "expected ',' or ')' in constructor pattern"
        in
        loop []
  in
  expect st matches_rparen "expected ')' after constructor pattern";
  Ast.PConstr (name, args)

and parse_succ_pattern st =
  expect st (function Token.TSucc -> true | _ -> false) "expected 'succ'";
  expect st matches_lparen "expected '(' after 'succ' in pattern";
  let pattern = parse_pattern st in
  expect st matches_rparen "expected ')' after succ(...) pattern";
  match pattern with
  | Ast.PVar name -> Ast.PSucc name
  | _ -> Ast.PConstr ("succ", [ pattern ])

and parse_pattern st =
  match current_kind st with
  | Token.TInt 0 ->
      advance st;
      Ast.PZero
  | Token.TInt _ ->
      Ravel_error.parse_error (current_pos st)
        "only 0 is allowed as a literal pattern; use succ(...) or a constructor pattern"
  | Token.TSucc -> parse_succ_pattern st
  | Token.TIdent _ ->
      let name = parse_qualified_ident st "expected pattern" in
      if matches_lparen (current_kind st) then
        parse_pattern_application_after_name st name
      else if name = "_" then Ast.PWildcard
      else if is_constructor_name name then Ast.PConstr (name, [])
      else Ast.PVar name
  | _ ->
      Ravel_error.parse_error (current_pos st)
        "expected a pattern (0, succ(...), constructor, variable, or _)"

let rec parse_nonempty_args st =
  let rec loop acc =
    let expr = parse_expr st in
    match current_kind st with
    | Token.TComma ->
        advance st;
        loop (expr :: acc)
    | Token.TRParen -> List.rev (expr :: acc)
    | _ ->
        Ravel_error.parse_error (current_pos st)
          "expected ',' or ')' in argument list"
  in
  loop []

and parse_args st =
  match current_kind st with
  | Token.TRParen -> []
  | _ -> parse_nonempty_args st

and parse_parenthesized_args st =
  expect st matches_lparen "expected '(' before argument list";
  let args = parse_args st in
  expect st matches_rparen "expected ')' after argument list";
  args

and parse_succ_expr st =
  expect st (function Token.TSucc -> true | _ -> false) "expected 'succ'";
  expect st matches_lparen "expected '(' after 'succ'";
  let expr = parse_expr st in
  expect st matches_rparen "expected ')' after succ(...)";
  Ast.Succ expr

and parse_expr st =
  match current_kind st with
  | Token.TLet -> parse_let st
  | Token.TDup -> parse_dup st
  | Token.TDrop -> parse_drop st
  | Token.TFun -> parse_lambda st
  | Token.TIf -> parse_if st
  | Token.TMatch -> parse_match st
  | _ -> parse_logical_or st

and parse_let st =
  expect st (function Token.TLet -> true | _ -> false) "expected 'let'";
  let name = expect_ident st "expected identifier after 'let'" in
  expect st matches_equal "expected '=' after binding name";
  let value = parse_expr st in
  expect st (function Token.TIn -> true | _ -> false)
    "expected 'in' after let-bound expression";
  let body = parse_expr st in
  Ast.Let (name, value, body)

and parse_dup st =
  expect st (function Token.TDup -> true | _ -> false) "expected 'dup'";
  let value = parse_expr st in
  expect st (function Token.TAs -> true | _ -> false)
    "expected 'as' after duplicated expression";
  let left = expect_ident st "expected first duplication binder" in
  expect st (function Token.TComma -> true | _ -> false)
    "expected ',' between duplication binders";
  let right = expect_ident st "expected second duplication binder" in
  expect st (function Token.TIn -> true | _ -> false)
    "expected 'in' after duplication binders";
  let body = parse_expr st in
  Ast.Dup (value, left, right, body)

and parse_drop st =
  expect st (function Token.TDrop -> true | _ -> false) "expected 'drop'";
  let value = parse_expr st in
  expect st (function Token.TIn -> true | _ -> false)
    "expected 'in' after dropped expression";
  let body = parse_expr st in
  Ast.Drop (value, body)

and parse_lambda st =
  expect st (function Token.TFun -> true | _ -> false) "expected 'fun'";
  expect st matches_lparen "expected '(' after 'fun'";
  let params =
    match current_kind st with
    | Token.TRParen -> []
    | _ ->
        let rec loop acc =
          let param = expect_ident st "expected lambda parameter" in
          match current_kind st with
          | Token.TComma ->
              advance st;
              loop (param :: acc)
          | Token.TRParen -> List.rev (param :: acc)
          | _ ->
              Ravel_error.parse_error (current_pos st)
                "expected ',' or ')' in lambda parameter list"
        in
        loop []
  in
  expect st matches_rparen "expected ')' after lambda parameters";
  expect st matches_equal "expected '=' after lambda parameters";
  Ast.Lambda (params, parse_expr st)

and parse_if st =
  expect st (function Token.TIf -> true | _ -> false) "expected 'if'";
  let condition = parse_expr st in
  expect st (function Token.TThen -> true | _ -> false)
    "expected 'then' after if condition";
  let then_branch = parse_expr st in
  expect st (function Token.TElse -> true | _ -> false)
    "expected 'else' after then branch";
  let else_branch = parse_expr st in
  Ast.Match
    ( condition,
      [
        (Ast.PConstr ("True", []), then_branch);
        (Ast.PConstr ("False", []), else_branch);
      ] )

and parse_match st =
  expect st (function Token.TMatch -> true | _ -> false) "expected 'match'";
  let scrutinee = parse_expr st in
  expect st (function Token.TWith -> true | _ -> false)
    "expected 'with' after match scrutinee";
  let pipe_belongs_here () =
    match st.match_boundary with
    | None -> true
    | Some boundary -> (current st).Token.start_pos.column > boundary
  in
  let parse_arm arm_column =
    let previous = st.match_boundary in
    st.match_boundary <- Some arm_column;
    Fun.protect
      ~finally:(fun () -> st.match_boundary <- previous)
      (fun () ->
        let pattern = parse_pattern st in
        expect st matches_arrow "expected '->' after match pattern";
        (pattern, parse_expr st))
  in
  let had_pipe = current_kind st = Token.TPipe in
  let first_column =
    if had_pipe then (
      let column = (current_pos st).column in
      advance st;
      column)
    else (current_pos st).column
  in
  let first = parse_arm first_column in
  let rec loop acc =
    match current_kind st with
    | Token.TPipe when pipe_belongs_here () ->
        let column = (current_pos st).column in
        advance st;
        loop (parse_arm column :: acc)
    | _ -> List.rev acc
  in
  Ast.Match (scrutinee, loop [ first ])

and parse_logical_or st =
  let rec loop lhs =
    match current_kind st with
    | Token.TOr ->
        advance st;
        let rhs = parse_logical_and st in
        loop
          (Ast.Match
             ( lhs,
               [
                 (Ast.PConstr ("True", []), Ast.Constr ("True", []));
                 (Ast.PConstr ("False", []), rhs);
               ] ))
    | _ -> lhs
  in
  loop (parse_logical_and st)

and parse_logical_and st =
  let rec loop lhs =
    match current_kind st with
    | Token.TAnd ->
        advance st;
        let rhs = parse_comparison st in
        loop
          (Ast.Match
             ( lhs,
               [
                 (Ast.PConstr ("True", []), rhs);
                 (Ast.PConstr ("False", []), Ast.Constr ("False", []));
               ] ))
    | _ -> lhs
  in
  loop (parse_comparison st)

and parse_comparison st =
  parse_infix st parse_additive
    [
      (Token.TEqEq, "eq");
      (Token.TNeq, "neq");
      (Token.TLt, "lt");
      (Token.TLe, "leq");
      (Token.TGt, "gt");
      (Token.TGe, "geq");
    ]

and parse_additive st =
  parse_infix st parse_multiplicative
    [ (Token.TPlus, "add"); (Token.TMinus, "sub") ]

and parse_multiplicative st =
  parse_infix st parse_postfix
    [
      (Token.TStar, "mul");
      (Token.TSlash, "div");
      (Token.TPercent, "mod");
    ]

and parse_infix st parse_operand operators =
  let rec loop lhs =
    match List.assoc_opt (current_kind st) operators with
    | Some primitive ->
        advance st;
        let rhs = parse_operand st in
        loop (Ast.Primitive (primitive, [ lhs; rhs ]))
    | None -> lhs
  in
  loop (parse_operand st)

and parse_postfix st =
  let rec loop callee =
    match current_kind st with
    | Token.TLParen -> loop (Ast.Apply (callee, parse_parenthesized_args st))
    | _ -> callee
  in
  loop (parse_atom st)

and parse_atom st =
  match current_kind st with
  | Token.TInt n ->
      advance st;
      Ast.Int n
  | Token.TString text ->
      advance st;
      Ast.String text
  | Token.TIdent _ ->
      let name = parse_qualified_ident st "expected name" in
      if is_constructor_name name then
        if matches_lparen (current_kind st) then
          Ast.Constr (name, parse_parenthesized_args st)
        else Ast.Constr (name, [])
      else Ast.Var name
  | Token.TSucc -> parse_succ_expr st
  | Token.TLParen ->
      advance st;
      let expr = parse_expr st in
      expect st matches_rparen "expected ')'";
      expr
  | _ -> Ravel_error.parse_error (current_pos st) "expected expression"

let starts_type_atom = function
  | Token.TIdent _ | Token.TLParen -> true
  | _ -> false

let rec parse_type st =
  let parse_ident_type_head () =
    match current_kind st with
    | Token.TIdent _ ->
        let name = parse_qualified_ident st "expected type" in
        if name = "Nat" || name = "String" then Ast.TyName (name, [])
        else if String.contains name '.' then Ast.TyName (name, [])
        else
          let base = base_name name in
          if starts_uppercase base then Ast.TyName (name, []) else Ast.TyVar name
    | _ -> Ravel_error.parse_error (current_pos st) "expected a type"
  in
  let parse_type_atom () =
    match current_kind st with
    | Token.TIdent _ -> parse_ident_type_head ()
    | Token.TLParen ->
        advance st;
        let inner = parse_type st in
        expect st matches_rparen "expected ')' after type";
        inner
    | _ -> Ravel_error.parse_error (current_pos st) "expected a type"
  in
  let parse_type_application () =
    match current_kind st with
    | Token.TIdent _ -> (
        match parse_ident_type_head () with
        | Ast.TyName (name, []) ->
            let rec arguments acc =
              if starts_type_atom (current_kind st) then
                arguments (parse_type_atom () :: acc)
              else List.rev acc
            in
            Ast.TyName (name, arguments [])
        | other -> other)
    | Token.TLParen -> parse_type_atom ()
    | _ -> Ravel_error.parse_error (current_pos st) "expected a type"
  in
  let domain =
    match current_kind st with
    | Token.TLParen ->
        advance st;
        if current_kind st = Token.TRParen then
          Ravel_error.parse_error (current_pos st) "expected a type";
        let first = parse_type st in
        let rec rest acc =
          match current_kind st with
          | Token.TComma ->
              advance st;
              rest (parse_type st :: acc)
          | _ -> List.rev acc
        in
        let args = rest [ first ] in
        expect st matches_rparen "expected ')' after type";
        (match args with
        | [ single ] -> `One single
        | many -> `Tuple many)
    | _ -> `One (parse_type_application ())
  in
  match current_kind st with
  | Token.TArrow ->
      advance st;
      let result = parse_type st in
      let args =
        match domain with `One single -> [ single ] | `Tuple many -> many
      in
      Ast.TyArrow (args, result)
  | _ -> (
      match domain with
      | `One single -> single
      | `Tuple _ ->
          Ravel_error.parse_error (current_pos st)
            "expected '->' after parenthesized function argument types")

let parse_constructor_decl st type_params =
  let ctor_name = expect_constructor_name st "constructor name" in
  let ctor_fields =
    if matches_lparen (current_kind st) then (
      advance st;
      let fields =
        match current_kind st with
        | Token.TRParen -> []
        | _ ->
            let rec loop acc =
              let field = parse_type st in
              match current_kind st with
              | Token.TComma ->
                  advance st;
                  loop (field :: acc)
              | Token.TRParen -> List.rev (field :: acc)
              | _ ->
                  Ravel_error.parse_error (current_pos st)
                    "expected ',' or ')' in constructor field list"
            in
            loop []
      in
      expect st matches_rparen "expected ')' after constructor fields";
      Some fields)
    else if type_params = [] then None
    else Some []
  in
  { Ast.ctor_name; ctor_fields }

let parse_type_definition st =
  expect st (function Token.TData -> true | _ -> false) "expected 'data'";
  let type_name = expect_constructor_name st "type name" in
  let rec parse_params acc =
    match current_kind st with
    | Token.TIdent name when not (starts_uppercase name) ->
        advance st;
        parse_params (name :: acc)
    | _ -> List.rev acc
  in
  let type_params = parse_params [] in
  expect st matches_equal "expected '=' after type name";
  let first = parse_constructor_decl st type_params in
  let rec parse_constructors acc =
    match current_kind st with
    | Token.TPipe ->
        advance st;
        let constructor = parse_constructor_decl st type_params in
        parse_constructors (constructor :: acc)
    | _ -> List.rev acc
  in
  {
    Ast.type_name;
    type_params;
    constructors = parse_constructors [ first ];
  }

let rec parse_definition st =
  let pos = current_pos st in
  expect st (function Token.TDef -> true | _ -> false) "expected 'def'";
  let name = expect_member_ident st "expected function name after 'def'" in
  expect st matches_lparen "expected '(' after function name";
  let patterns =
    match current_kind st with
    | Token.TRParen ->
        Ravel_error.parse_error (current_pos st)
          "function definitions must have at least one pattern"
    | _ -> parse_nonempty_patterns st
  in
  expect st matches_rparen "expected ')' after function patterns";
  expect st matches_equal "expected '=' after function head";
  let body = parse_expr st in
  { Ast.name; patterns; body; pos }

and parse_nonempty_patterns st =
  let rec loop acc =
    let pattern = parse_pattern st in
    match current_kind st with
    | Token.TComma ->
        advance st;
        loop (pattern :: acc)
    | Token.TRParen -> List.rev (pattern :: acc)
    | _ ->
        Ravel_error.parse_error (current_pos st)
          "expected ',' or ')' in function pattern list"
  in
  loop []

let parse_import st =
  expect st (function Token.TImport -> true | _ -> false) "expected 'import'";
  parse_qualified_ident st "expected module name after 'import'"

let parse_source source =
  let tokens = Lexer.tokenize source |> Array.of_list in
  let st = { tokens; index = 0; match_boundary = None } in
  let rec parse_imports acc =
    match current_kind st with
    | Token.TImport ->
        let name = parse_import st in
        parse_imports (name :: acc)
    | _ -> List.rev acc
  in
  let imports = parse_imports [] in
  let rec parse_type_defs acc =
    match current_kind st with
    | Token.TData ->
        let def = parse_type_definition st in
        parse_type_defs (def :: acc)
    | _ -> List.rev acc
  in
  let type_definitions = parse_type_defs [] in
  let rec parse_defs acc =
    match current_kind st with
    | Token.TDef ->
        let def = parse_definition st in
        parse_defs (def :: acc)
    | _ -> List.rev acc
  in
  let definitions = parse_defs [] in
  let main_pos = current_pos st in
  let main =
    match current_kind st with
    | Token.TEOF | Token.TPipe -> None
    | _ -> Some (parse_expr st)
  in
  (match (current_kind st, main) with
  | Token.TEOF, _ -> ()
  | _, Some _ ->
      Ravel_error.parse_error (current_pos st) "unexpected trailing input"
  | _, None -> ());
  { imports; type_definitions; definitions; main; main_pos }

let parse_module source = parse_source source

let parse source =
  let parsed = parse_source source in
  match parsed.main with
  | Some main ->
      {
        Ast.imports = parsed.imports;
        type_definitions = parsed.type_definitions;
        definitions = parsed.definitions;
        main;
        main_pos = parsed.main_pos;
      }
  | None ->
      Ravel_error.parse_error parsed.main_pos "expected expression"

(* Type_checker.ml -- a Hindley-Milner style static type checker for Ravel,
   run on the parsed [Ast.program] *before* closure conversion and
   interaction-net compilation.

   The checker reuses [Compiler]'s constructor arity and family discovery so it
   cannot disagree with the backend, while parametric ADTs get proper
   polymorphic constructor schemes. Legacy [data T = C] declarations without
   field types keep their shared, monomorphic field variables. *)

open Types

module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

type constructor_info = { ctor_scheme : scheme }
type env = scheme StringMap.t

let type_error_at pos fmt =
  Printf.ksprintf
    (fun msg ->
      Ravel_error.compile_error
        (Printf.sprintf "type error at %s: %s"
           (Ravel_error.string_of_position pos) msg))
    fmt

let at_pos pos f = try f () with Type_error msg -> type_error_at pos "%s" msg

(* ---- Constructor table ------------------------------------------------ *)

let build_constructor_table ~allow_undeclared_constructors
    (program : Ast.program) : (string, constructor_info) Hashtbl.t =
  let constructors = Compiler.collect_program_constructors program in
  let families =
    Compiler.build_constructor_families program.Ast.type_definitions
  in
  let type_decls =
    List.fold_left
      (fun map (def : Ast.type_definition) -> StringMap.add def.type_name def map)
      StringMap.empty program.Ast.type_definitions
  in
  let rec convert_type def_name params_map = function
    | Ast.TyVar name -> (
        match StringMap.find_opt name params_map with
        | Some ty -> ty
        | None ->
            type_error "unknown type parameter '%s' in data type '%s'" name
              def_name)
    | Ast.TyArrow (args, result) ->
        TArrow
          ( List.map (convert_type def_name params_map) args,
            convert_type def_name params_map result )
    | Ast.TyName ("Nat", []) -> TNat
    | Ast.TyName ("String", []) -> TString
    | Ast.TyName ("Bool", []) -> TAdt ("Bool", [])
    | Ast.TyName ("Nat", _) ->
        type_error "type 'Nat' expects 0 type arguments"
    | Ast.TyName ("String", _) ->
        type_error "type 'String' expects 0 type arguments"
    | Ast.TyName ("Bool", _) ->
        type_error "type 'Bool' expects 0 type arguments"
    | Ast.TyName (name, args) -> (
        match StringMap.find_opt name type_decls with
        | None -> type_error "unknown type '%s' in data type '%s'" name def_name
        | Some decl ->
            let expected = List.length decl.Ast.type_params in
            let actual = List.length args in
            if expected <> actual then
              type_error
                "type '%s' expects %d type argument(s) but got %d" name expected
                actual;
            TAdt (name, List.map (convert_type def_name params_map) args))
  in
  let constructor_scheme name arity =
    match name with
    | "Z" -> Forall ([], TArrow ([], TNat))
    | "S" -> Forall ([], TArrow ([ TNat ], TNat))
    | "True" | "False" -> Forall ([], TArrow ([], TAdt ("Bool", [])))
    | _ -> (
        match Compiler.ConstructorMap.find_opt name families with
        | None ->
            if not allow_undeclared_constructors then
              type_error
                "undeclared constructor '%s' (declare it in a 'data' block, or run with --allow-undeclared-constructors)"
                name;
            let fields = List.init arity (fun _ -> new_var ()) in
            Forall ([], TArrow (fields, TDyn))
        | Some family ->
            let decl = StringMap.find family.Compiler.family_name type_decls in
            let constructor_decl =
              List.find
                (fun (c : Ast.constructor_decl) -> c.ctor_name = name)
                decl.Ast.constructors
            in
            match constructor_decl.ctor_fields with
            | None ->
                let fields = List.init arity (fun _ -> new_var ()) in
                Forall ([], TArrow (fields, TAdt (family.family_name, [])))
            | Some fields ->
                let params_map, param_tys =
                  List.fold_left
                    (fun (map, tys) param ->
                      if StringMap.mem param map then
                        type_error "type parameter '%s' is duplicated" param;
                      let ty = new_var () in
                      (StringMap.add param ty map, tys @ [ ty ]))
                    (StringMap.empty, []) decl.type_params
                in
                let field_tys =
                  List.map (convert_type decl.type_name params_map) fields
                in
                let result = TAdt (decl.type_name, param_tys) in
                let quantified =
                  IntSet.elements (free_vars (TArrow (field_tys, result)))
                in
                Forall (quantified, TArrow (field_tys, result)))
  in
  let table = Hashtbl.create 32 in
  Compiler.ConstructorMap.iter
    (fun name arity ->
      Hashtbl.replace table name { ctor_scheme = constructor_scheme name arity })
    constructors;
  table

let lookup_constructor ctors name =
  match Hashtbl.find_opt ctors name with
  | None -> type_error "unknown constructor '%s'" name
  | Some { ctor_scheme } -> (
      match instantiate ctor_scheme with
      | TArrow (fields, result) -> (fields, result)
      | _ -> assert false)

let check_arity what name expected actual =
  if expected <> actual then
    type_error "%s '%s' expects %d argument(s) but got %d" what name expected
      actual

(* ---- Environments ------------------------------------------------------ *)

let env_free_vars (env : env) =
  StringMap.fold
    (fun _ (Forall (bound, ty)) acc ->
      IntSet.union acc (IntSet.diff (free_vars ty) (IntSet.of_list bound)))
    env IntSet.empty

let bind_mono name ty env = StringMap.add name (Forall ([], ty)) env

(* ---- Pattern typing ----------------------------------------------------- *)

let rec infer_pattern ctors (pattern : Ast.pattern) : ty * (string * ty) list =
  match pattern with
  | Ast.PZero -> (TNat, [])
  | Ast.PSucc name -> (TNat, [ (name, TNat) ])
  | Ast.PVar name ->
      let v = new_var () in
      (v, [ (name, v) ])
  | Ast.PWildcard -> (new_var (), [])
  | Ast.PConstr ("succ", [ inner ]) ->
      let inner_ty, binds = infer_pattern ctors inner in
      unify inner_ty TNat;
      (TNat, binds)
  | Ast.PConstr (name, args) ->
      let fields, result = lookup_constructor ctors name in
      check_arity "constructor" name (List.length fields) (List.length args);
      let binds =
        List.fold_left2
          (fun acc arg field_ty ->
            let arg_ty, sub_binds = infer_pattern ctors arg in
            (try unify arg_ty field_ty
             with Type_error msg -> type_error "in pattern '%s': %s" name msg);
            acc @ sub_binds)
          [] args fields
      in
      (result, binds)

(* ---- Expression typing --------------------------------------------------- *)

let ordinal index =
  match index with
  | 1 -> "first"
  | 2 -> "second"
  | 3 -> "third"
  | n -> Printf.sprintf "argument %d" n

let rec infer_expr ctors (env : env) (expr : Ast.expr) : ty =
  match expr with
  | Ast.Int _ -> TNat
  | Ast.String _ -> TString
  | Ast.Var name -> (
      match StringMap.find_opt name env with
      | Some scheme -> instantiate scheme
      | None -> (
          match Primitives.of_name name with
          | Some prim -> instantiate (Primitives.scheme prim)
          | None -> type_error "undefined variable '%s'" name))
  | Ast.Succ inner ->
      let t = infer_expr ctors env inner in
      (try unify t TNat with Type_error msg -> type_error "in succ(...): %s" msg);
      TNat
  | Ast.Constr (name, args) ->
      let fields, result = lookup_constructor ctors name in
      check_arity "constructor" name (List.length fields) (List.length args);
      List.iter2
        (fun arg field_ty ->
          let arg_ty = infer_expr ctors env arg in
          try unify arg_ty field_ty
          with Type_error msg -> type_error "in constructor '%s': %s" name msg)
        args fields;
      result
  | Ast.Primitive (name, args) -> infer_primitive ctors env name args
  | Ast.Let (name, value, body) ->
      let value_ty = infer_expr ctors env value in
      let scheme = generalize (env_free_vars env) value_ty in
      infer_expr ctors (StringMap.add name scheme env) body
  | Ast.Dup (value, left, right, body) ->
      let value_ty = infer_expr ctors env value in
      let env = env |> bind_mono left value_ty |> bind_mono right value_ty in
      infer_expr ctors env body
  | Ast.Drop (value, body) ->
      ignore (infer_expr ctors env value);
      infer_expr ctors env body
  | Ast.Lambda (params, body) ->
      let param_tys = List.map (fun _ -> new_var ()) params in
      let env' = List.fold_left2 (fun e p t -> bind_mono p t e) env params param_tys in
      let ret_ty = infer_expr ctors env' body in
      TArrow (param_tys, ret_ty)
  | Ast.Closure _ ->
      invalid_arg
        "Type_checker.infer_expr: unexpected Closure node (type-check before closure \
         conversion)"
  | Ast.Match _ ->
      invalid_arg
        "Type_checker.infer_expr: unexpected Match node (desugar before type-checking)"
  | Ast.Apply (Ast.Var name, args) when not (StringMap.mem name env) -> (
      match Primitives.of_name name with
      | Some _ -> infer_primitive ctors env name args
      | None -> type_error "undefined function '%s'" name)
  | Ast.Apply (callee, args) ->
      let callee_ty = infer_expr ctors env callee in
      let arg_tys = List.map (infer_expr ctors env) args in
      let ret_ty = new_var () in
      (try unify callee_ty (TArrow (arg_tys, ret_ty))
       with Type_error msg -> type_error "in function application: %s" msg);
      ret_ty

and infer_primitive ctors env name args =
  let prim =
    match Primitives.of_name name with
    | Some prim -> prim
    | None -> type_error "unknown primitive '%s'" name
  in
  let expected_count = Primitives.arity prim in
  let actual_count = List.length args in
  if expected_count <> actual_count then
    type_error "'%s' expects exactly %d argument(s), got %d" name
      expected_count actual_count;
  if Primitives.is_overloaded_comparison prim then (
    let lhs_i, rhs_i =
      match args with
      | [ lhs; rhs ] -> (lhs, rhs)
      | _ -> assert false
    in
    let lhs_ty = infer_expr ctors env lhs_i in
    let rhs_ty = infer_expr ctors env rhs_i in
    (try unify lhs_ty rhs_ty
     with Type_error msg ->
       type_error "'%s' arguments: %s" name msg);
    (match prune lhs_ty with
    | TNat | TString | TDyn -> ()
    | TVar _ ->
        (* Unconstrained comparisons default to Nat, matching the historic
           monomorphic signature while still accepting Strings. *)
        (try unify lhs_ty TNat with Type_error msg -> type_error "'%s': %s" name msg)
    | TAdt (ty_name, _) ->
        type_error
          "'%s' expects Nat or String arguments, got %s" name ty_name
    | _ ->
        type_error "'%s' expects Nat or String arguments, got %s" name
          (Types.to_string lhs_ty));
    Primitives.result_type prim)
  else
    let expected_args = Primitives.arg_types prim in
    List.iteri
      (fun index (arg, expected_ty) ->
        let actual_ty = infer_expr ctors env arg in
        try unify actual_ty expected_ty
        with Type_error msg ->
          type_error "'%s' %s argument: %s" name (ordinal (index + 1)) msg)
      (List.combine args expected_args);
    Primitives.result_type prim

(* ---- Top-level mutually-recursive function groups ------------------------ *)

type group_entry = { fn_name : string; fn_ty : ty; clauses : Ast.definition list }

let build_groups (definitions : Ast.definition list) : group_entry list =
  let table : (string, Ast.definition list ref) Hashtbl.t = Hashtbl.create 16 in
  let order = ref [] in
  List.iter
    (fun (def : Ast.definition) ->
      match Hashtbl.find_opt table def.name with
      | Some clauses -> clauses := def :: !clauses
      | None ->
          Hashtbl.add table def.name (ref [ def ]);
          order := def.name :: !order)
    definitions;
  List.rev_map
    (fun name ->
      let clauses = List.rev !(Hashtbl.find table name) in
      let arity = List.length (List.hd clauses).Ast.patterns in
      List.iter
        (fun (d : Ast.definition) ->
          if List.length d.patterns <> arity then
            type_error_at d.Ast.pos
              "%s is defined with inconsistent arities (%d vs %d)"
              (Compiler.function_subject name) arity (List.length d.patterns))
        clauses;
      {
        fn_name = name;
        fn_ty = TArrow (List.init arity (fun _ -> new_var ()), new_var ());
        clauses;
      })
    !order

let check_clause ctors env0 (group : group_entry) (clause : Ast.definition) =
  match group.fn_ty with
  | TArrow (param_tys, ret_ty) ->
      let pattern_infos = List.map (infer_pattern ctors) clause.patterns in
      List.iteri
        (fun i declared ->
          let pt, _ = List.nth pattern_infos i in
          try unify pt declared
          with Type_error msg ->
            type_error "%s, argument %d: %s" (Compiler.function_subject group.fn_name)
              (i + 1) msg)
        param_tys;
      let bound_in_clause = ref StringSet.empty in
      let env =
        List.fold_left
          (fun env (_, binds) ->
            List.fold_left
              (fun env (name, ty) ->
                if StringSet.mem name !bound_in_clause then
                  type_error "in %s: parameter '%s' is bound more than once"
                    (Compiler.function_subject group.fn_name) name
                else (
                  bound_in_clause := StringSet.add name !bound_in_clause;
                  bind_mono name ty env))
              env binds)
          env0 pattern_infos
      in
      let body_ty = infer_expr ctors env clause.body in
      (try unify body_ty ret_ty
       with Type_error msg ->
         type_error "%s: %s" (Compiler.function_subject group.fn_name) msg)
  | _ -> assert false

(* ---- Call-graph SCCs (dependency-ordered generalization) --------------- *)

let rec expr_refs names (expr : Ast.expr) acc =
  match expr with
  | Ast.Int _ | Ast.String _ -> acc
  | Ast.Var name -> if StringSet.mem name names then StringSet.add name acc else acc
  | Ast.Succ inner -> expr_refs names inner acc
  | Ast.Constr (_, args) | Ast.Primitive (_, args) ->
      List.fold_left (fun a e -> expr_refs names e a) acc args
  | Ast.Let (_, value, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Dup (value, _, _, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Drop (value, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Lambda (_, body) -> expr_refs names body acc
  | Ast.Closure (_, _params, _captures, body) -> expr_refs names body acc
  | Ast.Apply (callee, args) ->
      let acc = expr_refs names callee acc in
      List.fold_left (fun a e -> expr_refs names e a) acc args
  | Ast.Match (scrutinee, arms) ->
      let acc = expr_refs names scrutinee acc in
      List.fold_left (fun a (_, body) -> expr_refs names body a) acc arms

let group_refs names (g : group_entry) =
  List.fold_left
    (fun acc (cl : Ast.definition) -> expr_refs names cl.Ast.body acc)
    StringSet.empty g.clauses

let sccs (groups : group_entry list) =
  let names = List.fold_left (fun s g -> StringSet.add g.fn_name s) StringSet.empty groups in
  let index = Hashtbl.create 16 in
  let lowlink = Hashtbl.create 16 in
  let on_stack = Hashtbl.create 16 in
  let stack = ref [] in
  let next = ref 0 in
  let result = ref [] in
  let rec strongconnect name =
    Hashtbl.replace index name !next;
    Hashtbl.replace lowlink name !next;
    incr next;
    stack := name :: !stack;
    Hashtbl.replace on_stack name true;
    let g = List.find (fun g -> g.fn_name = name) groups in
    StringSet.iter
      (fun dep ->
        if not (Hashtbl.mem index dep) then (
          strongconnect dep;
          Hashtbl.replace lowlink name
            (min (Hashtbl.find lowlink name) (Hashtbl.find lowlink dep)))
        else if Hashtbl.find_opt on_stack dep = Some true then
          Hashtbl.replace lowlink name
            (min (Hashtbl.find lowlink name) (Hashtbl.find index dep)))
      (group_refs names g);
    if Hashtbl.find lowlink name = Hashtbl.find index name then (
      let rec pop acc =
        match !stack with
        | [] -> acc
        | w :: rest ->
            stack := rest;
            Hashtbl.replace on_stack w false;
            let acc = w :: acc in
            if w = name then acc else pop acc
      in
      result := pop [] :: !result)
  in
  List.iter (fun g -> if not (Hashtbl.mem index g.fn_name) then strongconnect g.fn_name) groups;
  List.rev !result

(* ---- Top-level entry point ------------------------------------------------ *)

let check ?(allow_undeclared_constructors = false) (program : Ast.program) :
    (string * string) list =
  try
    let program = Desugar.desugar_program program in
    let ctors =
      build_constructor_table ~allow_undeclared_constructors program
    in
    let groups = build_groups program.Ast.definitions in
    let group_by_name =
      List.fold_left (fun m g -> StringMap.add g.fn_name g m) StringMap.empty groups
    in
    let field_vars () =
      Hashtbl.fold
        (fun _ { ctor_scheme = Forall (bound, ty) } acc ->
          match ty with
          | TArrow (_, TDyn) -> acc
          | _ ->
              let free = IntSet.diff (free_vars ty) (IntSet.of_list bound) in
              IntSet.union acc free)
        ctors IntSet.empty
    in
    let components = sccs groups in
    let env_final, _ =
      List.fold_left
        (fun (env, pending) comp_names ->
          let comp = List.map (fun n -> StringMap.find n group_by_name) comp_names in
          let comp_set =
            List.fold_left (fun s g -> StringSet.add g.fn_name s) StringSet.empty comp
          in
          let env_check =
            List.fold_left
              (fun e g -> if StringMap.mem g.fn_name e then e else bind_mono g.fn_name g.fn_ty e)
              env groups
          in
          List.iter
            (fun (g : group_entry) ->
              List.iter
                (fun (clause : Ast.definition) ->
                  at_pos clause.Ast.pos (fun () -> check_clause ctors env_check g clause))
                g.clauses)
            comp;
          let pending =
            List.filter (fun g -> not (StringSet.mem g.fn_name comp_set)) pending
          in
          let comp_ambient =
            List.fold_left
              (fun acc g -> IntSet.union acc (free_vars g.fn_ty))
              (IntSet.union (field_vars ()) (env_free_vars env))
              pending
          in
          let env =
            List.fold_left
              (fun env g ->
                StringMap.add g.fn_name (generalize comp_ambient g.fn_ty) env)
              env comp
          in
          (env, pending))
        (StringMap.empty, groups) components
    in
    let signatures =
      groups
      |> List.filter_map (fun (g : group_entry) ->
             if Desugar.is_internal_name g.fn_name then None
             else Some (g.fn_name, scheme_to_string (StringMap.find g.fn_name env_final)))
    in
    at_pos program.Ast.main_pos (fun () ->
        ignore (infer_expr ctors env_final program.Ast.main));
    Compiler.check_exhaustiveness program;
    signatures
  with Type_error msg -> Ravel_error.compile_error ("type error: " ^ msg)

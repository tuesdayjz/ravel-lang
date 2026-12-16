(* Type_checker.ml -- a Hindley-Milner style static type checker for Ravel,
   run on the parsed [Ast.program] *before* closure conversion and
   interaction-net compilation.

   Design summary (see TYPE_SYSTEM.md for the full write-up):

   - Every top-level [def] gets an inferred, possibly-polymorphic type.
     Mutually recursive functions (in either direction, regardless of
     declaration order -- Ravel's interaction-net backend does not care
     about definition order, see [Compiler.build_context]) are typed as one
     group: each function is first given a fresh monomorphic placeholder
     type, every clause of every function in the group is checked against
     those placeholders, and only once the whole group is consistent are
     the placeholders generalized into polymorphic schemes. This is the
     standard treatment of a `let rec f = ... and g = ... in ...` binding
     group (see e.g. Cardelli, "Basic Polymorphic Typechecking", 1987).

   - Constructor arity and family membership are taken directly from
     [Compiler.collect_program_constructors] / [Compiler.build_constructor_families],
     so the type checker can never disagree with what the backend will
     ultimately accept. Each constructor gets globally-shared, unified
     field types (mirroring how the compiler already requires *arity* to be
     globally consistent -- this just extends that same discipline to
     field types). Constructors that belong to a declared [data] family
     get a proper nominal [Types.TAdt] result type; constructors that don't
     appear in any [data] block get [Types.TDyn], matching the compiler's
     own existing leniency toward undeclared constructors.

   - There is no hard *linear usage* requirement (using a variable zero,
     one, or many times is never a type error): the compiler already
     handles this automatically by inserting [Era]/wires/[Dup] trees based
     on a use count (see [Compiler.distribute_port]), so nothing here needs
     to reject reuse. Explicit `dup`/`drop` remain purely a low-level
     sharing/erasure control, not a checked resource discipline. *)

open Types

module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

type constructor_info = { ctor_fields : ty list; ctor_result : ty }

(* ---- Positioned diagnostics ------------------------------------------- *)
(* [Type_error] itself carries no source position (the engine below is
   deliberately AST-agnostic). The entry point below re-raises every
   [Type_error] as a compile error tagged with the position of the
   definition (or top-level expression) being checked, which is the
   granularity [Ast] records today. *)

let type_error_at pos fmt =
  Printf.ksprintf
    (fun msg ->
      Ravel_error.compile_error
        (Printf.sprintf "type error at %s: %s"
           (Ravel_error.string_of_position pos) msg))
    fmt

(* Runs [f], attaching [pos] to any [Type_error] escaping from it. Errors that
   are already compile errors (e.g. raised by the compiler helpers reused
   here) pass through untouched. *)
let at_pos pos f = try f () with Type_error msg -> type_error_at pos "%s" msg

(* ---- Phase 0: constructor arities and families ------------------------ *)

let build_constructor_table ~allow_undeclared_constructors (program : Ast.program)
    : (string, constructor_info) Hashtbl.t =
  let constructors = Compiler.collect_program_constructors program in
  let families = Compiler.build_constructor_families program.Ast.type_definitions in
  let table = Hashtbl.create 32 in
  Compiler.ConstructorMap.iter
    (fun name arity ->
      match name with
      | "Z" -> Hashtbl.replace table name { ctor_fields = []; ctor_result = TNat }
      | "S" -> Hashtbl.replace table name { ctor_fields = [ TNat ]; ctor_result = TNat }
      | _ -> (
          match Compiler.ConstructorMap.find_opt name families with
          | Some family ->
              let result = TAdt family.Compiler.family_name in
              let fields = List.init arity (fun _ -> new_var ()) in
              Hashtbl.replace table name { ctor_fields = fields; ctor_result = result }
          | None ->
              if not allow_undeclared_constructors then
                type_error
                  "undeclared constructor '%s' (declare it in a 'data' block, or run with --allow-undeclared-constructors)"
                  name;
              let fields = List.init arity (fun _ -> new_var ()) in
              Hashtbl.replace table name { ctor_fields = fields; ctor_result = TDyn }))
    constructors;
  table

let lookup_constructor ctors name =
  match Hashtbl.find_opt ctors name with
  | Some info -> info
  | None -> type_error "unknown constructor '%s'" name

let check_arity what name expected actual =
  if expected <> actual then
    type_error "%s '%s' expects %d argument(s) but got %d" what name expected actual

(* ---- Environments ------------------------------------------------------ *)
(* A single unified environment maps every in-scope name -- lambda
   parameters, `let`/`dup` binders, and top-level functions alike -- to a
   type scheme, so that lexical shadowing (e.g. a `let` re-binding a
   lambda parameter) behaves correctly regardless of which kind of binder
   introduced the name. Monomorphic bindings are simply schemes with no
   quantified variables. *)

type env = scheme StringMap.t

let env_free_vars (env : env) =
  StringMap.fold
    (fun _ (Forall (bound, ty)) acc ->
      IntSet.union acc (IntSet.diff (free_vars ty) (IntSet.of_list bound)))
    env IntSet.empty

let bind_mono name ty env = StringMap.add name (Forall ([], ty)) env

(* ---- Pattern typing ----------------------------------------------------- *)
(* Returns the type the pattern matches against, plus the list of
   variables it binds (name, type). *)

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
      let info = lookup_constructor ctors name in
      check_arity "constructor" name (List.length info.ctor_fields) (List.length args);
      let binds =
        List.fold_left2
          (fun acc arg field_ty ->
            let arg_ty, sub_binds = infer_pattern ctors arg in
            (try unify arg_ty field_ty
             with Type_error msg -> type_error "in pattern '%s': %s" name msg);
            acc @ sub_binds)
          [] args info.ctor_fields
      in
      (info.ctor_result, binds)

(* ---- Expression typing --------------------------------------------------- *)

let rec infer_expr ctors (env : env) (expr : Ast.expr) : ty =
  match expr with
  | Ast.Int _ -> TNat
  | Ast.Var name -> (
      match StringMap.find_opt name env with
      | Some scheme -> instantiate scheme
      | None -> type_error "undefined variable '%s'" name)
  | Ast.Succ inner ->
      let t = infer_expr ctors env inner in
      (try unify t TNat with Type_error msg -> type_error "in succ(...): %s" msg);
      TNat
  | Ast.Constr (name, args) ->
      let info = lookup_constructor ctors name in
      check_arity "constructor" name (List.length info.ctor_fields) (List.length args);
      List.iter2
        (fun arg field_ty ->
          let arg_ty = infer_expr ctors env arg in
          try unify arg_ty field_ty
          with Type_error msg -> type_error "in constructor '%s': %s" name msg)
        args info.ctor_fields;
      info.ctor_result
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
  | Ast.Apply (Ast.Var "add", args) when not (StringMap.mem "add" env) -> (
      match args with
      | [ lhs; rhs ] ->
          let unify_arg which e =
            let t = infer_expr ctors env e in
            try unify t TNat
            with Type_error msg -> type_error "'add' %s argument: %s" which msg
          in
          unify_arg "first" lhs;
          unify_arg "second" rhs;
          TNat
      | _ -> type_error "'add' expects exactly 2 arguments")
  | Ast.Apply (Ast.Var name, _) when not (StringMap.mem name env) ->
      type_error "undefined function '%s'" name
  | Ast.Apply (callee, args) ->
      let callee_ty = infer_expr ctors env callee in
      let arg_tys = List.map (infer_expr ctors env) args in
      let ret_ty = new_var () in
      (try unify callee_ty (TArrow (arg_tys, ret_ty))
       with Type_error msg -> type_error "in function application: %s" msg);
      ret_ty

(* ---- Top-level mutually-recursive function group -------------------------- *)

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
              "function '%s' is defined with inconsistent arities (%d vs %d)" name
              arity (List.length d.patterns))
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
            type_error "function '%s', argument %d: %s" group.fn_name (i + 1) msg)
        param_tys;
      let env =
        List.fold_left
          (fun env (_, binds) ->
            List.fold_left
              (fun env (name, ty) ->
                if StringMap.mem name env && not (StringMap.mem name env0) then
                  type_error "in function '%s': parameter '%s' is bound more than once"
                    group.fn_name name
                else bind_mono name ty env)
              env binds)
          env0 pattern_infos
      in
      let body_ty = infer_expr ctors env clause.body in
      (try unify body_ty ret_ty
       with Type_error msg -> type_error "function '%s': %s" group.fn_name msg)
  | _ -> assert false

(* ---- Call-graph SCCs (dependency-ordered generalization) --------------- *)

let rec expr_refs names (expr : Ast.expr) acc =
  match expr with
  | Ast.Int _ -> acc
  | Ast.Var name -> if StringSet.mem name names then StringSet.add name acc else acc
  | Ast.Succ inner -> expr_refs names inner acc
  | Ast.Constr (_, args) -> List.fold_left (fun a e -> expr_refs names e a) acc args
  | Ast.Let (_, value, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Dup (value, _, _, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Drop (value, body) -> expr_refs names body (expr_refs names value acc)
  | Ast.Lambda (_, body) -> expr_refs names body acc
  | Ast.Closure (_, _params, _captures, body) ->
      expr_refs names body acc
  | Ast.Apply (callee, args) ->
      let acc = expr_refs names callee acc in
      List.fold_left (fun a e -> expr_refs names e a) acc args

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

(** Type-checks [program]. Raises [Ravel_error.Compile_error] (for
    consistency with the rest of the compiler's error surface) if the
    program does not type-check. On success, returns the inferred,
    generalized type of every top-level function, in declaration order --
    handy for tooling (see `ravel --dump-types`). *)
let check ?(allow_undeclared_constructors = false) (program : Ast.program) :
    (string * string) list =
  try
    let ctors = build_constructor_table ~allow_undeclared_constructors program in
    let groups = build_groups program.Ast.definitions in
    let group_by_name =
      List.fold_left (fun m g -> StringMap.add g.fn_name g m) StringMap.empty groups
    in
    (* Generalize by call-graph SCC in dependency order (callees before
       callers). Each SCC is checked with previous SCCs already generalized and
       the current/pending SCCs still monomorphic, then generalized. This makes
       independent functions polymorphic relative to each other while keeping
       mutual recursion monomorphic within an SCC.

       Field types of declared constructors are shared globally (see
       [build_constructor_table]). Their current free-variable representatives
       must not be generalized, or a value can be smuggled through a
       constructor at one type and observed at another. Recompute after each
       SCC check because unification may link a field var to a fresh var. *)
    let field_vars () =
      Hashtbl.fold
        (fun _ info acc ->
          if info.ctor_result = TDyn then acc
          else
            List.fold_left (fun a t -> IntSet.union a (free_vars t)) acc
              info.ctor_fields)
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
          (* Keep mutual-recursion SCC members monomorphic relative to each
             other by treating vars that appear in other SCC members as
             ambient for a given member. Single-function SCCs (including
             self-recursive ones) still generalize normally. *)
          let comp_ambient =
            List.fold_left
              (fun acc g -> IntSet.union acc (free_vars g.fn_ty))
              (IntSet.union (field_vars ()) (env_free_vars env))
              pending
          in
          let env =
            List.fold_left
              (fun env g ->
                let ambient =
                  List.fold_left
                    (fun acc other ->
                      if other.fn_name = g.fn_name then acc
                      else IntSet.union acc (free_vars other.fn_ty))
                    comp_ambient comp
                in
                StringMap.add g.fn_name (generalize ambient g.fn_ty) env)
              env comp
          in
          (env, pending))
        (StringMap.empty, groups) components
    in
    let signatures =
      List.map
        (fun (g : group_entry) ->
          (g.fn_name, scheme_to_string (StringMap.find g.fn_name env_final)))
        groups
    in
    at_pos program.Ast.main_pos (fun () ->
        ignore (infer_expr ctors env_final program.Ast.main));
    (* Exhaustiveness is a compile-time error in the backend but it should also
       be caught by [--check]; reuse the compiler's decision-tree check. *)
    Compiler.check_exhaustiveness program;
    signatures
  with Type_error msg -> Ravel_error.compile_error ("type error: " ^ msg)

(* Desugars surface [match] expressions into calls to generated top-level
   helper functions. This reuses the existing top-level clause compilation,
   SCC type inference and exhaustiveness checking instead of growing a second
   pattern-matching compiler. Generated definitions use names prefixed with
   [$], which the lexer cannot produce. *)

module StringSet = Set.Make (String)
module StringMap = Map.Make (String)

let internal_prefix = "$match_"
let is_internal_name name =
  String.length name > 0 && name.[0] = '$'

let rec free_vars bound = function
  | Ast.Int _ | Ast.String _ -> StringSet.empty
  | Ast.Var name ->
      if StringSet.mem name bound then StringSet.empty
      else StringSet.singleton name
  | Ast.Succ expr -> free_vars bound expr
  | Ast.Constr (_, args) | Ast.Primitive (_, args) ->
      List.fold_left
        (fun acc arg -> StringSet.union acc (free_vars bound arg))
        StringSet.empty args
  | Ast.Let (name, value, body) ->
      StringSet.union (free_vars bound value)
        (free_vars (StringSet.add name bound) body)
  | Ast.Dup (value, left, right, body) ->
      StringSet.union (free_vars bound value)
        (free_vars (bound |> StringSet.add left |> StringSet.add right) body)
  | Ast.Drop (value, body) ->
      StringSet.union (free_vars bound value) (free_vars bound body)
  | Ast.Lambda (params, body) ->
      let bound =
        List.fold_left (fun set p -> StringSet.add p set) bound params
      in
      free_vars bound body
  | Ast.Closure (_, params, captures, _body) ->
      List.fold_left
        (fun acc name -> StringSet.add name acc)
        StringSet.empty (params @ captures)
  | Ast.Apply (callee, args) ->
      List.fold_left
        (fun acc arg -> StringSet.union acc (free_vars bound arg))
        (free_vars bound callee) args
  | Ast.Match (scrutinee, arms) ->
      List.fold_left
        (fun acc (pattern, body) ->
          let bound =
            List.fold_left
              (fun set p -> StringSet.add p set)
              bound (Ast.pattern_names pattern)
          in
          StringSet.union acc (free_vars bound body))
        (free_vars bound scrutinee) arms

let remove_names names map =
  List.fold_left (fun map name -> StringMap.remove name map) map names

let rec subst map expr =
  match expr with
  | Ast.Int _ | Ast.String _ -> expr
  | Ast.Var name -> (
      match StringMap.find_opt name map with
      | Some replacement -> replacement
      | None -> expr)
  | Ast.Succ inner -> Ast.Succ (subst map inner)
  | Ast.Constr (name, args) ->
      Ast.Constr (name, List.map (subst map) args)
  | Ast.Primitive (name, args) ->
      Ast.Primitive (name, List.map (subst map) args)
  | Ast.Let (name, value, body) ->
      Ast.Let (name, subst map value, subst (StringMap.remove name map) body)
  | Ast.Dup (value, left, right, body) ->
      Ast.Dup
        ( subst map value,
          left,
          right,
          subst (remove_names [ left; right ] map) body )
  | Ast.Drop (value, body) ->
      Ast.Drop (subst map value, subst map body)
  | Ast.Lambda (params, body) ->
      Ast.Lambda (params, subst (remove_names params map) body)
  | Ast.Closure (id, params, captures, body) ->
      Ast.Closure
        (id, params, captures, subst (remove_names (params @ captures) map) body)
  | Ast.Apply (callee, args) ->
      Ast.Apply (subst map callee, List.map (subst map) args)
  | Ast.Match (scrutinee, arms) ->
      Ast.Match
        ( subst map scrutinee,
          List.map
            (fun (pattern, body) ->
              (pattern, subst (remove_names (Ast.pattern_names pattern) map) body))
            arms )

let desugar_program (program : Ast.program) =
  let next_id = ref 0 in
  let helpers = ref [] in
  let fresh_helper () =
    let id = !next_id in
    incr next_id;
    Printf.sprintf "%s%d" internal_prefix id
  in
  let rec transform pos scope expr =
    match expr with
    | Ast.Int _ | Ast.String _ | Ast.Var _ -> expr
    | Ast.Succ inner -> Ast.Succ (transform pos scope inner)
    | Ast.Constr (name, args) ->
        Ast.Constr (name, List.map (transform pos scope) args)
    | Ast.Primitive (name, args) ->
        Ast.Primitive (name, List.map (transform pos scope) args)
    | Ast.Let (name, value, body) ->
        Ast.Let
          ( name,
            transform pos scope value,
            transform pos (StringSet.add name scope) body )
    | Ast.Dup (value, left, right, body) ->
        let body_scope = scope |> StringSet.add left |> StringSet.add right in
        Ast.Dup
          (transform pos scope value, left, right, transform pos body_scope body)
    | Ast.Drop (value, body) ->
        Ast.Drop
          (transform pos scope value, transform pos scope body)
    | Ast.Lambda (params, body) ->
        let body_scope =
          List.fold_left
            (fun set p -> StringSet.add p set)
            scope params
        in
        Ast.Lambda (params, transform pos body_scope body)
    | Ast.Closure (_, _, _, _) ->
        invalid_arg "Desugar.desugar_program: unexpected Closure node"
    | Ast.Apply (Ast.Var "Math.and", [ condition; right ]) ->
        transform pos scope
          (Ast.Match
             ( condition,
               [
                 (Ast.PConstr ("True", []), right);
                 (Ast.PConstr ("False", []), Ast.Constr ("False", []));
               ] ))
    | Ast.Apply (Ast.Var "Math.or", [ condition; right ]) ->
        transform pos scope
          (Ast.Match
             ( condition,
               [
                 (Ast.PConstr ("True", []), Ast.Constr ("True", []));
                 (Ast.PConstr ("False", []), right);
               ] ))
    | Ast.Apply (callee, args) ->
        Ast.Apply
          ( transform pos scope callee,
            List.map (transform pos scope) args )
    | Ast.Match (scrutinee, arms) ->
        let scrutinee = transform pos scope scrutinee in
        let arms =
          List.map
            (fun (pattern, body) ->
              let arm_scope =
                List.fold_left
                  (fun set p -> StringSet.add p set)
                  scope (Ast.pattern_names pattern)
              in
              (pattern, transform pos arm_scope body))
            arms
        in
        let arm_free_vars (pattern, body) =
          let bound =
            List.fold_left
              (fun set p -> StringSet.add p set)
              StringSet.empty (Ast.pattern_names pattern)
          in
          StringSet.inter scope (free_vars bound body)
        in
        let free_per_arm = List.map arm_free_vars arms in
        let captures =
          List.fold_left
            (fun acc free -> StringSet.union acc free)
            StringSet.empty free_per_arm
          |> StringSet.elements
        in
        let helper = fresh_helper () in
        let capture_params =
          List.mapi
            (fun index name ->
              (name, Printf.sprintf "$cap_%s_%d" (String.sub helper 7 (String.length helper - 7)) index))
            captures
        in
        List.iter2
          (fun (pattern, body) arm_free ->
            let substitute =
              capture_params
              |> List.filter (fun (name, _) -> StringSet.mem name arm_free)
              |> List.fold_left
                   (fun map (name, param) ->
                     StringMap.add name (Ast.Var param) map)
                   StringMap.empty
            in
            let body = subst substitute body in
            let capture_patterns =
              List.map
                (fun (name, param) ->
                  if StringSet.mem name arm_free then Ast.PVar param
                  else Ast.PWildcard)
                capture_params
            in
            let definition =
              {
                Ast.name = helper;
                patterns = pattern :: capture_patterns;
                body;
                pos;
              }
            in
            helpers := definition :: !helpers)
          arms free_per_arm;
        let capture_args =
          List.map (fun (name, _) -> Ast.Var name) capture_params
        in
        Ast.Apply (Ast.Var helper, scrutinee :: capture_args)
  in
  let definitions =
    List.map
      (fun (definition : Ast.definition) ->
        let scope =
          List.fold_left
            (fun set p -> StringSet.add p set)
            StringSet.empty
            (List.concat_map Ast.pattern_names definition.patterns)
        in
        {
          definition with
          Ast.body = transform definition.Ast.pos scope definition.Ast.body;
        })
      program.Ast.definitions
  in
  let main = transform program.Ast.main_pos StringSet.empty program.Ast.main in
  {
    program with
    Ast.definitions = definitions @ List.rev !helpers;
    main;
  }

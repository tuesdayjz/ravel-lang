module StringMap = Map.Make (String)
module FunctionMap = Map.Make (String)
module ConstructorMap = Map.Make (String)
module StringSet = Set.Make (String)

type env = Interaction_net.port list StringMap.t

let display_function_name name =
  if String.length name > 0 && name.[0] = '$' then "match expression"
  else name

let function_subject name =
  let shown = display_function_name name in
  if shown = name then Printf.sprintf "function '%s'" shown else shown

type closure_spec = {
  closure_id : int;
  params : string list;
  captures : string list;
  closure_body : Ast.expr;
}

type match_row = {
  patterns : Ast.pattern list;
  body : Ast.expr;
}

type decision_tree =
  | Leaf of match_row
  | Switch of {
      symbol : string;
      column : int;
      preserve : bool;
      cases : (string * int * decision_tree) list;
      default : decision_tree option;
    }

type function_spec = {
  name : string;
  arity : int;
  tree : decision_tree;
}

type constructor_family = {
  family_name : string;
  family_constructors : string list;
}

type compile_context = {
  rulebook : Interaction_net.rulebook;
  functions : function_spec FunctionMap.t;
  constructors : int ConstructorMap.t;
  closures : closure_spec list;
}

type compiled_program = {
  root : int;
  net : Interaction_net.net;
  rules : Interaction_net.rulebook;
}

let basis_symbols =
  [
    "Z"; "S"; "Succ"; "Nat"; "String"; "True"; "False"; "World"; "Dup";
    "Era"; "Root"; "$nullary";
  ]

let internal_symbols =
  basis_symbols @ List.map Primitives.agent_symbol Primitives.all

let reserved_function_names = "succ" :: internal_symbols

let reserved_constructor_names =
  List.filter (fun name -> name <> "True" && name <> "False") internal_symbols

let consume name env =
  match StringMap.find_opt name env with
  | Some (port :: rest) ->
      let env =
        if rest = [] then StringMap.remove name env
        else StringMap.add name rest env
      in
      (port, env)
  | Some [] -> assert false
  | None ->
      Ravel_error.compile_error (Printf.sprintf "undefined variable '%s'" name)

let ensure_distinct names what =
  let seen = Hashtbl.create 8 in
  List.iter
    (fun name ->
      if Hashtbl.mem seen name then
        Ravel_error.compile_error
          (Printf.sprintf "%s '%s' is duplicated" what name)
      else Hashtbl.add seen name ())
    names

let rec count_uses name = function
  | Ast.Int _ | Ast.String _ -> 0
  | Ast.Var variable -> if variable = name then 1 else 0
  | Ast.Succ expr -> count_uses name expr
  | Ast.Constr (_, args) | Ast.Primitive (_, args) ->
      List.fold_left (fun total arg -> total + count_uses name arg) 0 args
  | Ast.Apply (callee, args) ->
      count_uses name callee
      + List.fold_left (fun total arg -> total + count_uses name arg) 0 args
  | Ast.Let (binder, value, body) ->
      count_uses name value
      + if binder = name then 0 else count_uses name body
  | Ast.Dup (value, left, right, body) ->
      count_uses name value
      + if left = name || right = name then 0 else count_uses name body
  | Ast.Drop (value, body) -> count_uses name value + count_uses name body
  | Ast.Lambda (params, body) ->
      if List.mem name params then 0 else count_uses name body
  | Ast.Closure (_, _, captures, _) ->
      List.fold_left
        (fun total capture -> if capture = name then total + 1 else total)
        0 captures
  | Ast.Match (scrutinee, arms) ->
      count_uses name scrutinee
      + List.fold_left
          (fun total (_, body) -> total + count_uses name body)
          0 arms

let erase_port port net =
  let era_id, net = Interaction_net.new_agent "Era" 0 net in
  Interaction_net.connect (era_id, 0) port net

let distribute_port count port net =
  if count = 0 then ([], erase_port port net)
  else if count = 1 then ([ port ], net)
  else
    let label, net = Interaction_net.fresh_dup_label net in
    let rec build count port net =
      if count = 1 then ([ port ], net)
      else
        let left_count = count / 2 in
        let right_count = count - left_count in
        let dup, net = Interaction_net.new_labeled_dup label net in
        let net = Interaction_net.connect (dup, 0) port net in
        let left, net = build left_count (dup, 1) net in
        let right, net = build right_count (dup, 2) net in
        (left @ right, net)
    in
    build count port net

let bind_for_body name port body env net =
  let ports, net = distribute_port (count_uses name body) port net in
  let env = if ports = [] then env else StringMap.add name ports env in
  (env, net)

let connect_world p q net = if p = q then net else Interaction_net.connect p q net

let connect_ports ?(start = 1) agent_id ports net =
  let rec loop slot ports net =
    match ports with
    | [] -> net
    | port :: rest ->
        loop (slot + 1) rest
          (Interaction_net.connect (agent_id, slot) port net)
  in
  loop start ports net

let save_bindings names env =
  List.map (fun name -> (name, StringMap.find_opt name env)) names

let without_bindings names env =
  List.fold_left (fun env name -> StringMap.remove name env) env names

let restore_bindings saved env =
  List.fold_left
    (fun env (name, ports) ->
      let env = StringMap.remove name env in
      match ports with Some ports -> StringMap.add name ports env | None -> env)
    env saved

(* Instantiate a primitive agent and wire its operands, result, and (for
   effectful primitives) the linear World token. Returns the result port, the
   World token produced, and the extended net. *)
let build_primitive_operation prim arg_ports world net =
  let expected = Primitives.arity prim in
  if List.length arg_ports <> expected then
    invalid_arg "build_primitive_operation: wrong number of arguments";
  let uses_world = Primitives.uses_world prim in
  let result_slot = if expected = 0 then 1 else expected in
  let world_slots = if uses_world then 2 else 0 in
  let op_id, net =
    Interaction_net.new_agent (Primitives.agent_symbol prim)
      (result_slot + world_slots) net
  in
  let net =
    if expected = 0 then
      let trigger, net = Interaction_net.new_agent "$nullary" 0 net in
      Interaction_net.connect (trigger, 0) (op_id, 0) net
    else connect_ports ~start:0 op_id arg_ports net
  in
  if uses_world then
    let net = Interaction_net.connect (op_id, result_slot + 1) world net in
    ((op_id, result_slot), (op_id, result_slot + 2), net)
  else ((op_id, result_slot), world, net)

let add_names names set =
  List.fold_left (fun set name -> StringSet.add name set) set names

let rec free_vars bound = function
  | Ast.Int _ | Ast.String _ -> StringSet.empty
  | Ast.Var name ->
      if StringSet.mem name bound then StringSet.empty else StringSet.singleton name
  | Ast.Succ expr -> free_vars bound expr
  | Ast.Constr (_, args) | Ast.Primitive (_, args) ->
      List.fold_left
        (fun free arg -> StringSet.union free (free_vars bound arg))
        StringSet.empty args
  | Ast.Let (name, value, body) ->
      StringSet.union (free_vars bound value)
        (free_vars (StringSet.add name bound) body)
  | Ast.Dup (value, left, right, body) ->
      StringSet.union (free_vars bound value)
        (free_vars (bound |> StringSet.add left |> StringSet.add right) body)
  | Ast.Drop (value, body) ->
      StringSet.union (free_vars bound value) (free_vars bound body)
  | Ast.Lambda (params, body) -> free_vars (add_names params bound) body
  | Ast.Closure (_, _, captures, _) ->
      List.fold_left (fun free name -> StringSet.add name free) StringSet.empty captures
  | Ast.Apply (callee, args) ->
      List.fold_left
        (fun free arg -> StringSet.union free (free_vars bound arg))
        (free_vars bound callee) args
  | Ast.Match (scrutinee, arms) ->
      List.fold_left
        (fun free (pattern, body) ->
          let bound =
            List.fold_left
              (fun set p -> StringSet.add p set)
              bound (Ast.pattern_names pattern)
          in
          StringSet.union free (free_vars bound body))
        (free_vars bound scrutinee) arms

let closure_convert_program program =
  let next_id = ref 0 in
  let rec convert bound = function
    | (Ast.Int _ as expr) -> expr
    | (Ast.String _ as expr) -> expr
    | (Ast.Var _ as expr) -> expr
    | Ast.Succ expr -> Ast.Succ (convert bound expr)
    | Ast.Constr (name, args) -> Ast.Constr (name, List.map (convert bound) args)
    | Ast.Primitive (name, args) ->
        Ast.Primitive (name, List.map (convert bound) args)
    | Ast.Let (name, value, body) ->
        Ast.Let (name, convert bound value, convert (StringSet.add name bound) body)
    | Ast.Dup (value, left, right, body) ->
        let body_bound = bound |> StringSet.add left |> StringSet.add right in
        Ast.Dup (convert bound value, left, right, convert body_bound body)
    | Ast.Drop (value, body) -> Ast.Drop (convert bound value, convert bound body)
    | Ast.Lambda (params, body) ->
        ensure_distinct params "lambda parameter";
        let body_bound = add_names params bound in
        let body = convert body_bound body in
        let param_set = add_names params StringSet.empty in
        let captures =
          StringSet.inter bound (free_vars param_set body) |> StringSet.elements
        in
        let id = !next_id in
        incr next_id;
        Ast.Closure (id, params, captures, body)
    | Ast.Closure _ -> invalid_arg "closure_convert_program"
    | Ast.Apply (callee, args) ->
        Ast.Apply (convert bound callee, List.map (convert bound) args)
    | Ast.Match (scrutinee, arms) ->
        Ast.Match
          ( convert bound scrutinee,
            List.map
              (fun (pattern, body) ->
                let arm_bound = add_names (Ast.pattern_names pattern) bound in
                (pattern, convert arm_bound body))
              arms )
  in
  let definitions =
    List.map
      (fun def ->
        let names = List.concat_map Ast.pattern_names def.Ast.patterns in
        let bound = add_names names StringSet.empty in
        { def with Ast.body = convert bound def.Ast.body })
      program.Ast.definitions
  in
  { program with Ast.definitions; main = convert StringSet.empty program.Ast.main }

let closure_symbol id = Printf.sprintf "$closure:%d" id
let function_symbol name = Printf.sprintf "$function:%s" name
let apply_symbol arity = Printf.sprintf "$apply:%d" arity

let rec compile_expr ctx env net world = function
  | Ast.Int n ->
      let id, net = Interaction_net.build_num n net in
      ((id, 0), env, net, world)
  | Ast.String text ->
      let id, net = Interaction_net.new_string text net in
      ((id, 0), env, net, world)
  | Ast.Var name -> (
      match StringMap.find_opt name env with
      | Some _ ->
          let port, env = consume name env in
          (port, env, net, world)
      | None when FunctionMap.mem name ctx.functions ->
          let closure, net =
            Interaction_net.new_agent (function_symbol name) 0 net
          in
          ((closure, 0), env, net, world)
      | None -> (
          match Primitives.of_name name with
          | Some prim ->
              let primitive, net =
                Interaction_net.new_agent (Primitives.value_symbol prim) 0 net
              in
              ((primitive, 0), env, net, world)
          | None ->
              Ravel_error.compile_error
                (Printf.sprintf "undefined variable '%s'" name)))
  | Ast.Succ expr -> compile_operation ctx env net "Succ" world [ expr ]
  | Ast.Constr (name, args) ->
      let arg_ports, env, net, world =
        compile_args ctx env net world args
      in
      let ctor_id, net =
        Interaction_net.new_agent name (List.length arg_ports) net
      in
      let net = connect_ports ctor_id arg_ports net in
      ((ctor_id, 0), env, net, world)
  | Ast.Primitive (name, args) ->
      compile_primitive ctx env net name world args
  | Ast.Let (name, value, body) ->
      let value_port, env, net, world = compile_expr ctx env net world value in
      let outer = save_bindings [ name ] env in
      let env = without_bindings [ name ] env in
      let env, net = bind_for_body name value_port body env net in
      let result_port, env_after, net, world =
        compile_expr ctx env net world body
      in
      (result_port, restore_bindings outer env_after, net, world)
  | Ast.Dup (value, left, right, body) ->
      if left = right then
        Ravel_error.compile_error "dup binders must be distinct";
      let value_port, env, net, world = compile_expr ctx env net world value in
      let outer = save_bindings [ left; right ] env in
      let env = without_bindings [ left; right ] env in
      let dup_id, net = Interaction_net.new_dup net in
      let net = Interaction_net.connect (dup_id, 0) value_port net in
      let env, net = bind_for_body left (dup_id, 1) body env net in
      let env, net = bind_for_body right (dup_id, 2) body env net in
      let result_port, env_after, net, world =
        compile_expr ctx env net world body
      in
      (result_port, restore_bindings outer env_after, net, world)
  | Ast.Drop (value, body) ->
      let value_port, env, net, world = compile_expr ctx env net world value in
      let net = erase_port value_port net in
      compile_expr ctx env net world body
  | Ast.Lambda _ -> invalid_arg "compile_expr: unconverted lambda"
  | Ast.Closure (id, _params, captures, _body) ->
      let capture_ports, env, net, world =
        List.fold_left
          (fun (ports, env, net, world) capture ->
            let port, env, net, world =
              compile_expr ctx env net world (Ast.Var capture)
            in
            (port :: ports, env, net, world))
          ([], env, net, world) captures
      in
      let capture_ports = List.rev capture_ports in
      let closure, net =
        Interaction_net.new_agent (closure_symbol id) (List.length captures) net
      in
      let net = connect_ports closure capture_ports net in
      ((closure, 0), env, net, world)
  | Ast.Match _ ->
      invalid_arg "compile_expr: un-desugared match expression"
  | Ast.Apply (Ast.Var name, args)
    when not (StringMap.mem name env) && not (FunctionMap.mem name ctx.functions) ->
      (match Primitives.of_name name with
      | Some _ -> compile_primitive ctx env net name world args
      | None ->
          Ravel_error.compile_error
            (Printf.sprintf "undefined function '%s'" name))
  | Ast.Apply (callee, args) -> compile_apply ctx env net world callee args

and compile_args ctx env net world args =
  let ports, env, net, world =
    List.fold_left
      (fun (ports, env, net, world) arg ->
        let port, env, net, world = compile_expr ctx env net world arg in
        (port :: ports, env, net, world))
      ([], env, net, world) args
  in
  (List.rev ports, env, net, world)

and compile_operation ctx env net symbol world args =
  let arg_ports, env, net, world = compile_args ctx env net world args in
  if arg_ports = [] then
    invalid_arg "compile_operation: at least one argument is required";
  let arity = List.length arg_ports in
  let op_id, net = Interaction_net.new_agent symbol arity net in
  let net = connect_ports ~start:0 op_id arg_ports net in
  ((op_id, arity), env, net, world)

and compile_primitive ctx env net name world args =
  let prim =
    match Primitives.of_name name with
    | Some prim -> prim
    | None ->
        Ravel_error.compile_error
          (Printf.sprintf "unknown primitive '%s'" name)
  in
  let expected = Primitives.arity prim in
  if List.length args <> expected then
    Ravel_error.compile_error
      (Printf.sprintf "'%s' expects exactly %d argument(s), got %d" name
         expected (List.length args));
  let arg_ports, env, net, world = compile_args ctx env net world args in
  let result, world, net = build_primitive_operation prim arg_ports world net in
  (result, env, net, world)

and compile_apply ctx env net world callee args =
  let callee_port, env, net, world = compile_expr ctx env net world callee in
  let arg_ports, env, net, world = compile_args ctx env net world args in
  let arg_count = List.length arg_ports in
  let apply, net =
    Interaction_net.new_agent (apply_symbol arg_count) (arg_count + 3) net
  in
  let net = connect_ports ~start:0 apply (callee_port :: arg_ports) net in
  let net = Interaction_net.connect (apply, arg_count + 2) world net in
  ((apply, arg_count + 1), env, net, (apply, arg_count + 3))

and compile_leaf ctx row values output world_in world_out net =
  if List.length row.patterns <> List.length values then
    invalid_arg "compile_leaf";
  let env, net =
    List.fold_left2
      (fun (env, net) pattern port ->
        match pattern with
        | Ast.PVar name -> bind_for_body name port row.body env net
        | Ast.PWildcard -> (env, erase_port port net)
        | _ -> invalid_arg "compile_leaf: refutable pattern remains")
      (StringMap.empty, net) row.patterns values
  in
  let result, _env_after, net, body_world =
    compile_expr ctx env net world_in row.body
  in
  let net = Interaction_net.connect result output net in
  connect_world body_world world_out net

and instantiate_tree ctx tree values output world_in world_out net =
  match tree with
  | Leaf row -> compile_leaf ctx row values output world_in world_out net
  | Switch { symbol; column; preserve; _ } ->
      let selected = List.nth values column in
      let others = List.filteri (fun index _ -> index <> column) values in
      let inspected, saved, net =
        if preserve then
          let dup, net = Interaction_net.new_dup net in
          let net = Interaction_net.connect (dup, 0) selected net in
          ((dup, 1), Some (dup, 2), net)
        else (selected, None, net)
      in
      let ports =
        others @ Option.to_list saved @ [ output; world_in; world_out ]
      in
      let agent, net =
        Interaction_net.new_agent symbol (List.length ports) net
      in
      let net = Interaction_net.connect (agent, 0) inspected net in
      connect_ports agent ports net

let normalize_pattern = function
  | Ast.PZero -> Ast.PConstr ("Z", [])
  | Ast.PSucc name -> Ast.PConstr ("S", [ Ast.PVar name ])
  | Ast.PConstr ("succ", patterns) -> Ast.PConstr ("S", patterns)
  | pattern -> pattern

let rec normalize_pattern_deep pattern =
  match normalize_pattern pattern with
  | Ast.PConstr (name, patterns) ->
      Ast.PConstr (name, List.map normalize_pattern_deep patterns)
  | pattern -> pattern

let validate_definition_shape def =
  if List.mem def.Ast.name reserved_function_names then
    Ravel_error.compile_error
      (Printf.sprintf "function name '%s' is reserved" def.Ast.name);
  if def.Ast.patterns = [] then
    Ravel_error.compile_error "function definitions must have at least one pattern";
  let bound_names = List.concat (List.map Ast.pattern_names def.Ast.patterns) in
  ensure_distinct bound_names "parameter"

let replace_column column replacements items =
  let rec loop index = function
    | [] -> if index = column then replacements else []
    | item :: rest ->
        if index = column then replacements @ rest
        else item :: loop (index + 1) rest
  in
  loop 0 items

let first_refutable_column rows =
  match rows with
  | [] -> None
  | first :: _ ->
      let width = List.length first.patterns in
      let rec search column =
        if column = width then None
        else if
          List.exists
            (fun row ->
              match List.nth row.patterns column with
              | Ast.PConstr _ -> true
              | _ -> false)
            rows
        then Some column
        else search (column + 1)
      in
      search 0

let constructor_at pattern =
  match pattern with Ast.PConstr (name, fields) -> Some (name, List.length fields) | _ -> None

let unique_constructors patterns =
  List.fold_left
    (fun constructors pattern ->
      match constructor_at pattern with
      | None -> constructors
      | Some (name, arity) ->
          if List.exists (fun (existing, _) -> existing = name) constructors then constructors
          else constructors @ [ (name, arity) ])
    [] patterns

let validate_exhaustiveness families function_name patterns has_fallback =
  if not has_fallback then
    let constructor_names =
      List.filter_map (fun pattern -> Option.map fst (constructor_at pattern)) patterns
    in
    let referenced_families =
      List.fold_left
        (fun referenced constructor ->
          match ConstructorMap.find_opt constructor families with
          | None -> referenced
          | Some family ->
              if
                List.exists
                  (fun existing -> existing.family_name = family.family_name)
                  referenced
              then referenced
              else family :: referenced)
        [] constructor_names
    in
    match referenced_families with
    | [] -> ()
    | [ family ] ->
        let missing =
          List.filter
            (fun constructor -> not (List.mem constructor constructor_names))
            family.family_constructors
        in
        if missing <> [] then
          Ravel_error.compile_error
            (Printf.sprintf
               "%s is non-exhaustive for data type '%s'; missing constructor(s): %s, or include a variable or '_' fallback"
               (function_subject function_name) family.family_name
               (String.concat ", " missing))
    | families ->
        let names =
          families |> List.map (fun family -> family.family_name)
          |> List.sort_uniq compare
        in
        Ravel_error.compile_error
          (Printf.sprintf
             "%s mixes constructors from different data types in one pattern column: %s"
             (function_subject function_name) (String.concat ", " names))

let fresh_match_symbol =
  let next = ref 0 in
  fun function_name ->
    let id = !next in
    incr next;
    Printf.sprintf "$match:%s:%d" function_name id

let rec build_decision_tree constructors families function_name rows =
  match first_refutable_column rows with
  | None -> (
      match rows with
      | row :: _ -> Leaf row
      | [] -> invalid_arg "build_decision_tree")
  | Some column ->
      let column_patterns =
        List.map (fun row -> List.nth row.patterns column) rows
      in
      let has_fallback =
        List.exists
          (function Ast.PVar _ | Ast.PWildcard -> true | _ -> false)
          column_patterns
      in
      let preserve =
        List.exists (function Ast.PVar _ -> true | _ -> false) column_patterns
      in
      validate_exhaustiveness families function_name column_patterns has_fallback;
      let constructors_to_branch = unique_constructors column_patterns in
      let append_saved row saved_pattern =
        if preserve then
          { row with patterns = row.patterns @ [ saved_pattern ] }
        else row
      in
      let specialize constructor arity row =
        let selected = List.nth row.patterns column in
        let saved_pattern =
          match selected with
          | Ast.PVar name -> Ast.PVar name
          | _ -> Ast.PWildcard
        in
        let row = append_saved row saved_pattern in
        match selected with
        | Ast.PConstr (name, fields) when name = constructor ->
            Some
              {
                row with
                patterns = replace_column column fields row.patterns;
              }
        | Ast.PConstr _ -> None
        | Ast.PVar _ | Ast.PWildcard ->
            Some
              {
                row with
                patterns =
                  replace_column column
                    (List.init arity (fun _ -> Ast.PWildcard))
                    row.patterns;
              }
        | Ast.PZero | Ast.PSucc _ -> assert false
      in
      let specialize_default row =
        let selected = List.nth row.patterns column in
        match selected with
        | Ast.PVar name ->
            let row = append_saved row (Ast.PVar name) in
            Some
              {
                row with
                patterns = replace_column column [] row.patterns;
              }
        | Ast.PWildcard ->
            let row = append_saved row Ast.PWildcard in
            Some
              {
                row with
                patterns = replace_column column [] row.patterns;
              }
        | Ast.PConstr _ -> None
        | Ast.PZero | Ast.PSucc _ -> assert false
      in
      let cases =
        List.filter_map
          (fun (constructor, arity) ->
            let specialized =
              List.filter_map (specialize constructor arity) rows
            in
            match specialized with
            | [] -> None
            | _ ->
                Some
                  ( constructor,
                    arity,
                    build_decision_tree constructors families function_name
                      specialized ))
          constructors_to_branch
      in
      let default_rows = List.filter_map specialize_default rows in
      let default =
        match default_rows with
        | [] -> None
        | rows ->
            Some
              (build_decision_tree constructors families function_name rows)
      in
      Switch
        {
          symbol = fresh_match_symbol function_name;
          column;
          preserve;
          cases;
          default;
        }

let clause_arity def = List.length def.Ast.patterns

let build_function_specs definitions constructors families =
  let grouped = Hashtbl.create 16 in
  List.iter
    (fun def ->
      validate_definition_shape def;
      let name = def.Ast.name in
      let arity = clause_arity def in
      let row =
        {
          patterns = List.map normalize_pattern_deep def.Ast.patterns;
          body = def.Ast.body;
        }
      in
      match Hashtbl.find_opt grouped name with
      | None -> Hashtbl.add grouped name (arity, [ row ])
      | Some (existing_arity, rows) ->
          if arity <> existing_arity then
            Ravel_error.compile_error
              (Printf.sprintf
                 "function '%s' is defined with inconsistent arities (%d vs %d)"
                 name existing_arity arity);
          Hashtbl.replace grouped name (existing_arity, rows @ [ row ]))
    definitions;
  Hashtbl.fold
    (fun name (arity, rows) specs ->
      let tree = build_decision_tree constructors families name rows in
      FunctionMap.add name { name; arity; tree } specs)
    grouped FunctionMap.empty

let insert_at index inserted items =
  let rec loop current = function
    | rest when current = index -> inserted @ rest
    | item :: rest -> item :: loop (current + 1) rest
    | [] -> invalid_arg "insert_at"
  in
  loop 0 items

let split_switch_interface preserve interface =
  match List.rev interface with
  | world_out :: world_in :: output :: rest_reversed ->
      let rest = List.rev rest_reversed in
      let other_values, saved =
        if preserve then
          match List.rev rest with
          | saved :: reversed_others ->
              (List.rev reversed_others, Some saved)
          | [] -> invalid_arg "switch interface missing saved value"
        else (rest, None)
      in
      (other_values, saved, output, world_in, world_out)
  | _ -> invalid_arg "switch interface too short"

let instantiate_switch ctx ?fields ~column child preserve interface net =
  let other_values, saved, output, world_in, world_out =
    split_switch_interface preserve interface
  in
  let values =
    (match fields with
    | Some fields -> insert_at column fields other_values
    | None -> other_values)
    @ Option.to_list saved
  in
  instantiate_tree ctx child values output world_in world_out net

let rec install_tree_rules ctx function_name tree =
  match tree with
  | Leaf _ -> ()
  | Switch { symbol; column; preserve; cases; default } ->
      let install_case constructor handler =
        Interaction_net.def_rule ctx.rulebook constructor symbol
          (fun _value _switch fields interface net ->
            handler fields interface net)
      in
      let install_child constructor child =
        if constructor <> "Z" && constructor <> "S" then
          install_case constructor (fun fields interface net ->
              instantiate_switch ctx ~fields ~column child preserve interface
                net);
        install_tree_rules ctx function_name child
      in
      List.iter
        (fun (constructor, _arity, child) -> install_child constructor child)
        cases;
      (match default with
      | None -> ()
      | Some child ->
          let explicit =
            List.map (fun (constructor, _, _) -> constructor) cases
          in
          ConstructorMap.iter
            (fun constructor _arity ->
              if
                constructor <> "Z" && constructor <> "S"
                && not (List.mem constructor explicit)
              then
                install_case constructor (fun fields interface net ->
                    let net =
                      List.fold_left
                        (fun net field -> erase_port field net)
                        net fields
                    in
                    instantiate_switch ctx ~column child preserve interface net))
            ctx.constructors;
          install_tree_rules ctx function_name child);
      let find_child constructor =
        List.find_map
          (fun (name, _arity, child) ->
            if name = constructor then Some child else None)
          cases
      in
      let zero_child = find_child "Z" in
      let succ_child = find_child "S" in
      if zero_child <> None || succ_child <> None then
        Interaction_net.def_rule ctx.rulebook "Nat" symbol
          (fun nat _switch ifcNat ifcSwitch net ->
            let branch name child fields net =
              match (child, default) with
              | Some child, _ ->
                  instantiate_switch ctx ~fields ~column child preserve ifcSwitch
                    net
              | None, Some child ->
                  instantiate_switch ctx ~column child preserve ifcSwitch net
              | None, None ->
                  failwith
                    ("non-exhaustive Nat match (missing " ^ name ^ " case)")
            in
            match (nat.Interaction_net.payload, ifcNat) with
            | Interaction_net.PNat n, [] ->
                if n = 0 then branch "zero" zero_child [] net
                else
                  let predecessor, net =
                    Interaction_net.new_nat (n - 1) net
                  in
                  branch "succ" succ_child [ (predecessor, 0) ] net
            | _ -> assert false)

let collect_constructor name arity constructors =
  if List.mem name reserved_constructor_names then
    Ravel_error.compile_error
      (Printf.sprintf "constructor name '%s' is reserved" name);
  match ConstructorMap.find_opt name constructors with
  | None -> ConstructorMap.add name arity constructors
  | Some existing_arity ->
      if existing_arity <> arity then
        Ravel_error.compile_error
          (Printf.sprintf
             "constructor '%s' is used with inconsistent arities (%d vs %d)"
             name existing_arity arity)
      else constructors

let rec collect_expr_constructors constructors = function
  | Ast.Int _ | Ast.String _ | Ast.Var _ -> constructors
  | Ast.Succ expr -> collect_expr_constructors constructors expr
  | Ast.Constr (name, args) ->
      List.fold_left collect_expr_constructors
        (collect_constructor name (List.length args) constructors)
        args
  | Ast.Primitive (_, args) ->
      List.fold_left collect_expr_constructors constructors args
  | Ast.Let (_, value, body) ->
      collect_expr_constructors
        (collect_expr_constructors constructors value)
        body
  | Ast.Dup (value, _, _, body) | Ast.Drop (value, body) ->
      collect_expr_constructors
        (collect_expr_constructors constructors value)
        body
  | Ast.Lambda (_, body) | Ast.Closure (_, _, _, body) ->
      collect_expr_constructors constructors body
  | Ast.Apply (callee, args) ->
      List.fold_left collect_expr_constructors
        (collect_expr_constructors constructors callee) args
  | Ast.Match (scrutinee, arms) ->
      List.fold_left
        (fun constructors (_, body) -> collect_expr_constructors constructors body)
        (collect_expr_constructors constructors scrutinee)
        arms

let rec collect_pattern_constructors constructors = function
  | Ast.PZero | Ast.PSucc _ | Ast.PVar _ | Ast.PWildcard -> constructors
  | Ast.PConstr ("succ", patterns) ->
      List.fold_left collect_pattern_constructors constructors patterns
  | Ast.PConstr (name, patterns) ->
      List.fold_left collect_pattern_constructors
        (collect_constructor name (List.length patterns) constructors)
        patterns

let collect_declared_constructors constructors type_definitions =
  List.fold_left
    (fun constructors (definition : Ast.type_definition) ->
      List.fold_left
        (fun constructors (decl : Ast.constructor_decl) ->
          match decl.ctor_fields with
          | None -> constructors
          | Some fields ->
              collect_constructor decl.ctor_name (List.length fields) constructors)
        constructors definition.constructors)
    constructors type_definitions

let collect_program_constructors program =
  let constructors =
    ConstructorMap.empty |> ConstructorMap.add "Z" 0
    |> ConstructorMap.add "S" 1 |> ConstructorMap.add "True" 0
    |> ConstructorMap.add "False" 0
    |> fun constructors ->
    collect_declared_constructors constructors program.Ast.type_definitions
  in
  let constructors =
    List.fold_left
      (fun constructors def ->
        let constructors =
          List.fold_left collect_pattern_constructors constructors def.Ast.patterns
        in
        collect_expr_constructors constructors def.Ast.body)
      constructors program.Ast.definitions
  in
  collect_expr_constructors constructors program.Ast.main

let build_constructor_families type_definitions =
  let nat = { family_name = "Nat"; family_constructors = [ "Z"; "S" ] } in
  let bool = { family_name = "Bool"; family_constructors = [ "True"; "False" ] } in
  let initial_families =
    ConstructorMap.empty |> ConstructorMap.add "Z" nat
    |> ConstructorMap.add "S" nat |> ConstructorMap.add "True" bool
    |> ConstructorMap.add "False" bool
  in
  let initial_type_names =
    StringMap.empty |> StringMap.add "Nat" () |> StringMap.add "String" ()
    |> StringMap.add "Bool" ()
  in
  let _, families =
    List.fold_left
      (fun (type_names, families) def ->
        if StringMap.mem def.Ast.type_name type_names then
          Ravel_error.compile_error
            (Printf.sprintf "data type '%s' is declared more than once"
               def.Ast.type_name);
        ensure_distinct def.Ast.type_params "type parameter";
        let constructor_names =
          List.map (fun (decl : Ast.constructor_decl) -> decl.ctor_name)
            def.Ast.constructors
        in
        let family =
          {
            family_name = def.Ast.type_name;
            family_constructors = constructor_names;
          }
        in
        let families =
          List.fold_left
            (fun families constructor ->
              if List.mem constructor reserved_constructor_names then
                Ravel_error.compile_error
                  (Printf.sprintf "constructor name '%s' is reserved" constructor);
              match ConstructorMap.find_opt constructor families with
              | Some existing ->
                  Ravel_error.compile_error
                    (Printf.sprintf
                       "constructor '%s' already belongs to data type '%s'"
                       constructor existing.family_name)
              | None -> ConstructorMap.add constructor family families)
            families constructor_names
        in
        (StringMap.add def.Ast.type_name () type_names, families))
      (initial_type_names, initial_families) type_definitions
  in
  families

let collect_closures program =
  let rec collect acc = function
    | Ast.Int _ | Ast.String _ | Ast.Var _ -> acc
    | Ast.Succ expr -> collect acc expr
    | Ast.Constr (_, args) | Ast.Primitive (_, args) ->
        List.fold_left collect acc args
    | Ast.Let (_, value, body) | Ast.Drop (value, body) ->
        collect (collect acc value) body
    | Ast.Dup (value, _, _, body) -> collect (collect acc value) body
    | Ast.Lambda _ -> invalid_arg "collect_closures: unconverted lambda"
    | Ast.Closure (id, params, captures, body) ->
        let spec =
          { closure_id = id; params; captures; closure_body = body }
        in
        collect (spec :: acc) body
    | Ast.Apply (callee, args) -> List.fold_left collect (collect acc callee) args
    | Ast.Match (scrutinee, arms) ->
        List.fold_left
          (fun acc (_, body) -> collect acc body)
          (collect acc scrutinee) arms
  in
  let acc =
    List.fold_left (fun acc def -> collect acc def.Ast.body) []
      program.Ast.definitions
  in
  List.rev (collect acc program.Ast.main)

let bind_closure_inputs body names ports net =
  List.fold_left2
    (fun (env, net) name port -> bind_for_body name port body env net)
    (StringMap.empty, net) names ports

let split_apply_interface interface =
  match List.rev interface with
  | world_out :: world_in :: output :: reversed_args ->
      (List.rev reversed_args, output, world_in, world_out)
  | _ -> invalid_arg "apply interface too short"

let install_primitive_value_rules ctx =
  List.iter
    (fun prim ->
      let value_symbol = Primitives.value_symbol prim in
      Interaction_net.register_value_symbol ctx.rulebook value_symbol 0;
      let arity = Primitives.arity prim in
      Interaction_net.def_rule ctx.rulebook value_symbol
        (apply_symbol arity)
        (fun _primitive _apply _ifcPrimitive interface net ->
          let args, output, world_in, world_out =
            split_apply_interface interface
          in
          let result, world_after, net =
            build_primitive_operation prim args world_in net
          in
          let net = Interaction_net.connect result output net in
          connect_world world_after world_out net))
    Primitives.all

let install_closure_rules ctx =
  List.iter
    (fun spec ->
      let symbol = closure_symbol spec.closure_id in
      Interaction_net.register_value_symbol ctx.rulebook symbol
        (List.length spec.captures);
      Interaction_net.def_rule ctx.rulebook symbol
        (apply_symbol (List.length spec.params))
        (fun _closure _apply captures interface net ->
          let args, output, world_in, world_out =
            split_apply_interface interface
          in
          let names = spec.captures @ spec.params in
          let ports = captures @ args in
          let env, net =
            bind_closure_inputs spec.closure_body names ports net
          in
          let result, _env, net, body_world =
            compile_expr ctx env net world_in spec.closure_body
          in
          let net = Interaction_net.connect result output net in
          connect_world body_world world_out net))
    ctx.closures;
  FunctionMap.iter
    (fun name spec ->
      let symbol = function_symbol name in
      Interaction_net.register_value_symbol ctx.rulebook symbol 0;
      Interaction_net.def_rule ctx.rulebook symbol (apply_symbol spec.arity)
        (fun _closure _apply _ifcClosure interface net ->
          let args, output, world_in, world_out =
            split_apply_interface interface
          in
          instantiate_tree ctx spec.tree args output world_in world_out net))
    ctx.functions

let build_context type_definitions definitions constructors closures =
  let families = build_constructor_families type_definitions in
  let functions = build_function_specs definitions constructors families in
  let rulebook = Interaction_net.base_rulebook () in
  ConstructorMap.iter
    (fun name arity ->
      if name <> "Z" && name <> "S" then
        Interaction_net.install_constructor_rules rulebook name arity)
    constructors;
  let ctx = { rulebook; functions; constructors; closures } in
  install_primitive_value_rules ctx;
  FunctionMap.iter
    (fun _ spec -> install_tree_rules ctx spec.name spec.tree)
    functions;
  install_closure_rules ctx;
  ctx

(* Exhaustiveness-only pass used by the type checker so [--check] catches the
   same non-exhaustive matches the compiler would reject. It reuses the normal
   decision-tree builder (which runs [validate_exhaustiveness]) but does not
   install interaction-net rules. *)
let check_exhaustiveness (program : Ast.program) =
  let constructors = collect_program_constructors program in
  let families = build_constructor_families program.Ast.type_definitions in
  ignore (build_function_specs program.Ast.definitions constructors families)

let compile program =
  let program = program |> Desugar.desugar_program |> closure_convert_program in
  let constructors = collect_program_constructors program in
  let closures = collect_closures program in
  let ctx =
    build_context program.Ast.type_definitions program.Ast.definitions constructors
      closures
  in
  let initial_world, net = Interaction_net.new_agent "World" 0 Interaction_net.empty_net in
  let result_port, env, net, final_world =
    compile_expr ctx StringMap.empty net (initial_world, 0) program.main
  in
  if not (StringMap.is_empty env) then (
    let names = StringMap.bindings env |> List.map fst |> String.concat ", " in
    Ravel_error.compile_error
      (Printf.sprintf
         "internal linearity error: unconsumed bindings remain at top level: %s"
         names));
  let net = erase_port final_world net in
  let root, net = Interaction_net.attach_root result_port net in
  { root; net; rules = ctx.rulebook }

(* Module loading and flattening.

   An [import Foo] resolves the sibling file [Foo.rvl] (or [Foo.Bar.rvl] for a
   dotted module name). The loader parses each imported module, qualifies its
   top-level type, constructor, and function names with the module name, and
   splices the resulting ordinary Ravel declarations into the entry program.
   Checking and compilation then see a single flat program. *)

module StringSet = Set.Make (String)

let read_file path =
  let ch = open_in path in
  try
    let len = in_channel_length ch in
    let source = really_input_string ch len in
    close_in ch;
    source
  with exn ->
    close_in_noerr ch;
    raise exn

type qualified = {
  q_type_definitions : Ast.type_definition list;
  q_definitions : Ast.definition list;
}

let qualify_parsed ~module_name (parsed : Parser.parsed) : qualified =
  let prefix = module_name ^ "." in
  let local_types =
    List.fold_left
      (fun set (def : Ast.type_definition) -> StringSet.add def.type_name set)
      StringSet.empty parsed.Parser.type_definitions
  in
  let local_ctors =
    List.fold_left
      (fun set (def : Ast.type_definition) ->
        List.fold_left
          (fun set (ctor : Ast.constructor_decl) ->
            StringSet.add ctor.ctor_name set)
          set def.Ast.constructors)
      StringSet.empty parsed.Parser.type_definitions
  in
  let local_defs =
    List.fold_left
      (fun set (def : Ast.definition) -> StringSet.add def.Ast.name set)
      StringSet.empty parsed.Parser.definitions
  in
  let qualify_type_name name =
    if name = "Nat" || name = "String" || name = "Bool"
       || String.contains name '.'
    then name
    else if StringSet.mem name local_types then prefix ^ name
    else name
  in
  let rec qualify_type = function
    | Ast.TyVar _ as ty -> ty
    | Ast.TyArrow (args, result) ->
        Ast.TyArrow (List.map qualify_type args, qualify_type result)
    | Ast.TyName (name, args) ->
        Ast.TyName (qualify_type_name name, List.map qualify_type args)
  in
  let qualify_type_definition (def : Ast.type_definition) =
    {
      def with
      Ast.type_name = qualify_type_name def.type_name;
      constructors =
        List.map
          (fun (ctor : Ast.constructor_decl) ->
            Ast.
              {
                ctor_name =
                  (if StringSet.mem ctor.ctor_name local_ctors then
                     prefix ^ ctor.ctor_name
                   else ctor.ctor_name);
                ctor_fields =
                  Option.map (List.map qualify_type) ctor.ctor_fields;
              })
          def.Ast.constructors;
    }
  in
  let qualify_ctor_name name =
    if name = "succ" then name
    else if StringSet.mem name local_ctors then prefix ^ name
    else name
  in
  let rec qualify_pattern = function
    | (Ast.PZero | Ast.PWildcard | Ast.PSucc _ | Ast.PVar _) as pattern ->
        pattern
    | Ast.PConstr (name, patterns) ->
        Ast.PConstr
          (qualify_ctor_name name, List.map qualify_pattern patterns)
  in
  let qualify_var bound name =
    if StringSet.mem name bound then name
    else if StringSet.mem name local_defs && not (String.contains name '.') then
      prefix ^ name
    else name
  in
  let rec qualify_expr bound = function
    | (Ast.Int _ | Ast.String _) as expr -> expr
    | Ast.Var name -> Ast.Var (qualify_var bound name)
    | Ast.Succ expr -> Ast.Succ (qualify_expr bound expr)
    | Ast.Constr (name, args) ->
        Ast.Constr (qualify_ctor_name name, List.map (qualify_expr bound) args)
    | Ast.Primitive (name, args) ->
        Ast.Primitive (name, List.map (qualify_expr bound) args)
    | Ast.Let (name, value, body) ->
        Ast.Let
          (name, qualify_expr bound value, qualify_expr (StringSet.add name bound) body)
    | Ast.Dup (value, left, right, body) ->
        let body_bound =
          bound |> StringSet.add left |> StringSet.add right
        in
        Ast.Dup
          (qualify_expr bound value, left, right, qualify_expr body_bound body)
    | Ast.Drop (value, body) ->
        Ast.Drop (qualify_expr bound value, qualify_expr bound body)
    | Ast.Lambda (params, body) ->
        let bound =
          List.fold_left (fun set p -> StringSet.add p set) bound params
        in
        Ast.Lambda (params, qualify_expr bound body)
    | Ast.Closure _ -> invalid_arg "Modules.qualify_parsed: unexpected Closure"
    | Ast.Apply (callee, args) ->
        Ast.Apply
          (qualify_expr bound callee, List.map (qualify_expr bound) args)
    | Ast.Match (scrutinee, arms) ->
        let arms =
          List.map
            (fun (pattern, body) ->
              let pattern = qualify_pattern pattern in
              let bound =
                List.fold_left
                  (fun set name -> StringSet.add name set)
                  bound (Ast.pattern_names pattern)
              in
              (pattern, qualify_expr bound body))
            arms
        in
        Ast.Match (qualify_expr bound scrutinee, arms)
  in
  let definitions =
    List.map
      (fun (def : Ast.definition) ->
        let bound =
          List.fold_left
            (fun set pattern_names ->
              List.fold_left (fun set n -> StringSet.add n set) set pattern_names)
            StringSet.empty (List.map Ast.pattern_names def.patterns)
        in
        let name =
          if String.contains def.name '.' then def.name else prefix ^ def.name
        in
        {
          def with
          Ast.name = name;
          patterns = List.map qualify_pattern def.patterns;
          body = qualify_expr bound def.body;
        })
      parsed.Parser.definitions
  in
  {
    q_type_definitions =
      List.map qualify_type_definition parsed.Parser.type_definitions;
    q_definitions = definitions;
  }

let is_regular_file path =
  try Sys.file_exists path && not (Sys.is_directory path)
  with Sys_error _ -> false

let load_source ?(base_dir = Sys.getcwd()) source : Ast.program =
  let entry = Parser.parse source in
  let cache : (string, qualified) Hashtbl.t = Hashtbl.create 16 in
  let order = ref [] in
  let rec load_module ~stack ~dir name =
    let local_path =
      match dir with Some directory -> Some (Filename.concat directory (name ^ ".rvl")) | None -> None
    in
    let resolution =
      match local_path with
      | Some path when is_regular_file path -> `Local path
      | _ -> (
          match Stdlib_data.find name with
          | Some text -> `Embedded text
          | None ->
              let detail =
                match local_path with
                | Some path ->
                    Printf.sprintf
                      "no sibling file %s and no standard library module with that name"
                      path
                | None ->
                    "no standard library module with that name"
              in
              Ravel_error.compile_error
                (Printf.sprintf "cannot load module '%s': %s" name detail))
    in
    let key, text, next_dir =
      match resolution with
      | `Local path ->
          let text =
            try read_file path
            with Sys_error message ->
              Ravel_error.compile_error
                (Printf.sprintf "cannot load module '%s' from %s: %s" name
                   path message)
          in
          ("file:" ^ path, text, Some (Filename.dirname path))
      | `Embedded text -> ("stdlib:" ^ name, text, None)
    in
    if List.exists (fun (stacked_key, _) -> stacked_key = key) stack then (
      let names = List.rev (name :: List.map snd stack) in
      Ravel_error.compile_error
        (Printf.sprintf "cyclic module import: %s" (String.concat " -> " names)));
    match Hashtbl.find_opt cache key with
    | Some program -> program
    | None ->
        let parsed = Parser.parse_module text in
        if parsed.Parser.main <> None then
          Ravel_error.compile_error
            (Printf.sprintf "module '%s' must not contain a top-level expression"
               name);
        List.iter
          (fun imported ->
            ignore
              (load_module ~stack:((key, name) :: stack) ~dir:next_dir
                 imported))
          parsed.Parser.imports;
        let qualified = qualify_parsed ~module_name:name parsed in
        Hashtbl.replace cache key qualified;
        order := key :: !order;
        qualified
  in
  List.iter
    (fun name -> ignore (load_module ~stack:[] ~dir:(Some base_dir) name))
    entry.imports;
  let modules =
    List.rev !order |> List.map (fun key -> Hashtbl.find cache key)
  in
  {
    Ast.imports = [];
    type_definitions =
      List.concat_map (fun (m : qualified) -> m.q_type_definitions) modules
      @ entry.type_definitions;
    definitions =
      List.concat_map (fun (m : qualified) -> m.q_definitions) modules
      @ entry.definitions;
    main = entry.main;
    main_pos = entry.main_pos;
  }

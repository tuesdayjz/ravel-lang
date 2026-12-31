type mode = Run | Check | Dump_types

type input = Expr of string | File of string

type config = {
  input : input option;
  mode : mode;
  trace : bool;
  dump_ast : bool;
  dump_net : bool;
  no_type_check : bool;
  allow_undeclared_constructors : bool;
  max_steps : int option;
  strategy : Driver.strategy;
  seed : int option;
  program_arguments : string list;
}

let default_config =
  {
    input = None;
    mode = Run;
    trace = false;
    dump_ast = false;
    dump_net = false;
    no_type_check = false;
    allow_undeclared_constructors = false;
    max_steps = None;
    strategy = Driver.First;
    seed = None;
    program_arguments = [];
  }

let usage () =
  let text =
    "Usage:\n\
     \  ravel -e \"PROGRAM\" [OPTIONS] [-- PROGRAM_ARGS...]\n\
     \  ravel FILE.rvl [OPTIONS] [-- PROGRAM_ARGS...]\n\n\
     Options:\n\
     \  --check           parse and type-check only; no evaluation\n\
     \  --dump-types      print inferred top-level signatures and exit\n\
     \  --no-type-check   skip the static type checker\n\
     \  --allow-undeclared-constructors  allow constructors not declared in a data block\n\
     \  --max-steps N     abort if reduction needs more than N interactions\n\
     \  --trace           print the result, step count, and interaction trace\n\
     \  --dump-ast        print the parsed AST\n\
     \  --dump-net        print the initial interaction net\n\
     \  --strategy first|random   reduction strategy (default: first)\n\
     \  --seed N          seed for the 'random' strategy\n\
     \  --                end options; remaining arguments are exposed via argc/argv\n\
     \  -h, --help        show this message\n\n\
     Program syntax:\n\
     \  program ::= import* typedef* definition* expr\n\
     \  import ::= import MODULE_NAME   (sibling MODULE_NAME.rvl, then standard library)\n\
     \  typedef ::= data TYPE_NAME type_param* = constructor ('|' constructor)*\n\
     \  constructor ::= CONSTRUCTOR | CONSTRUCTOR(type, ...)\n\
     \  type ::= TYPE_NAME type_atom* | NAME | (type)\n\
     \         | type_atom -> type | (type, type, ...) -> type\n\
     \  definition ::= def NAME(pattern[, pattern ...]) = expr\n\
     \  pattern ::= 0 | succ(pattern) | CONSTRUCTOR(pattern, ...)\n\
     \           | CONSTRUCTOR | NAME | _\n\
     \  expr ::= INT | STRING | NAME | CONSTRUCTOR | succ(expr)\n\
     \         | expr(expr, ...) | CONSTRUCTOR(expr, ...)\n\
     \         | fun(NAME[, NAME ...]) = expr\n\
     \         | let NAME = expr in expr\n\
     \         | dup expr as NAME, NAME in expr\n\
     \         | drop expr in expr\n\
     \         | if expr then expr else expr\n\
     \         | match expr with [|] pattern -> expr (| pattern -> expr)*\n\
     \         | expr + expr | expr - expr | expr * expr | expr / expr\n\
     \         | expr % expr | expr == expr | expr != expr\n\
     \         | expr < expr | expr <= expr | expr > expr | expr >= expr\n\
     \         | expr && expr | expr || expr\n\
     \         | (expr)\n\
     \    \n\
     \  * / % bind tighter than + -, which bind tighter than comparisons,\n\
     \  which bind tighter than &&, which binds tighter than ||. && and ||\n\
     \  short-circuit. if/then/else desugars over the core Bool type.\n"
  in
  print_string text

let parse_strategy = function
  | "first" -> Driver.First
  | "random" -> Driver.Random
  | s ->
      Ravel_error.compile_error
        (Printf.sprintf "unknown strategy '%s' (expected 'first' or 'random')" s)

let argument flag i =
  if i + 1 >= Array.length Sys.argv then
    Ravel_error.compile_error (Printf.sprintf "missing value after '%s'" flag);
  Sys.argv.(i + 1)

let parse_int flag value =
  try int_of_string value
  with Failure _ ->
    Ravel_error.compile_error (Printf.sprintf "'%s' expects an integer" flag)

let rec parse_args cfg i =
  if i >= Array.length Sys.argv then cfg
  else
    match Sys.argv.(i) with
    | "-e" ->
        if cfg.input <> None then
          Ravel_error.compile_error "provide exactly one input program";
        parse_args { cfg with input = Some (Expr (argument "-e" i)) } (i + 2)
    | "--check" -> parse_args { cfg with mode = Check } (i + 1)
    | "--dump-types" -> parse_args { cfg with mode = Dump_types } (i + 1)
    | "--no-type-check" -> parse_args { cfg with no_type_check = true } (i + 1)
    | "--allow-undeclared-constructors" ->
        parse_args { cfg with allow_undeclared_constructors = true } (i + 1)
    | "--max-steps" ->
        let n = parse_int "--max-steps" (argument "--max-steps" i) in
        if n < 0 then
          Ravel_error.compile_error "'--max-steps' expects a non-negative integer";
        parse_args { cfg with max_steps = Some n } (i + 2)
    | "--trace" -> parse_args { cfg with trace = true } (i + 1)
    | "--dump-ast" -> parse_args { cfg with dump_ast = true } (i + 1)
    | "--dump-net" -> parse_args { cfg with dump_net = true } (i + 1)
    | "--strategy" ->
        let strategy = parse_strategy (argument "--strategy" i) in
        parse_args { cfg with strategy } (i + 2)
    | "--seed" ->
        let seed = parse_int "--seed" (argument "--seed" i) in
        parse_args { cfg with seed = Some seed } (i + 2)
    | "-h" | "--help" ->
        usage ();
        exit 0
    | "--" ->
        let rest =
          List.init (Array.length Sys.argv - i - 1) (fun offset ->
              Sys.argv.(i + 1 + offset))
        in
        { cfg with program_arguments = cfg.program_arguments @ rest }
    | arg when String.length arg > 0 && arg.[0] = '-' ->
        Ravel_error.compile_error (Printf.sprintf "unknown option '%s'" arg)
    | path ->
        if cfg.input = None then
          parse_args { cfg with input = Some (File path) } (i + 1)
        else
          parse_args
            { cfg with program_arguments = cfg.program_arguments @ [ path ] }
            (i + 1)

let read_source = function
  | Some (Expr source) -> source
  | Some (File path) -> Driver.read_file path
  | None ->
      usage ();
      exit 1

let input_label = function
  | Some (File path) -> path
  | Some (Expr _) | None -> "<expr>"

let load_input cfg =
  match cfg.input with
  | Some (Expr source) -> Driver.load_string source
  | Some (File path) -> Driver.load_file path
  | None ->
      usage ();
      exit 1

let checked_types cfg (loaded : Driver.loaded) =
  Type_checker.check
    ~allow_undeclared_constructors:cfg.allow_undeclared_constructors
    loaded.program

let execute cfg loaded =
  match cfg.mode with
  | Check -> ignore (checked_types cfg loaded)
  | Dump_types ->
      List.iter
        (fun (name, ty) -> Printf.printf "%s : %s\n" name ty)
        (checked_types cfg loaded)
  | Run ->
      Interaction_net.set_program_arguments cfg.program_arguments;
      let result =
        Driver.run_loaded ~type_check:(not cfg.no_type_check)
          ~allow_undeclared_constructors:cfg.allow_undeclared_constructors
          ?max_steps:cfg.max_steps ~strategy:cfg.strategy ?seed:cfg.seed
          ~trace:cfg.trace
          ~on_output:(fun text ->
            print_string text;
            flush stdout)
          loaded
      in
      if cfg.dump_ast then
        Printf.printf "AST: %s\n" (Ast.to_string loaded.program);
      if cfg.dump_net then
        Printf.printf "%s\n" (Interaction_net.dump_net result.initial_net);
      let value = Interaction_net.value_to_string result.value in
      if cfg.trace then (
        Printf.printf "result: %s\n" value;
        Printf.printf "steps: %d\n" (Driver.step_count result);
        Printf.printf "trace: %s\n" (Driver.trace result))
      else print_endline value

let main () =
  let cfg = parse_args default_config 1 in
  let source = read_source cfg.input in
  try
    let loaded = load_input cfg in
    execute cfg loaded
  with
  | (Ravel_error.Parse_error _ | Ravel_error.Compile_error _
     | Ravel_error.Runtime_error _) as exn ->
      Ravel_error.report ~source ~label:(input_label cfg.input) exn

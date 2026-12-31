type strategy = Interaction_net.strategy = First | Random

type loaded = { program : Ast.program }

type run_result = {
  program : Ast.program;
  initial_net : Interaction_net.net;
  final_net : Interaction_net.net;
  root : int;
  steps : int;
  log : (string * string) list;
      (** Rule trace; empty unless [~trace:true] was requested. *)
  value : Interaction_net.value;
  output : string;
  types : (string * string) list;
      (** Inferred signature of each visible top-level function, in
          declaration order. Empty when type checking was disabled. *)
}

let parse_string_raw source = Parser.parse source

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

let parse_file_raw path = read_file path |> parse_string_raw

let load_string ?(base_dir = Sys.getcwd()) source : loaded =
  { program = Modules.load_source ~base_dir source }

let load_file path : loaded =
  let base_dir = Filename.dirname path in
  read_file path |> load_string ~base_dir

let parse_string ?base_dir source = (load_string ?base_dir source).program
let parse_file path = (load_file path).program

let initialize_random = function
  | Some seed -> Random.init seed
  | None -> Random.self_init ()

(* [type_check] runs the static type checker before compilation (set to
   [false] to bypass it). [allow_undeclared_constructors] keeps the legacy
   [TDyn] escape hatch for constructors not declared in a [data]
   block. [max_steps] caps the number of interactions the reducer may fire. *)
let run_program ?(type_check = true) ?(allow_undeclared_constructors = false)
    ?max_steps ?(strategy = First) ?seed ?on_output ?(trace = false) program =
  initialize_random seed;
  let types =
    if type_check then
      Type_checker.check ~allow_undeclared_constructors program
    else []
  in
  let compiled = Compiler.compile program in
  let initial_net = compiled.net in
  let final_net, steps, log =
    Interaction_net.run ~record_log:trace ?max_steps ?on_output
      ~rules:compiled.rules ~strategy initial_net
  in
  let value =
    Interaction_net.readback_value final_net
      (Interaction_net.observe_root compiled.root final_net)
  in
  {
    program;
    initial_net;
    final_net;
    root = compiled.root;
    steps;
    log;
    value;
    output = Interaction_net.output_text final_net;
    types;
  }

let run_loaded ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed ?on_output ?trace (loaded : loaded) =
  run_program ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed ?on_output ?trace loaded.program

let run_string ?base_dir ?type_check ?allow_undeclared_constructors ?max_steps
    ?strategy ?seed ?on_output ?trace source =
  let loaded = load_string ?base_dir source in
  run_loaded ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed ?on_output ?trace loaded

let run_file ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed ?on_output ?trace path =
  let loaded = load_file path in
  run_loaded ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed ?on_output ?trace loaded

let step_count result = result.steps
let trace result = Interaction_net.show_log result.log

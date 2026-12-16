type strategy = First | Random

type run_result = {
  program : Ast.program;
  initial_net : Interaction_net.net;
  final_net : Interaction_net.net;
  root : int;
  log : (string * string) list;
  value : Interaction_net.value;
  types : (string * string) list;
      (** Inferred signature of each top-level function, in declaration order.
          Empty when type checking was disabled. *)
}

let parse_string source = Parser.parse source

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

let parse_file path = read_file path |> parse_string

let pick_for_strategy = function
  | First -> Interaction_net.pick_first
  | Random -> Interaction_net.pick_random

let initialize_random = function
  | Some seed -> Random.init seed
  | None -> Random.self_init ()

(* [type_check] runs the static type checker before compilation (set to
   [false] to bypass it). [allow_undeclared_constructors] keeps the legacy
   unchecked [TDyn] escape hatch for constructors not declared in a [data]
   block. [max_steps] caps the number of interactions the reducer may fire. *)
let run_program ?(type_check = true) ?(allow_undeclared_constructors = false)
    ?max_steps ?(strategy = First) ?seed program =
  initialize_random seed;
  let types =
    if type_check then Type_checker.check ~allow_undeclared_constructors program
    else []
  in
  let compiled = Compiler.compile program in
  let initial_net = compiled.net in
  let final_net, log =
    Interaction_net.run ?max_steps ~rules:compiled.rules
      ~pick:(pick_for_strategy strategy) initial_net
  in
  let value =
    Interaction_net.readback_value final_net
      (Interaction_net.observe_root compiled.root final_net)
  in
  { program; initial_net; final_net; root = compiled.root; log; value; types }

let run_string ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed source =
  let program = parse_string source in
  run_program ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed program

let run_file ?type_check ?allow_undeclared_constructors ?max_steps ?strategy ?seed
    path =
  let program = parse_file path in
  run_program ?type_check ?allow_undeclared_constructors ?max_steps ?strategy
    ?seed program

let step_count result = List.length result.log
let trace result = Interaction_net.show_log result.log

let failf fmt = Printf.ksprintf failwith fmt

let contains haystack needle =
  let n = String.length needle in
  let rec loop i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || loop (i + 1))
  in
  n = 0 || loop 0

let read_case path = Driver.read_file path

(* Fixtures are hand-built, so program comparison ignores the source
   positions attached to definitions and the top-level expression. *)
let dummy_pos = { Ravel_error.line = 0; column = 0 }

let without_positions program =
  let definition (d : Ast.definition) = { d with Ast.pos = dummy_pos } in
  { program with
    Ast.main_pos = dummy_pos;
    Ast.definitions = List.map definition program.Ast.definitions }

let assert_program_equal label expected actual =
  if without_positions expected <> without_positions actual then
    failf "%s: expected %s, got %s" label (Ast.to_string expected)
      (Ast.to_string actual)

let assert_position_equal label expected actual =
  if expected <> actual then
    failf "%s: expected %s, got %s" label
      (Ravel_error.string_of_position expected)
      (Ravel_error.string_of_position actual)

let assert_int_equal label expected actual =
  if expected <> actual then failf "%s: expected %d, got %d" label expected actual

let assert_nat_value_equal label expected actual =
  match Interaction_net.int_of_value_opt actual with
  | Some value -> assert_int_equal label expected value
  | None ->
      failf "%s: expected nat %d, got %s" label expected
        (Interaction_net.value_to_string actual)

let assert_value_string_equal label expected actual =
  let rendered = Interaction_net.value_to_string actual in
  if expected <> rendered then
    failf "%s: expected %s, got %s" label expected rendered

let expect_parse_error label thunk =
  try
    ignore (thunk ());
    failf "%s: expected parse error" label
  with Ravel_error.Parse_error _ -> ()

let compile_error_message label thunk =
  try
    ignore (thunk ());
    failf "%s: expected compile error" label
  with Ravel_error.Compile_error message -> message

let expect_compile_error label expected thunk =
  let message = compile_error_message label thunk in
  if message <> expected then
    failf "%s: expected compile error %S, got %S" label expected message

(* [contains] variants avoid hard-coding generated names such as type-variable
   ids in test expectations. *)
let expect_compile_error_contains label needle thunk =
  let message = compile_error_message label thunk in
  if not (contains message needle) then
    failf "%s: expected compile error containing %S, got %S" label needle message

let expect_runtime_error label needle thunk =
  try
    ignore (thunk ());
    failf "%s: expected runtime error" label
  with
  | Ravel_error.Runtime_error message when contains message needle -> ()
  | Ravel_error.Runtime_error message ->
      failf "%s: expected runtime error containing %S, got %S" label needle
        message

let render_signatures signatures =
  signatures
  |> List.map (fun (name, ty) -> Printf.sprintf "%s : %s" name ty)
  |> String.concat "; "

let assert_signatures label expected actual =
  if expected <> actual then
    failf "%s: expected [%s], got [%s]" label (render_signatures expected)
      (render_signatures actual)

let run_test name thunk =
  try
    thunk ();
    Printf.printf "PASS %s\n" name
  with exn ->
    Printf.eprintf "FAIL %s: %s\n" name (Printexc.to_string exn);
    raise exn

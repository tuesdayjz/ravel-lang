type position = { line : int; column : int }

exception Parse_error of position * string
exception Compile_error of string
exception Runtime_error of string

let string_of_position pos =
  Printf.sprintf "line %d, column %d" pos.line pos.column

let parse_error pos message = raise (Parse_error (pos, message))
let compile_error message = raise (Compile_error message)
let runtime_error message = raise (Runtime_error message)

(* [excerpt source pos] renders the line [pos] points at with a caret below
   the offending column:

     3 | def f(0) = x
       |         ^
*)
let excerpt source pos =
  match List.nth_opt (String.split_on_char '\n' source) (pos.line - 1) with
  | None -> None
  | Some line ->
      let text =
        if String.length line > 0 && line.[String.length line - 1] = '\r' then
          String.sub line 0 (String.length line - 1)
        else line
      in
      let prefix = Printf.sprintf "%d | " pos.line in
      let caret =
        String.make (String.length prefix + max 0 (pos.column - 1)) ' ' ^ "^"
      in
      Some (prefix ^ text ^ "\n" ^ caret)

(* The single place where diagnostics are rendered. [source] enables the
   source excerpt for parse errors; [label] names the input (a file path or
   "<expr>"). Exceptions without a dedicated case are re-raised for the
   generic handlers in [Main]. *)
let report ?source ?label exn =
  let label = Option.value label ~default:"ravel" in
  match exn with
  | Parse_error (pos, message) ->
      Printf.eprintf "%s:%d:%d: parse error: %s\n" label pos.line pos.column
        message;
      Option.iter
        (fun src -> Option.iter prerr_endline (excerpt src pos))
        source;
      exit 1
  | Compile_error message | Runtime_error message ->
      Printf.eprintf "%s: %s\n" label message;
      exit 1
  | exn -> raise exn

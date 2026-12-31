(* Central metadata for built-in operations. Keeping names, types, arities and
   runtime agent symbols in one module keeps the parser, type checker,
   compiler and interaction-net runtime in sync. *)

type t =
  | Add
  | Mul
  | Sub
  | Div
  | Mod
  | Sum_to
  | Eq
  | Neq
  | Lt
  | Leq
  | Gt
  | Geq
  | Print
  | Concat
  | Show_nat
  | Str_eq
  | Str_lt
  | Str_length
  | Str_slice
  | Read_line
  | Read_stdin
  | Read_file
  | Write_file
  | Argc
  | Argv

let all =
  [
    Add;
    Mul;
    Sub;
    Div;
    Mod;
    Sum_to;
    Eq;
    Neq;
    Lt;
    Leq;
    Gt;
    Geq;
    Print;
    Concat;
    Show_nat;
    Str_eq;
    Str_lt;
    Str_length;
    Str_slice;
    Read_line;
    Read_stdin;
    Read_file;
    Write_file;
    Argc;
    Argv;
  ]

let name = function
  | Add -> "add"
  | Mul -> "mul"
  | Sub -> "sub"
  | Div -> "div"
  | Mod -> "mod"
  | Sum_to -> "sum_to"
  | Eq -> "eq"
  | Neq -> "neq"
  | Lt -> "lt"
  | Leq -> "leq"
  | Gt -> "gt"
  | Geq -> "geq"
  | Print -> "print"
  | Concat -> "concat"
  | Show_nat -> "show_nat"
  | Str_eq -> "str_eq"
  | Str_lt -> "str_lt"
  | Str_length -> "str_length"
  | Str_slice -> "str_slice"
  | Read_line -> "read_line"
  | Read_stdin -> "read_stdin"
  | Read_file -> "read_file"
  | Write_file -> "write_file"
  | Argc -> "argc"
  | Argv -> "argv"

let of_name input =
  match input with
  | "nat_sub" -> Some Sub
  | "nat_div" -> Some Div
  | "nat_mod" -> Some Mod
  | "nat_sum_to" -> Some Sum_to
  | "nat_neq" -> Some Neq
  | "nat_leq" -> Some Leq
  | "nat_gt" -> Some Gt
  | "nat_geq" -> Some Geq
  | _ -> List.find_opt (fun prim -> name prim = input) all

let value_symbol prim = "$prim:" ^ name prim

let camel_case text =
  text |> String.split_on_char '_' |> List.map String.capitalize_ascii
  |> String.concat ""

(* Runtime/internal symbols are prefixed with ['$'], which the lexer cannot
   produce, so user constructors never collide with compiler agents. *)
let agent_symbol = function
  | Str_eq -> "$Eq"
  | Str_lt -> "$Lt"
  | prim -> "$" ^ camel_case (name prim)

let arg_types = function
  | Add | Mul | Sub | Div | Mod | Eq | Neq | Lt | Leq | Gt | Geq -> [
      Types.TNat;
      Types.TNat;
    ]
  | Print | Str_length | Read_file -> [ Types.TString ]
  | Concat | Str_eq | Str_lt | Write_file -> [ Types.TString; Types.TString ]
  | Show_nat | Sum_to | Argv -> [ Types.TNat ]
  | Str_slice -> [ Types.TString; Types.TNat; Types.TNat ]
  | Read_line | Read_stdin | Argc -> []

let arity prim = List.length (arg_types prim)

let result_type = function
  | Add | Mul | Sub | Div | Mod | Sum_to | Print | Write_file | Argc
  | Str_length ->
      Types.TNat
  | Eq | Neq | Lt | Leq | Gt | Geq | Str_eq | Str_lt ->
      Types.TAdt ("Bool", [])
  | Concat | Show_nat | Str_slice | Read_line | Read_stdin | Read_file
  | Argv ->
      Types.TString

let is_overloaded_comparison = function
  | Eq | Neq | Lt | Leq | Gt | Geq -> true
  | _ -> false

let uses_world = function
  | Print | Read_line | Read_stdin | Read_file | Write_file -> true
  | _ -> false

let signature prim = Types.TArrow (arg_types prim, result_type prim)

(* Direct calls to comparisons are checked specially by [Type_checker] and
   accept Nat or String operands. As first-class values they use the historic
   monomorphic Nat signature: one polymorphic scheme would admit unsupported
   types such as ADTs and functions, while string comparisons are available
   first-class as [str_eq] and [str_lt]. *)
let scheme prim = Types.Forall ([], signature prim)

(* Central metadata for built-in operations. Keeping names, types, arities and
   runtime agent symbols in one table avoids separate special cases in the
   parser, type checker, compiler and interaction-net runtime. *)

type t =
  | Add
  | Mul
  | Eq
  | Lt
  | Print
  | Concat
  | Show_nat

let all = [ Add; Mul; Eq; Lt; Print; Concat; Show_nat ]

let name = function
  | Add -> "add"
  | Mul -> "mul"
  | Eq -> "eq"
  | Lt -> "lt"
  | Print -> "print"
  | Concat -> "concat"
  | Show_nat -> "show_nat"

let of_name = function
  | "add" -> Some Add
  | "mul" -> Some Mul
  | "eq" -> Some Eq
  | "lt" -> Some Lt
  | "print" -> Some Print
  | "concat" -> Some Concat
  | "show_nat" -> Some Show_nat
  | _ -> None

let agent_symbol = function
  | Add -> "Add"
  | Mul -> "Mul"
  | Eq -> "Eq"
  | Lt -> "Lt"
  | Print -> "Print"
  | Concat -> "Concat"
  | Show_nat -> "ShowNat"

let arity = function
  | Add | Mul | Eq | Lt | Concat -> 2
  | Print | Show_nat -> 1

let result_type = function
  | Add | Mul | Print -> Types.TNat
  | Eq | Lt -> Types.TAdt ("Bool", [])
  | Concat | Show_nat -> Types.TString

let arg_types = function
  | Add | Mul | Eq | Lt -> [ Types.TNat; Types.TNat ]
  | Print -> [ Types.TString ]
  | Concat -> [ Types.TString; Types.TString ]
  | Show_nat -> [ Types.TNat ]

let signature prim =
  Types.TArrow (arg_types prim, result_type prim)

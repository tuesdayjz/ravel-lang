type kind =
  | TInt of int
  | TString of string
  | TIdent of string
  | TImport
  | TData
  | TDef
  | TFun
  | TLet
  | TIn
  | TDup
  | TAs
  | TDrop
  | TSucc
  | TMatch
  | TWith
  | TIf
  | TThen
  | TElse
  | TLParen
  | TRParen
  | TComma
  | TEqual
  | TPipe
  | TArrow
  | TPlus
  | TStar
  | TEqEq
  | TLt
  | TDot
  | TEOF

type t = {
  kind : kind;
  start_pos : Ravel_error.position;
  end_pos : Ravel_error.position;
}

let is_digit c = c >= '0' && c <= '9'

let is_ident_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
  | _ -> false

let is_ident_continue = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' | '0' .. '9' -> true
  | _ -> false

let keyword_or_ident = function
  | "import" -> Token.TImport
  | "data" -> Token.TData
  | "def" -> Token.TDef
  | "fun" -> Token.TFun
  | "let" -> Token.TLet
  | "in" -> Token.TIn
  | "dup" -> Token.TDup
  | "as" -> Token.TAs
  | "drop" -> Token.TDrop
  | "succ" -> Token.TSucc
  | "match" -> Token.TMatch
  | "with" -> Token.TWith
  | "if" -> Token.TIf
  | "then" -> Token.TThen
  | "else" -> Token.TElse
  | name -> Token.TIdent name

let pos line column : Ravel_error.position = { line; column }

let tokenize source =
  let len = String.length source in
  let make kind start_pos end_pos = { Token.kind; start_pos; end_pos } in
  let rec skip i line column =
    if i >= len then (i, line, column)
    else
      match source.[i] with
      | ' ' | '\t' | '\r' -> skip (i + 1) line (column + 1)
      | '\n' -> skip (i + 1) (line + 1) 1
      | '#' -> skip_comment (i + 1) line (column + 1)
      | _ -> (i, line, column)
  and skip_comment i line column =
    if i >= len then (i, line, column)
    else if source.[i] = '\n' then skip i line column
    else skip_comment (i + 1) line (column + 1)
  in
  let rec lex i line column acc =
    let i, line, column = skip i line column in
    if i >= len then
      List.rev (make Token.TEOF (pos line column) (pos line column) :: acc)
    else
      let start_pos = pos line column in
      let single kind =
        lex (i + 1) line (column + 1)
          (make kind start_pos (pos line (column + 1)) :: acc)
      in
      let two_char next kind =
        if i + 1 < len && source.[i + 1] = next then
          Some
            (lex (i + 2) line (column + 2)
               (make kind start_pos (pos line (column + 2)) :: acc))
        else None
      in
      let single_or maybe kind =
        match maybe with Some result -> result | None -> single kind
      in
      match source.[i] with
      | '(' -> single Token.TLParen
      | ')' -> single Token.TRParen
      | ',' -> single Token.TComma
      | '|' -> single_or (two_char '|' Token.TOr) Token.TPipe
      | '.' -> single Token.TDot
      | '+' -> single Token.TPlus
      | '-' -> single_or (two_char '>' Token.TArrow) Token.TMinus
      | '*' -> single Token.TStar
      | '/' -> single Token.TSlash
      | '%' -> single Token.TPercent
      | '<' -> single_or (two_char '=' Token.TLe) Token.TLt
      | '>' -> single_or (two_char '=' Token.TGe) Token.TGt
      | '!' -> (
          match two_char '=' Token.TNeq with
          | Some result -> result
          | None ->
              Ravel_error.parse_error start_pos "unexpected character '!'")
      | '&' -> (
          match two_char '&' Token.TAnd with
          | Some result -> result
          | None ->
              Ravel_error.parse_error start_pos
                "unexpected character '&'; use '&&' for logical and")
      | '=' -> single_or (two_char '=' Token.TEqEq) Token.TEqual
      | '"' ->
          let buffer = Buffer.create 16 in
          let j = ref (i + 1) in
          let col = ref (column + 1) in
          let rec read_string () =
            if !j >= len then
              Ravel_error.parse_error start_pos
                "unterminated string literal"
            else
              match source.[!j] with
              | '"' ->
                  incr j;
                  incr col
              | '\\' ->
                  if !j + 1 >= len then
                    Ravel_error.parse_error start_pos
                      "unterminated string escape";
                  let escaped = source.[!j + 1] in
                  let char =
                    match escaped with
                    | 'n' -> '\n'
                    | 't' -> '\t'
                    | 'r' -> '\r'
                    | '\\' -> '\\'
                    | '"' -> '"'
                    | '0' -> '\000'
                    | c -> c
                  in
                  Buffer.add_char buffer char;
                  j := !j + 2;
                  col := !col + 2;
                  read_string ()
              | '\n' ->
                  Buffer.add_char buffer '\n';
                  incr j;
                  col := 1;
                  read_string ()
              | c ->
                  Buffer.add_char buffer c;
                  incr j;
                  incr col;
                  read_string ()
          in
          read_string ();
          let text = Buffer.contents buffer in
          lex !j line !col
            (make (Token.TString text) start_pos (pos line !col) :: acc)
      | c when is_digit c ->
          let j = ref i in
          let col = ref column in
          while !j < len && is_digit source.[!j] do
            incr j;
            incr col
          done;
          let text = String.sub source i (!j - i) in
          let value =
            try int_of_string text
            with Failure _ ->
              Ravel_error.parse_error start_pos
                (Printf.sprintf "integer literal '%s' is out of range" text)
          in
          lex !j line !col
            (make (Token.TInt value) start_pos (pos line !col) :: acc)
      | c when is_ident_start c ->
          let j = ref i in
          let col = ref column in
          while !j < len && is_ident_continue source.[!j] do
            incr j;
            incr col
          done;
          let text = String.sub source i (!j - i) in
          lex !j line !col
            (make (keyword_or_ident text) start_pos (pos line !col) :: acc)
      | c ->
          Ravel_error.parse_error start_pos
            (Printf.sprintf "unexpected character %C" c)
  in
  lex 0 1 1 []

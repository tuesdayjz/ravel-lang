module PortMap = Map.Make (struct
  type t = int * int

  let compare = compare
end)

module IntMap = Map.Make (Int)

(* Persistent order-statistic treap for active pairs.  Besides the usual
   insert/remove/minimum operations it supports O(log W) selection by rank,
   which lets the random scheduler pick a uniformly random active pair without
   copying or scanning the whole set on every step. *)
module PairSet = struct
  type key = int * int

  type t =
    | Empty
    | Node of key * int * t * t * int

  let empty = Empty

  let size = function Empty -> 0 | Node (_, _, _, _, size) -> size

  let priority (a, b) =
    let x = (a * 73856093) lxor (b * 19349663) in
    let x = x lxor (x lsr 16) in
    let x = x * 0x7feb352d in
    let x = x lxor (x lsr 15) in
    x land max_int

  let rec mem key = function
    | Empty -> false
    | Node (k, _, left, right, _) ->
        if key = k then true
        else if key < k then mem key left
        else mem key right

  let rotate_right = function
    | Node (k, p, Node (lk, lp, ll, lr, _), r, _) ->
        let right = Node (k, p, lr, r, 1 + size lr + size r) in
        Node (lk, lp, ll, right, 1 + size ll + size right)
    | t -> t

  let rotate_left = function
    | Node (k, p, l, Node (rk, rp, rl, rr, _), _) ->
        let left = Node (k, p, l, rl, 1 + size l + size rl) in
        Node (rk, rp, left, rr, 1 + size left + size rr)
    | t -> t

  let rec add key = function
    | Empty -> Node (key, priority key, Empty, Empty, 1)
    | Node (k, p, left, right, _) as t ->
        if key = k then t
        else if key < k then
          let left' = add key left in
          let t' = Node (k, p, left', right, 1 + size left' + size right) in
          if priority (match left' with Node (k', _, _, _, _) -> k' | Empty -> assert false)
             < p
          then rotate_right t'
          else t'
        else
          let right' = add key right in
          let t' = Node (k, p, left, right', 1 + size left + size right') in
          if priority (match right' with Node (k', _, _, _, _) -> k' | Empty -> assert false)
             < p
          then rotate_left t'
          else t'

  let rec merge left right =
    match (left, right) with
    | Empty, t | t, Empty -> t
    | Node (lk, lp, ll, lr, _), Node (rk, rp, rl, rr, _) ->
        if lp < rp then
          let merged = merge lr right in
          Node (lk, lp, ll, merged, 1 + size ll + size merged)
        else
          let merged = merge left rl in
          Node (rk, rp, merged, rr, 1 + size merged + size rr)

  let rec remove key = function
    | Empty -> Empty
    | Node (k, p, left, right, _) ->
        if key < k then
          let left' = remove key left in
          Node (k, p, left', right, 1 + size left' + size right)
        else if key > k then
          let right' = remove key right in
          Node (k, p, left, right', 1 + size left + size right')
        else merge left right

  let rec min_elt_opt = function
    | Empty -> None
    | Node (k, _, Empty, _, _) -> Some k
    | Node (_, _, left, _, _) -> min_elt_opt left

  let rec kth index = function
    | Empty -> invalid_arg "PairSet.kth"
    | Node (k, _, left, right, _) ->
        let left_size = size left in
        if index < left_size then kth index left
        else if index = left_size then k
        else kth (index - left_size - 1) right

  let rec fold f t acc =
    match t with
    | Empty -> acc
    | Node (k, _, left, right, _) ->
        let acc = fold f left acc in
        let acc = f k acc in
        fold f right acc

  let elements t = List.rev (fold (fun k acc -> k :: acc) t [])

  let cardinal = size
end
type port = int * int

type dup_label = int

type agent_identity = Named of string | Dup of dup_label

type agent_payload =
  | PNone
  | PNat of int
  | PString of string
  | PStringInt of string * int

type agent = { symbol : agent_identity; arity : int; payload : agent_payload }

type value =
  | VConstr of string * value list
  | VNat of int
  | VString of string

type net = {
  agents : agent IntMap.t;
  wires : port PortMap.t;
  active : PairSet.t;
  output : string list; (** printed chunks, stored in reverse order *)
  output_committed : int; (** number of printed chunks emitted so far *)
  next_id : int;
  next_dup_label : dup_label;
}

let empty_net =
  {
    agents = IntMap.empty;
    wires = PortMap.empty;
    active = PairSet.empty;
    output = [];
    output_committed = 0;
    next_id = 0;
    next_dup_label = 0;
  }

let world_symbol = "$World"
let era_symbol = "$Era"
let root_symbol = "$Root"
let dup_symbol = "$Dup"

let program_arguments = ref []

let set_program_arguments args = program_arguments := args

let read_line_text () =
  try input_line stdin with End_of_file -> ""

let read_stdin_text () =
  let buffer = Buffer.create 256 in
  (try
     while true do
       Buffer.add_char buffer (input_char stdin)
     done
   with End_of_file -> ());
  Buffer.contents buffer

let read_file_text path =
  try
    let ch = open_in_bin path in
    try
      let len = in_channel_length ch in
      let text = really_input_string ch len in
      close_in ch;
      text
    with exn ->
      close_in_noerr ch;
      raise exn
  with Sys_error message ->
    Ravel_error.runtime_error (Printf.sprintf "cannot read file '%s': %s" path message)

let write_file_text path text =
  try
    let ch = open_out_bin path in
    try
      output_string ch text;
      close_out ch
    with exn ->
      close_out_noerr ch;
      raise exn
  with Sys_error message ->
    Ravel_error.runtime_error (Printf.sprintf "cannot write file '%s': %s" path message)

let emit_output text net =
  {
    net with
    output = text :: net.output;
    output_committed = net.output_committed + 1;
  }

let canonical_pair a b = if a < b then (a, b) else (b, a)

let active_pair_for_port net ((aid, slot) as port) =
  if slot <> 0 then None
  else
    match PortMap.find_opt port net.wires with
    | Some (bid, 0) when aid <> bid -> Some (canonical_pair aid bid)
    | _ -> None

let add_agent ?(payload = PNone) symbol arity net =
  if arity < 0 then invalid_arg "agent arity must be non-negative";
  let id = net.next_id in
  let net =
    {
      net with
      agents = IntMap.add id { symbol; arity; payload } net.agents;
      next_id = id + 1;
    }
  in
  (id, net)

let fresh_dup_label net =
  let label = net.next_dup_label in
  (label, { net with next_dup_label = label + 1 })

let new_labeled_dup_agent label net =
  if label < 0 then invalid_arg "duplicator label must be non-negative";
  let net =
    if label < net.next_dup_label then net
    else { net with next_dup_label = label + 1 }
  in
  add_agent (Dup label) 2 net

let new_dup_agent net =
  let label, net = fresh_dup_label net in
  new_labeled_dup_agent label net

(* Short aliases intended for compiler code. *)
let new_dup = new_dup_agent
let new_labeled_dup = new_labeled_dup_agent

let new_agent ?(payload = PNone) symbol arity net =
  if symbol = dup_symbol then
    if arity = 2 then new_dup_agent net
    else invalid_arg "new_agent: Dup always has arity 2; use new_dup_agent"
  else add_agent ~payload (Named symbol) arity net

let new_nat n net =
  if n < 0 then invalid_arg "new_nat expects a non-negative integer";
  new_agent ~payload:(PNat n) "Nat" 0 net

let new_string text net = new_agent ~payload:(PString text) "String" 0 net

let connect p1 p2 net =
  let active = net.active in
  let active =
    match active_pair_for_port net p1 with
    | Some pair -> PairSet.remove pair active
    | None -> active
  in
  let active =
    match active_pair_for_port net p2 with
    | Some pair -> PairSet.remove pair active
    | None -> active
  in
  let active =
    match (p1, p2) with
    | (a, 0), (b, 0) when a <> b -> PairSet.add (canonical_pair a b) active
    | _ -> active
  in
  {
    net with
    wires = net.wires |> PortMap.add p1 p2 |> PortMap.add p2 p1;
    active;
  }

let remove_agent id net =
  let a = IntMap.find id net.agents in
  let active =
    match PortMap.find_opt (id, 0) net.wires with
    | Some (other, 0) when other <> id ->
        PairSet.remove (canonical_pair id other) net.active
    | _ -> net.active
  in
  let wires =
    List.fold_left
      (fun w slot -> PortMap.remove (id, slot) w)
      net.wires
      (List.init (a.arity + 1) Fun.id)
  in
  { net with agents = IntMap.remove id net.agents; wires; active }

type rule = agent -> agent -> port list -> port list -> net -> net

type rulebook = {
  ordinary_rules : (string * string, rule) Hashtbl.t;
  value_symbols : (string, int) Hashtbl.t;
}

let create_rulebook () : rulebook =
  { ordinary_rules = Hashtbl.create 64; value_symbols = Hashtbl.create 64 }

let def_rule rules s1 s2 (f : rule) =
  if s1 = dup_symbol || s2 = dup_symbol then
    invalid_arg
      "def_rule: Dup is runtime-labeled; use install_value_rules for structural duplication";
  Hashtbl.replace rules.ordinary_rules (s1, s2) f;
  if s1 <> s2 then
    Hashtbl.replace rules.ordinary_rules (s2, s1) (fun a b ifc1 ifc2 net ->
        f b a ifc2 ifc1 net)

let erase_port port net =
  let e, net = new_agent era_symbol 0 net in
  connect (e, 0) port net

let install_value_rules rules name arity =
  if name = dup_symbol then
    invalid_arg "install_value_rules: Dup is reserved for runtime duplicators";
  if arity < 0 then invalid_arg "install_value_rules: arity must be non-negative";
  (match Hashtbl.find_opt rules.value_symbols name with
  | Some registered_arity when registered_arity <> arity ->
      invalid_arg
        (Printf.sprintf
           "install_value_rules: %s was already registered with arity %d (not %d)"
           name registered_arity arity)
  | _ -> Hashtbl.replace rules.value_symbols name arity);
  def_rule rules name era_symbol (fun _value _era ifcValue _ifcEra net ->
      List.fold_left (fun net field -> erase_port field net) net ifcValue)

let install_constructor_rules = install_value_rules
let register_value_symbol = install_value_rules

let max_nat = max_int

let checked_add a b =
  if a < 0 || b < 0 then invalid_arg "checked_add: negative natural";
  if a > max_nat - b then
    Ravel_error.runtime_error "natural overflow in addition";
  a + b

let checked_mul a b =
  if a < 0 || b < 0 then invalid_arg "checked_mul: negative natural";
  if a <> 0 && b > max_nat / a then
    Ravel_error.runtime_error "natural overflow in multiplication";
  a * b

let new_bool value net =
  new_agent (if value then "True" else "False") 0 net

let finish_world_effect make_result result world_out net =
  let result_agent, net = make_result net in
  let world, net = new_agent world_symbol 0 net in
  net |> connect (result_agent, 0) result |> connect (world, 0) world_out

let start_world_wait wait_symbol payload result world_in world_out net =
  let wait, net = new_agent ~payload wait_symbol 2 net in
  net |> connect (wait, 0) world_in
  |> connect (wait, 1) result
  |> connect (wait, 2) world_out

let install_arithmetic_rules rules =
  def_rule rules "Nat" "$Succ" (fun nat _succ ifcNat ifcSucc net ->
      match (nat.payload, ifcNat, ifcSucc) with
      | PNat n, [], [ result ] ->
          let result_agent, net = new_nat (checked_add n 1) net in
          connect (result_agent, 0) result net
      | _ -> assert false);
  let install_binary_nat symbol pending_symbol ~on_zero compute =
    def_rule rules "Nat" symbol (fun nat _op ifcNat ifcOp net ->
        match (nat.payload, ifcNat, ifcOp) with
        | PNat n, [], [ rhs; result ] ->
            if n = 0 then on_zero rhs result net
            else
              let pending, net =
                new_agent ~payload:(PNat n) pending_symbol 1 net
              in
              net |> connect (pending, 0) rhs |> connect (pending, 1) result
        | _ -> assert false);
    def_rule rules "Nat" pending_symbol
      (fun nat pending ifcNat ifcPending net ->
        match (nat.payload, pending.payload, ifcNat, ifcPending) with
        | PNat second, PNat first, [], [ result ] ->
            let result_agent, net = new_nat (compute first second) net in
            connect (result_agent, 0) result net
        | _ -> assert false)
  in
  let zero_short_circuit rhs result net =
    let zero, net = new_nat 0 net in
    let net = connect (zero, 0) result net in
    erase_port rhs net
  in
  let passthrough_zero rhs result net = connect rhs result net in
  install_binary_nat "$Add" "$AddConst" ~on_zero:passthrough_zero checked_add;
  install_binary_nat "$Mul" "$MulConst" ~on_zero:zero_short_circuit
    (fun first second -> checked_mul first second);
  install_binary_nat "$Sub" "$SubConst" ~on_zero:zero_short_circuit
    (fun first second -> if first > second then first - second else 0);
  install_binary_nat "$Div" "$DivConst" ~on_zero:zero_short_circuit
    (fun first second -> if second = 0 then 0 else first / second);
  install_binary_nat "$Mod" "$ModConst" ~on_zero:zero_short_circuit
    (fun first second -> if second = 0 then 0 else first mod second);
  def_rule rules "Nat" "$SumTo" (fun nat _op ifcNat ifcOp net ->
      match (nat.payload, ifcNat, ifcOp) with
      | PNat n, [], [ result ] ->
          let sum =
            if n mod 2 = 0 then checked_mul (n / 2) (checked_add n 1)
            else checked_mul n ((n + 1) / 2)
          in
          let result_agent, net = new_nat sum net in
          connect (result_agent, 0) result net
      | _ -> assert false)

let install_comparison_rules rules =
  let install_nat symbol predicate =
    let op_symbol = "$" ^ symbol in
    let pending_symbol = op_symbol ^ "Const" in
    def_rule rules "Nat" op_symbol (fun nat _op ifcNat ifcOp net ->
        match (nat.payload, ifcNat, ifcOp) with
        | PNat n, [], [ rhs; result ] ->
            let pending, net =
              new_agent ~payload:(PNat n) pending_symbol 1 net
            in
            net |> connect (pending, 0) rhs |> connect (pending, 1) result
        | _ -> assert false);
    def_rule rules "Nat" pending_symbol
      (fun nat pending ifcNat ifcPending net ->
        match (nat.payload, pending.payload, ifcNat, ifcPending) with
        | PNat second, PNat first, [], [ result ] ->
            let bool, net = new_bool (predicate first second) net in
            connect (bool, 0) result net
        | _ -> assert false)
  in
  let install_string symbol predicate =
    let op_symbol = "$" ^ symbol in
    let pending_symbol = op_symbol ^ "Const" in
    def_rule rules "String" op_symbol (fun string _op ifcString ifcOp net ->
        match (string.payload, ifcString, ifcOp) with
        | PString first, [], [ rhs; result ] ->
            let pending, net =
              new_agent ~payload:(PString first) pending_symbol 1 net
            in
            net |> connect (pending, 0) rhs |> connect (pending, 1) result
        | _ -> assert false);
    def_rule rules "String" pending_symbol
      (fun string pending ifcString ifcPending net ->
        match (string.payload, pending.payload, ifcString, ifcPending) with
        | PString second, PString first, [], [ result ] ->
            let bool, net = new_bool (predicate first second) net in
            connect (bool, 0) result net
        | _ -> assert false)
  in
  let comparisons =
    [
      ("Eq", ( = ));
      ("Neq", ( <> ));
      ("Lt", ( < ));
      ("Leq", ( <= ));
      ("Gt", ( > ));
      ("Geq", ( >= ));
    ]
  in
  List.iter (fun (symbol, predicate) -> install_nat symbol predicate) comparisons;
  List.iter
    (fun (symbol, predicate) -> install_string symbol predicate)
    comparisons

let install_string_rules rules =
  def_rule rules "Nat" "$ShowNat" (fun nat _show ifcNat ifcShow net ->
      match (nat.payload, ifcNat, ifcShow) with
      | PNat n, [], [ result ] ->
          let string, net = new_string (string_of_int n) net in
          connect (string, 0) result net
      | _ -> assert false);
  def_rule rules "String" "$Concat" (fun string _concat ifcString ifcConcat net ->
      match (string.payload, ifcString, ifcConcat) with
      | PString prefix, [], [ rhs; result ] ->
          let pending, net =
            new_agent ~payload:(PString prefix) "$ConcatConst" 1 net
          in
          net |> connect (pending, 0) rhs |> connect (pending, 1) result
      | _ -> assert false);
  def_rule rules "String" "$ConcatConst"
    (fun string pending ifcString ifcPending net ->
      match (string.payload, pending.payload, ifcString, ifcPending) with
      | PString suffix, PString prefix, [], [ result ] ->
          let string, net = new_string (prefix ^ suffix) net in
          connect (string, 0) result net
      | _ -> assert false);
  def_rule rules "String" "$StrLength"
    (fun string _op ifcString ifcOp net ->
      match (string.payload, ifcString, ifcOp) with
      | PString text, [], [ result ] ->
          let n, net = new_nat (String.length text) net in
          connect (n, 0) result net
      | _ -> assert false);
  def_rule rules "String" "$StrSlice"
    (fun string _op ifcString ifcOp net ->
      match (string.payload, ifcString, ifcOp) with
      | PString text, [], [ start; stop; result ] ->
          let pending, net =
            new_agent ~payload:(PString text) "$StrSliceStart" 2 net
          in
          net |> connect (pending, 0) start |> connect (pending, 1) stop
          |> connect (pending, 2) result
      | _ -> assert false);
  def_rule rules "Nat" "$StrSliceStart"
    (fun nat pending ifcNat ifcPending net ->
      match (nat.payload, pending.payload, ifcNat, ifcPending) with
      | PNat start, PString text, [], [ stop; result ] ->
          let pending, net =
            new_agent ~payload:(PStringInt (text, start)) "$StrSliceStop" 1 net
          in
          net |> connect (pending, 0) stop |> connect (pending, 1) result
      | _ -> assert false);
  def_rule rules "Nat" "$StrSliceStop"
    (fun nat pending ifcNat ifcPending net ->
      match (nat.payload, pending.payload, ifcNat, ifcPending) with
      | PNat stop, PStringInt (text, start), [], [ result ] ->
          let length = String.length text in
          let start = max 0 (min start length) in
          let stop = max 0 (min stop length) in
          let sliced =
            if stop <= start then "" else String.sub text start (stop - start)
          in
          let string, net = new_string sliced net in
          connect (string, 0) result net
      | _ -> assert false)

let install_io_rules rules =
  def_rule rules "String" "$Print" (fun string _print ifcString ifcPrint net ->
      match (string.payload, ifcString, ifcPrint) with
      | PString text, [], [ result; world_in; world_out ] ->
          start_world_wait "$PrintWait" (PString text) result world_in world_out
            net
      | _ -> assert false);
  def_rule rules world_symbol "$PrintWait"
    (fun _world wait ifcWorld ifcWait net ->
      match (wait.payload, ifcWorld, ifcWait) with
      | PString text, [], [ result; world_out ] ->
          let net = emit_output text net in
          finish_world_effect (new_nat 0) result world_out net
      | _ -> assert false);
  let install_nullary_read op_symbol wait_symbol read_text =
    def_rule rules "$nullary" op_symbol
      (fun _trigger _op ifcTrigger ifcOp net ->
        match (ifcTrigger, ifcOp) with
        | [], [ result; world_in; world_out ] ->
            start_world_wait wait_symbol PNone result world_in world_out net
        | _ -> assert false);
    def_rule rules world_symbol wait_symbol
      (fun _world _pending ifcWorld ifcPending net ->
        match (ifcWorld, ifcPending) with
        | [], [ result; world_out ] ->
            finish_world_effect (new_string (read_text ())) result world_out net
        | _ -> assert false)
  in
  install_nullary_read "$ReadLine" "$ReadLineWait" read_line_text;
  install_nullary_read "$ReadStdin" "$ReadStdinWait" read_stdin_text;
  def_rule rules "$nullary" "$Argc" (fun _trigger _op ifcTrigger ifcOp net ->
      match (ifcTrigger, ifcOp) with
      | [], [ result ] ->
          let n, net = new_nat (List.length !program_arguments) net in
          connect (n, 0) result net
      | _ -> assert false);
  def_rule rules "String" "$ReadFile"
    (fun string _op ifcString ifcOp net ->
      match (string.payload, ifcString, ifcOp) with
      | PString path, [], [ result; world_in; world_out ] ->
          start_world_wait "$ReadFileWait" (PString path) result world_in
            world_out net
      | _ -> assert false);
  def_rule rules world_symbol "$ReadFileWait"
    (fun _world pending ifcWorld ifcPending net ->
      match (pending.payload, ifcWorld, ifcPending) with
      | PString path, [], [ result; world_out ] ->
          let text = read_file_text path in
          finish_world_effect (new_string text) result world_out net
      | _ -> assert false);
  def_rule rules "String" "$WriteFile"
    (fun string _op ifcString ifcOp net ->
      match (string.payload, ifcString, ifcOp) with
      | PString path, [], [ content; result; world_in; world_out ] ->
          let pending, net =
            new_agent ~payload:(PString path) "$WriteFileWait" 3 net
          in
          net
          |> connect (pending, 0) world_in
          |> connect (pending, 1) content
          |> connect (pending, 2) result
          |> connect (pending, 3) world_out
      | _ -> assert false);
  def_rule rules world_symbol "$WriteFileWait"
    (fun _world pending ifcWorld ifcPending net ->
      match (ifcWorld, ifcPending) with
      | [], [ content; result; world_out ] ->
          let pending, net =
            new_agent ~payload:pending.payload "$WriteFileConst" 2 net
          in
          net
          |> connect (pending, 0) content
          |> connect (pending, 1) result
          |> connect (pending, 2) world_out
      | _ -> assert false);
  def_rule rules "String" "$WriteFileConst"
    (fun string pending ifcString ifcPending net ->
      match (string.payload, pending.payload, ifcString, ifcPending) with
      | PString content, PString path, [], [ result; world_out ] ->
          write_file_text path content;
          finish_world_effect (new_nat 0) result world_out net
      | _ -> assert false);
  def_rule rules "Nat" "$Argv" (fun nat _op ifcNat ifcOp net ->
      match (nat.payload, ifcNat, ifcOp) with
      | PNat index, [], [ result ] ->
          let args = !program_arguments in
          let text =
            if index >= 0 && index < List.length args then List.nth args index
            else ""
          in
          let string, net = new_string text net in
          connect (string, 0) result net
      | _ -> assert false)

let install_builtin_rules rules =
  List.iter
    (fun name -> install_value_rules rules name 0)
    [ "Nat"; "String"; "True"; "False"; world_symbol ];
  install_arithmetic_rules rules;
  install_comparison_rules rules;
  install_string_rules rules;
  install_io_rules rules

let base_rulebook () =
  let rules = create_rulebook () in
  install_builtin_rules rules;
  rules

let structural_dup_rule name arity payload label ifcValue ifcDup net =
  match ifcDup with
  | [ o1; o2 ] ->
      if List.length ifcValue <> arity then
        failwith
          (Printf.sprintf
             "registered value %s/%d encountered with %d auxiliary ports" name
             arity (List.length ifcValue));
      let v1, net = new_agent ~payload name arity net in
      let v2, net = new_agent ~payload name arity net in
      let net = net |> connect (v1, 0) o1 |> connect (v2, 0) o2 in
      let rec duplicate_fields slot fields net =
        match fields with
        | [] -> net
        | field :: rest ->
            let dup, net = new_labeled_dup_agent label net in
            let net =
              net
              |> connect (dup, 0) field
              |> connect (dup, 1) (v1, slot)
              |> connect (dup, 2) (v2, slot)
            in
            duplicate_fields (slot + 1) rest net
      in
      duplicate_fields 1 ifcValue net
  | _ -> assert false

let annihilate_dups _a _b ifc1 ifc2 net =
  match (ifc1, ifc2) with
  | [ x1; x2 ], [ y1; y2 ] -> net |> connect x1 y1 |> connect x2 y2
  | _ -> assert false

let commute_dups label1 label2 _a _b ifc1 ifc2 net =
  match (ifc1, ifc2) with
  | [ x1; x2 ], [ y1; y2 ] ->
      let across_x1, net = new_labeled_dup_agent label2 net in
      let across_x2, net = new_labeled_dup_agent label2 net in
      let across_y1, net = new_labeled_dup_agent label1 net in
      let across_y2, net = new_labeled_dup_agent label1 net in
      net
      |> connect (across_x1, 0) x1
      |> connect (across_x2, 0) x2
      |> connect (across_y1, 0) y1
      |> connect (across_y2, 0) y2
      |> connect (across_x1, 1) (across_y1, 1)
      |> connect (across_x1, 2) (across_y2, 1)
      |> connect (across_x2, 1) (across_y1, 2)
      |> connect (across_x2, 2) (across_y2, 2)
  | _ -> assert false

let string_of_agent_identity = function
  | Named name -> name
  | Dup label -> Printf.sprintf "Dup[%d]" label

let dynamic_rule rules a b =
  match (a.symbol, b.symbol) with
  | Named s1, Named s2 -> Hashtbl.find_opt rules.ordinary_rules (s1, s2)
  | Named name, Dup label -> (
      match Hashtbl.find_opt rules.value_symbols name with
      | Some arity ->
          Some
            (fun value _dup ifcValue ifcDup net ->
              structural_dup_rule name arity value.payload label ifcValue
                ifcDup net)
      | None -> None)
  | Dup label, Named name -> (
      match Hashtbl.find_opt rules.value_symbols name with
      | Some arity ->
          Some
            (fun _dup value ifcDup ifcValue net ->
              structural_dup_rule name arity value.payload label ifcValue
                ifcDup net)
      | None -> None)
  | Dup label1, Dup label2 ->
      if label1 = label2 then Some annihilate_dups
      else Some (commute_dups label1 label2)

let display_symbol name =
  if String.length name >= 10 && String.sub name 0 10 = "$function:" then
    "<function>"
  else if String.length name >= 9 && String.sub name 0 9 = "$closure:" then
    "<function>"
  else if String.length name >= 6 && String.sub name 0 6 = "$prim:" then
    "<function>"
  else if String.length name >= 5 && String.sub name 0 5 = "$apply" then
    "<function>"
  else if String.length name > 0 && name.[0] = '$' then "<internal>"
  else name

type strategy = First | Random

let find_all_active_pairs net = PairSet.elements net.active

let pick_first pairs = List.hd pairs
let pick_random pairs = List.nth pairs (Random.int (List.length pairs))

let usable_rule rules a b = dynamic_rule rules a b

(* Deterministic scheduling takes the least active pair. Pairs with no rule
   are permanently stuck for a fixed rulebook, so they are dropped from the
   active set as they are encountered. This keeps each successful step
   O(log W) instead of scanning all W active pairs. *)
let choose_deterministic ~rules net =
  let rec loop net =
    match PairSet.min_elt_opt net.active with
    | None -> (net, None)
    | Some ((a1, b1) as pair) ->
        let a = IntMap.find a1 net.agents in
        let b = IntMap.find b1 net.agents in
        (match usable_rule rules a b with
        | None -> loop { net with active = PairSet.remove pair net.active }
        | Some rule -> (net, Some (a1, b1, a, b, rule)))
  in
  loop net

let rec choose_random ~rules net =
  let size = PairSet.cardinal net.active in
  if size = 0 then (net, None)
  else
    let pair = PairSet.kth (Random.int size) net.active in
    let a1, b1 = pair in
    let a = IntMap.find a1 net.agents in
    let b = IntMap.find b1 net.agents in
    match usable_rule rules a b with
    | Some rule -> (net, Some (a1, b1, a, b, rule))
    | None ->
        (* Inert pairs are permanent for a fixed rulebook; drop them lazily
           just like the deterministic scheduler. *)
        choose_random ~rules
          { net with active = PairSet.remove pair net.active }

let choose_step ~rules ~strategy net =
  match strategy with
  | First -> choose_deterministic ~rules net
  | Random -> choose_random ~rules net

let fire_choice ?(record_log = true) net (a1, b1, a, b, rule) =
  let lookup aid slot =
    match PortMap.find_opt (aid, slot) net.wires with
    | Some p -> p
    | None ->
        failwith
          (Printf.sprintf "fire_choice: missing interface port (%d,%d) for %s arity %d (pair %d,%d)"
             aid slot (display_symbol (string_of_agent_identity (if aid = a1 then a.symbol else b.symbol)))
             (if aid = a1 then a.arity else b.arity) a1 b1)
  in
  let ifc1 = List.init a.arity (fun i -> lookup a1 (i + 1)) in
  let ifc2 = List.init b.arity (fun i -> lookup b1 (i + 1)) in
  let net = remove_agent a1 net in
  let net = remove_agent b1 net in
  let net = rule a b ifc1 ifc2 net in
  let fired =
    if record_log then
      Some
        ( display_symbol (string_of_agent_identity a.symbol),
          display_symbol (string_of_agent_identity b.symbol) )
    else None
  in
  (net, fired)

let step ~rules ~strategy net =
  let net, choice = choose_step ~rules ~strategy net in
  match choice with
  | None -> None
  | Some choice ->
      let net, fired = fire_choice net choice in
      (match fired with
      | Some fired -> Some (net, fired)
      | None -> assert false)

let take_front count items =
  let rec loop remaining acc = function
    | _ when remaining = 0 -> List.rev acc
    | [] -> List.rev acc
    | item :: rest -> loop (remaining - 1) (item :: acc) rest
  in
  loop count [] items

let run ?(record_log = false) ?max_steps ?on_output ~rules ~strategy net =
  let steps = ref 0 in
  let emitted = ref net.output_committed in
  let notify_output net' =
    match on_output with
    | None -> ()
    | Some callback ->
        let diff = net'.output_committed - !emitted in
        if diff > 0 then
          List.iter callback (List.rev (take_front diff net'.output));
        emitted := net'.output_committed
  in
  let rec loop net log =
    let net, choice = choose_step ~rules ~strategy net in
    match choice with
    | None -> (net, !steps, List.rev log)
    | Some choice -> (
        match max_steps with
        | Some limit when !steps >= limit ->
            Ravel_error.runtime_error
              (Printf.sprintf
                 "step limit exceeded: reduction needs more than %d interaction(s)"
                 limit)
        | _ ->
            let net', fired =
              fire_choice ~record_log net choice
            in
            incr steps;
            notify_output net';
            let log =
              match (record_log, fired) with
              | true, Some fired -> fired :: log
              | _ -> log
            in
            loop net' log)
  in
  loop net []

let show_log log =
  log
  |> List.rev_map (fun (left, right) -> left ^ "><" ^ right)
  |> List.rev |> String.concat ", "

let build_num n net =
  if n < 0 then invalid_arg "build_num expects a natural number"
  else new_nat n net

let readback_value net port =
  let tasks = ref [ `Read port ] in
  let values = ref [] in
  let push_reads aid arity =
    for index = arity - 1 downto 0 do
      let field_port = PortMap.find (aid, index + 1) net.wires in
      tasks := `Read field_port :: !tasks
    done
  in
  let take_values count =
    let rec loop remaining acc =
      if remaining = 0 then acc
      else
        match !values with
        | value :: rest ->
            values := rest;
            loop (remaining - 1) (value :: acc)
        | [] -> failwith "readback: malformed constructor"
    in
    loop count []
  in
  while !tasks <> [] do
    match !tasks with
    | [] -> ()
    | task :: rest -> (
        tasks := rest;
        match task with
        | `Read (aid, slot) ->
            if slot <> 0 then failwith "readback expects a principal port";
            let a = IntMap.find aid net.agents in
            (match (a.symbol, a.payload) with
            | Named "Nat", PNat n -> values := VNat n :: !values
            | Named "String", PString text -> values := VString text :: !values
            | _ ->
                let name =
                  display_symbol (string_of_agent_identity a.symbol)
                in
                tasks := `Build (name, a.arity) :: !tasks;
                push_reads aid a.arity)
        | `Build (name, arity) ->
            let fields = take_values arity in
            values := VConstr (name, fields) :: !values)
  done;
  match !values with
  | [ value ] -> value
  | _ -> failwith "readback: malformed value net"

let int_of_value_opt = function
  | VNat n -> Some n
  | VString _ -> None
  | VConstr ("Z", []) -> Some 0
  | (VConstr ("S", _) as value) ->
      (* Tail recursion keeps deep legacy unary naturals stack-safe. *)
      let rec loop acc = function
        | VConstr ("S", [ inner ]) -> loop (acc + 1) inner
        | VConstr ("Z", []) -> Some acc
        | _ -> None
      in
      loop 0 value
  | VConstr _ -> None

let value_to_string value =
  let buffer = Buffer.create 64 in
  let tasks = ref [ `Val value ] in
  let push_field_tasks fields =
    let rec build = function
      | [] -> [ `Text ")" ]
      | [ field ] -> [ `Val field; `Text ")" ]
      | field :: rest -> `Val field :: `Text ", " :: build rest
    in
    tasks := build fields @ !tasks
  in
  while !tasks <> [] do
    match !tasks with
    | [] -> ()
    | task :: rest -> (
        tasks := rest;
        match task with
        | `Text text -> Buffer.add_string buffer text
        | `Val v -> (
            match v with
            | VNat n -> Buffer.add_string buffer (string_of_int n)
            | VString text -> Buffer.add_string buffer text
            | VConstr (name, []) -> Buffer.add_string buffer name
            | VConstr (name, fields) ->
                Buffer.add_string buffer name;
                Buffer.add_char buffer '(';
                push_field_tasks fields))
  done;
  Buffer.contents buffer

let readback net port =
  match int_of_value_opt (readback_value net port) with
  | Some n -> n
  | None -> failwith "readback: normal form is not a nat"

let make_root net = new_agent root_symbol 1 net

let attach_root port net =
  let root, net = make_root net in
  let net = connect (root, 1) port net in
  (root, net)

let observe_root root net = PortMap.find (root, 1) net.wires

let output_text net = String.concat "" (List.rev net.output)

let string_of_port (aid, slot) = Printf.sprintf "%d:%d" aid slot

let string_of_agent_identity_and_payload a =
  match (a.symbol, a.payload) with
  | Named "Nat", PNat n -> Printf.sprintf "Nat[%d]" n
  | Named "String", PString s -> Printf.sprintf "String[%S]" s
  | symbol, PStringInt (s, n) ->
      Printf.sprintf "%s[%S,%d]" (display_symbol (string_of_agent_identity symbol)) s n
  | symbol, _ -> display_symbol (string_of_agent_identity symbol)

let dump_net net =
  let agents =
    net.agents |> IntMap.bindings
    |> List.map (fun (id, agent) ->
           Printf.sprintf "%d %s/%d" id
             (string_of_agent_identity_and_payload agent)
             agent.arity)
    |> String.concat "\n"
  in
  let wires =
    net.wires |> PortMap.bindings
    |> List.filter (fun ((aid, slot), (bid, bslot)) ->
           aid < bid || (aid = bid && slot < bslot))
    |> List.map (fun (p1, p2) ->
           Printf.sprintf "%s -- %s" (string_of_port p1) (string_of_port p2))
    |> String.concat "\n"
  in
  Printf.sprintf "Agents:\n%s\n\nWires:\n%s\n" agents wires

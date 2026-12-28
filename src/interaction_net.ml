module PortMap = Map.Make (struct
  type t = int * int

  let compare = compare
end)

module IntMap = Map.Make (Int)

module PairSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

type port = int * int

type dup_label = int

type agent_identity = Named of string | Dup of dup_label

type agent_payload = PNone | PNat of int | PString of string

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
  next_id : int;
  next_dup_label : dup_label;
}

let empty_net =
  {
    agents = IntMap.empty;
    wires = PortMap.empty;
    active = PairSet.empty;
    output = [];
    next_id = 0;
    next_dup_label = 0;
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
  if symbol = "Dup" then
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
  if s1 = "Dup" || s2 = "Dup" then
    invalid_arg
      "def_rule: Dup is runtime-labeled; use install_value_rules for structural duplication";
  Hashtbl.replace rules.ordinary_rules (s1, s2) f;
  if s1 <> s2 then
    Hashtbl.replace rules.ordinary_rules (s2, s1) (fun a b ifc1 ifc2 net ->
        f b a ifc2 ifc1 net)

let erase_port port net =
  let e, net = new_agent "Era" 0 net in
  connect (e, 0) port net

let install_value_rules rules name arity =
  if name = "Dup" then
    invalid_arg "install_value_rules: Dup is reserved for runtime duplicators";
  if arity < 0 then invalid_arg "install_value_rules: arity must be non-negative";
  (match Hashtbl.find_opt rules.value_symbols name with
  | Some registered_arity when registered_arity <> arity ->
      invalid_arg
        (Printf.sprintf
           "install_value_rules: %s was already registered with arity %d (not %d)"
           name registered_arity arity)
  | _ -> Hashtbl.replace rules.value_symbols name arity);
  def_rule rules name "Era" (fun _value _era ifcValue _ifcEra net ->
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

let install_nat_rules rules =
  install_value_rules rules "Nat" 0;
  install_value_rules rules "String" 0;
  install_value_rules rules "True" 0;
  install_value_rules rules "False" 0;
  def_rule rules "Nat" "Succ" (fun nat _succ ifcNat ifcSucc net ->
      match (nat.payload, ifcNat, ifcSucc) with
      | PNat n, [], [ result ] ->
          let result_agent, net = new_nat (checked_add n 1) net in
          connect (result_agent, 0) result net
      | _ -> assert false);
  def_rule rules "Nat" "Add" (fun nat _add ifcNat ifcAdd net ->
      match (nat.payload, ifcNat, ifcAdd) with
      | PNat n, [], [ rhs; result ] ->
          if n = 0 then connect rhs result net
          else
            let pending, net =
              new_agent ~payload:(PNat n) "$AddConst" 1 net
            in
            net |> connect (pending, 0) rhs |> connect (pending, 1) result
      | _ -> assert false);
  def_rule rules "Nat" "$AddConst" (fun nat pending ifcNat ifcPending net ->
      match (nat.payload, pending.payload, ifcNat, ifcPending) with
      | PNat n, PNat m, [], [ result ] ->
          let result_agent, net = new_nat (checked_add m n) net in
          connect (result_agent, 0) result net
      | _ -> assert false);
  def_rule rules "Nat" "Mul" (fun nat _mul ifcNat ifcMul net ->
      match (nat.payload, ifcNat, ifcMul) with
      | PNat n, [], [ rhs; result ] ->
          if n = 0 then
            let zero, net = new_nat 0 net in
            connect (zero, 0) result net |> fun net -> erase_port rhs net
          else
            let pending, net =
              new_agent ~payload:(PNat n) "$MulConst" 1 net
            in
            net |> connect (pending, 0) rhs |> connect (pending, 1) result
      | _ -> assert false);
  def_rule rules "Nat" "$MulConst" (fun nat pending ifcNat ifcPending net ->
      match (nat.payload, pending.payload, ifcNat, ifcPending) with
      | PNat n, PNat m, [], [ result ] ->
          let result_agent, net = new_nat (checked_mul m n) net in
          connect (result_agent, 0) result net
      | _ -> assert false);
  let install_comparison symbol predicate =
    def_rule rules "Nat" symbol (fun nat _op ifcNat ifcOp net ->
        match (nat.payload, ifcNat, ifcOp) with
        | PNat n, [], [ rhs; result ] ->
            let pending, net =
              new_agent ~payload:(PNat n) ("$" ^ symbol ^ "Const") 1 net
            in
            net |> connect (pending, 0) rhs |> connect (pending, 1) result
        | _ -> assert false);
    def_rule rules "Nat" ("$" ^ symbol ^ "Const")
      (fun nat pending ifcNat ifcPending net ->
        match (nat.payload, pending.payload, ifcNat, ifcPending) with
        | PNat m, PNat n, [], [ result ] ->
            let bool_name = if predicate n m then "True" else "False" in
            let bool, net = new_agent bool_name 0 net in
            connect (bool, 0) result net
        | _ -> assert false)
  in
  install_comparison "Eq" ( = );
  install_comparison "Lt" ( < );
  def_rule rules "Nat" "ShowNat" (fun nat _show ifcNat ifcShow net ->
      match (nat.payload, ifcNat, ifcShow) with
      | PNat n, [], [ result ] ->
          let string, net = new_string (string_of_int n) net in
          connect (string, 0) result net
      | _ -> assert false);
  def_rule rules "String" "Print" (fun string _print ifcString ifcPrint net ->
      match (string.payload, ifcString, ifcPrint) with
      | PString text, [], [ result ] ->
          let zero, net = new_nat 0 net in
          let net = connect (zero, 0) result net in
          { net with output = text :: net.output }
      | _ -> assert false);
  def_rule rules "String" "Concat" (fun string _concat ifcString ifcConcat net ->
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
      | _ -> assert false)

let install_builtin_rules rules = install_nat_rules rules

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

let find_all_active_pairs net = PairSet.elements net.active

let pick_first pairs = List.hd pairs
let pick_random pairs = List.nth pairs (Random.int (List.length pairs))

let step ~rules ~pick net =
  (* Only pairs with a matching rule are reducible. Well-typed programs reach
     a normal form with none left; pairs left over from an unchecked program
     (for example a malformed primitive interaction) are treated as inert
     stuck subterms so they cannot block readback of the rest of the net. *)
  let candidates =
    find_all_active_pairs net
    |> List.filter_map (fun (a1, b1) ->
           let a = IntMap.find a1 net.agents in
           let b = IntMap.find b1 net.agents in
           match dynamic_rule rules a b with
           | None -> None
           | Some rule -> Some (a1, b1, a, b, rule))
  in
  match candidates with
  | [] -> None
  | _ ->
      let a1, b1, a, b, rule = pick candidates in
      let ifc1 =
        List.init a.arity (fun i -> PortMap.find (a1, i + 1) net.wires)
      in
      let ifc2 =
        List.init b.arity (fun i -> PortMap.find (b1, i + 1) net.wires)
      in
      let net = remove_agent a1 net in
      let net = remove_agent b1 net in
      let fired =
        (string_of_agent_identity a.symbol, string_of_agent_identity b.symbol)
      in
      Some (rule a b ifc1 ifc2 net, fired)

let run ?max_steps ~rules ~pick net =
  let steps = ref 0 in
  let rec loop net log =
    match step ~rules ~pick net with
    | None -> (net, List.rev log)
    | Some (net', fired) ->
        incr steps;
        (match max_steps with
        | Some limit when !steps >= limit ->
            Ravel_error.runtime_error
              (Printf.sprintf
                 "step limit exceeded: reduction needs more than %d interaction(s)"
                 limit)
        | _ -> loop net' (fired :: log))
  in
  loop net []

let show_log log =
  log
  |> List.map (fun (s1, s2) -> Printf.sprintf "%s><%s" s1 s2)
  |> String.concat ", "

let build_num n net =
  if n < 0 then invalid_arg "build_num expects a natural number"
  else new_nat n net

let rec readback_value net (aid, slot) =
  if slot <> 0 then failwith "readback expects a principal port";
  let a = IntMap.find aid net.agents in
  match (a.symbol, a.payload) with
  | Named "Nat", PNat n -> VNat n
  | Named "String", PString text -> VString text
  | _ ->
      let fields =
        List.init a.arity (fun i ->
            readback_value net (PortMap.find (aid, i + 1) net.wires))
      in
      VConstr (string_of_agent_identity a.symbol, fields)

let rec int_of_value_opt = function
  | VNat n -> Some n
  | VString _ -> None
  | VConstr ("Z", []) -> Some 0
  | VConstr ("S", [ value ]) ->
      Option.map (fun n -> n + 1) (int_of_value_opt value)
  | VConstr _ -> None

let rec value_to_string value =
  match value with
  | VNat n -> string_of_int n
  | VString text -> text
  | VConstr (name, []) -> name
  | VConstr (name, fields) ->
      Printf.sprintf "%s(%s)" name
        (fields |> List.map value_to_string |> String.concat ", ")

let readback net port =
  match int_of_value_opt (readback_value net port) with
  | Some n -> n
  | None -> failwith "readback: normal form is not a nat"

let make_root net = new_agent "Root" 1 net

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
  | symbol, _ -> string_of_agent_identity symbol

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

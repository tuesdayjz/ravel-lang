(* Types.ml -- the static type representation and unification engine used
   by [Type_checker]. This module is deliberately independent of the AST:
   it only knows about types, type variables, and how to unify them, so it
   can be tested and reasoned about on its own.

   The representation follows the standard mutable-reference-cell encoding
   of Hindley-Milner / Damas-Milner type inference (Robin Milner, "A Theory
   of Type Polymorphism in Programming", JCSS 1978; Luis Damas and Robin
   Milner, "Principal type-schemes for functional programs", POPL 1982),
   as commonly implemented in ML-family compilers (this is essentially the
   textbook "Algorithm W" encoding). *)

module IntSet = Set.Make (Int)

type ty =
  | TNat
      (** The built-in unary natural number type (Ravel's [Z]/[S], written
          [0]/[succ(...)] in source). *)
  | TVar of tvar ref
  | TArrow of ty list * ty
      (** A function type. Ravel's [fun(x1,...,xn) = e] and its [Apply]
          nodes always supply/consume all arguments at once (there is no
          partial application at the interaction-net level -- see
          [Compiler.apply_symbol]/[closure_symbol]), so a single
          multi-argument arrow is a more faithful model than curried
          single-argument arrows. *)
  | TAdt of string
      (** A nominal, non-parametric algebraic data type, named after a
          [data] declaration's type name (or "Nat" for the built-in
          family). *)
  | TDyn
      (** Escape hatch for constructor families that were never declared
          with a [data] block. Ravel's compiler only checks arity
          consistency and exhaustiveness for constructors that belong to a
          declared family (see [Compiler.build_constructor_families] /
          [Compiler.validate_exhaustiveness]); undeclared constructors are
          otherwise unconstrained today. [TDyn] mirrors that: it unifies
          successfully against anything and, importantly, never binds a
          type variable on the *other* side either, so it can flow into a
          concrete type slot without narrowing that slot for anyone else.
          Declaring a [data] block therefore upgrades a family from
          "unchecked" to "fully checked" -- an incentive-compatible,
          strictly opt-in upgrade path that requires no changes to
          existing programs. *)

and tvar =
  | Unbound of int
  | Link of ty

type scheme = Forall of int list * ty
(** A (possibly) polymorphic type scheme: the [int list] is the set of
    type-variable ids universally quantified in [ty]. [Forall ([], ty)] is
    an ordinary monomorphic type. *)

exception Type_error of string

let type_error fmt = Printf.ksprintf (fun s -> raise (Type_error s)) fmt

(* ---- Fresh variable generation ------------------------------------- *)

let counter = ref 0

let fresh_id () =
  incr counter;
  !counter

let new_var () = TVar (ref (Unbound (fresh_id ())))

(* ---- Pruning (path compression over Link chains) -------------------- *)

let rec prune t =
  match t with
  | TVar ({ contents = Link inner } as cell) ->
      let final = prune inner in
      cell := Link final;
      final
  | _ -> t

(* ---- Rendering (for error messages) ---------------------------------- *)

let rec to_string t =
  match prune t with
  | TNat -> "Nat"
  | TDyn -> "?"
  | TAdt name -> name
  | TVar { contents = Unbound id } -> "'t" ^ string_of_int id
  | TVar { contents = Link _ } -> assert false
  | TArrow (args, ret) ->
      Printf.sprintf "(%s) -> %s"
        (args |> List.map to_string |> String.concat ", ")
        (to_string ret)

(* Pretty-printer for a fully generalized top-level scheme, e.g.
   [forall a b. (a -> b) -> a -> b]. This never mutates the underlying
   type; it only builds a local display name for each quantified id. *)
let letters = "abcdefghijklmnopqrstuvwxyz"

let scheme_to_string (Forall (ids, ty)) =
  let names = Hashtbl.create 8 in
  List.iteri
    (fun i id ->
      let letter =
        if i < String.length letters then String.make 1 letters.[i]
        else Printf.sprintf "t%d" i
      in
      Hashtbl.replace names id letter)
    ids;
  let rec render t =
    match prune t with
    | TNat -> "Nat"
    | TDyn -> "?"
    | TAdt name -> name
    | TVar { contents = Unbound id } -> (
        match Hashtbl.find_opt names id with
        | Some letter -> letter
        | None -> "'t" ^ string_of_int id (* a still-unresolved, non-quantified var *)
        )
    | TVar { contents = Link _ } -> assert false
    | TArrow (args, ret) ->
        Printf.sprintf "(%s) -> %s"
          (args |> List.map render |> String.concat ", ")
          (render ret)
  in
  let body = render ty in
  match ids with
  | [] -> body
  | _ ->
      let quantifiers =
        ids |> List.mapi (fun i _ -> Hashtbl.find names (List.nth ids i))
      in
      Printf.sprintf "forall %s. %s" (String.concat " " quantifiers) body

(* ---- Free variables, instantiation, generalization -------------------- *)

let rec free_vars t =
  match prune t with
  | TVar { contents = Unbound id } -> IntSet.singleton id
  | TArrow (args, ret) ->
      List.fold_left (fun acc a -> IntSet.union acc (free_vars a)) (free_vars ret) args
  | TNat | TAdt _ | TDyn -> IntSet.empty
  | TVar { contents = Link _ } -> assert false

let instantiate (Forall (ids, ty)) =
  match ids with
  | [] -> ty
  | _ ->
      let mapping = List.map (fun id -> (id, new_var ())) ids in
      let rec go t =
        match prune t with
        | TVar { contents = Unbound id } -> (
            match List.assoc_opt id mapping with Some fresh -> fresh | None -> t)
        | TArrow (args, ret) -> TArrow (List.map go args, go ret)
        | (TNat | TAdt _ | TDyn) as t -> t
        | TVar { contents = Link _ } -> assert false
      in
      go ty

let generalize ambient_free ty =
  let candidates = IntSet.diff (free_vars ty) ambient_free in
  Forall (IntSet.elements candidates, ty)

(* ---- Occurs check and unification -------------------------------------- *)

let rec occurs id t =
  match prune t with
  | TVar { contents = Unbound id2 } -> id = id2
  | TArrow (args, ret) -> List.exists (occurs id) args || occurs id ret
  | TNat | TAdt _ | TDyn -> false
  | TVar { contents = Link _ } -> assert false

let rec unify t1 t2 =
  let t1 = prune t1 and t2 = prune t2 in
  if t1 == t2 then ()
  else
    match (t1, t2) with
    | TDyn, _ | _, TDyn -> ()
    | TNat, TNat -> ()
    | TAdt a, TAdt b when a = b -> ()
    | TVar ({ contents = Unbound id } as cell), other
    | other, TVar ({ contents = Unbound id } as cell) ->
        if occurs id other then
          type_error "infinite type while unifying %s with %s" (to_string t1)
            (to_string t2)
        else cell := Link other
    | TArrow (args1, ret1), TArrow (args2, ret2) ->
        if List.length args1 <> List.length args2 then
          type_error "argument count mismatch: %s vs %s" (to_string t1) (to_string t2)
        else (
          List.iter2 unify args1 args2;
          unify ret1 ret2)
    | _ -> type_error "type mismatch: %s is not compatible with %s" (to_string t1) (to_string t2)

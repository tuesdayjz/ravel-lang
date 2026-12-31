let cases_dir = "test/cases"
let empty_dir = cases_dir ^ "/empty"
let override_dir = cases_dir ^ "/library_override"

let assert_nat label expected result =
  Test_support.assert_nat_value_equal label expected result.Driver.value

let assert_signature label name expected (result : Driver.run_result) =
  match List.assoc_opt name result.Driver.types with
  | Some actual when actual = expected -> ()
  | Some actual ->
      Test_support.failf "%s: expected %s : %s, got %s" label name expected
        actual
  | None -> Test_support.failf "%s: missing signature for %s" label name

let run source = Driver.run_string source

let run_from base_dir source = Driver.run_string ~base_dir source

let assert_output label expected (result : Driver.run_result) =
  if result.output <> expected then
    Test_support.failf "%s: expected output %S, got %S" label expected
      result.output

let run () =
  Test_support.run_test "library_core_bool" (fun () ->
      assert_nat "library_core_bool if" 1
        (run "if eq(2, 2) then 1 else 0");
      assert_nat "library_core_bool lt" 1
        (run "if lt(1, 2) then 1 else 0");
      assert_nat "library_core_bool data field" 1
        (run
           {|
data Flag = Flag(Bool)

def unwrap(Flag(flag)) = flag

if unwrap(Flag(True)) then 1 else 0
|});
      Test_support.expect_compile_error_contains
        "library_core_bool rejects data Bool"
        "data type 'Bool' is declared more than once"
        (fun () -> ignore (run "data Bool = False | True\n\n0"));
      Test_support.expect_compile_error_contains
        "library_core_bool rejects True constructor"
        "constructor 'True' already belongs to data type 'Bool'"
        (fun () -> ignore (run "data Flags = True\n\n0"));
      Test_support.expect_compile_error_contains
        "library_core_bool rejects False constructor"
        "constructor 'False' already belongs to data type 'Bool'"
        (fun () -> ignore (run "data Flags = False\n\n0")));

  Test_support.run_test "library_embedded_resolution" (fun () ->
      assert_nat "library_embedded List" 2
        (run_from empty_dir "import List\n\nList.length(List.Cons(1, List.Cons(2, List.Nil)))");
      assert_nat "library_embedded Map" 1
        (run_from empty_dir "import Map\n\nMap.size(Map.insert(Map.Empty, 7, 42))");
      assert_nat "library_embedded Map lookup" 11
        (run_from empty_dir
           "import Map\nimport Option\n\nOption.get_or(Map.lookup(Map.insert(Map.Empty, 5, 11), 5), 0)");
      assert_nat "library_embedded Search" 1
        (run_from empty_dir
           "import Search\nimport List\nimport Option\n\nOption.get_or(Search.index_of(List.Cons(4, List.Cons(9, List.Nil)), 9), 0)");
      let result =
        run_from empty_dir "import String\n\nString.repeat(3, \"x\")"
      in
      Test_support.assert_value_string_equal "library_embedded String" "xxx"
        result.value);

  Test_support.run_test "library_local_override" (fun () ->
      assert_nat "library_local_override" 100
        (run_from override_dir "import List\n\nList.length(List.Nil)"));

  Test_support.run_test "library_math_override_not_rewritten" (fun () ->
      assert_nat "library_math_override_not_rewritten" 85
        (run_from override_dir
           "import Math\n\nadd(Math.and(True, True), Math.or(False, False))"));

  Test_support.run_test "library_missing_module_mentions_stdlib" (fun () ->
      Test_support.expect_compile_error_contains
        "library_missing_module_mentions_stdlib" "standard library"
        (fun () ->
          ignore (run_from empty_dir "import Missing\n\n0")));

  Test_support.run_test "library_math" (fun () ->
      let result =
        run
          {|
import Math

let not_false = if Math.not(False) then 1 else 0 in
let and_tf = if Math.and(True, False) then 1 else 0 in
let or_ft = if Math.or(False, True) then 1 else 0 in
let zero = if Math.is_zero(0) then 1 else 0 in
let leq33 = if Math.leq(3, 3) then 1 else 0 in
let pred4 = Math.pred(4) in
let mx = Math.max(2, 5) in
let mn = Math.min(7, 3) in
let pow = Math.power(2, 5) in
add(
  add(add(not_false, and_tf), add(or_ft, zero)),
  add(add(leq33, pred4), add(mx, add(mn, pow)))
)
|}
      in
      assert_nat "library_math" 47 result;
      assert_signature "library_math" "Math.not" "(Bool) -> Bool" result;
      assert_signature "library_math" "Math.and" "(Bool, Bool) -> Bool"
        result;
      assert_signature "library_math" "Math.or" "(Bool, Bool) -> Bool" result;
      assert_signature "library_math" "Math.is_zero" "(Nat) -> Bool" result;
      assert_signature "library_math" "Math.leq" "(Nat, Nat) -> Bool" result;
      assert_signature "library_math" "Math.pred" "(Nat) -> Nat" result;
      assert_signature "library_math" "Math.max" "(Nat, Nat) -> Nat" result;
      assert_signature "library_math" "Math.min" "(Nat, Nat) -> Nat" result;
      assert_signature "library_math" "Math.power" "(Nat, Nat) -> Nat"
        result);

  Test_support.run_test "library_option" (fun () ->
      let result =
        run
          {|
import Option

let a = Option.get_or(Option.Some(7), 0) in
let b = Option.get_or(Option.map(Option.Some(3), fun(x) = x * 2), 0) in
let c = Option.get_or(Option.bind(Option.Some(4), fun(x) = Option.Some(x + 1)), 0) in
let d = if Option.is_some(Option.None) then 100 else 0 in
let e = Option.get_or(Option.map(Option.None, fun(x) = succ(x)), 12) in
add(add(a, b), add(add(c, d), e))
|}
      in
      assert_nat "library_option" 30 result;
      assert_signature "library_option" "Option.map"
        "forall a b. (Option.Option a, (a) -> b) -> Option.Option b" result;
      assert_signature "library_option" "Option.get_or"
        "forall a. (Option.Option a, a) -> a" result;
      assert_signature "library_option" "Option.bind"
        "forall a b. (Option.Option a, (a) -> Option.Option b) -> Option.Option b"
        result;
      assert_signature "library_option" "Option.is_some"
        "forall a. (Option.Option a) -> Bool" result);

  Test_support.run_test "library_result" (fun () ->
      let result =
        run
          {|
import Result

let a = Result.get_or(Result.map(Result.Ok(3), fun(x) = x * 2), 0) in
let b = Result.get_or(Result.bind(Result.Ok(4), fun(x) = Result.Ok(x + 1)), 0) in
let c = if Result.is_ok(Result.Err("no")) then 100 else 0 in
let d = Result.get_or(Result.Err("x"), 9) in
let e = Result.get_or(Result.map(Result.Err("y"), fun(x) = x + 1), 4) in
let f = Result.get_or(Result.bind(Result.Err("z"), fun(x) = Result.Ok(x)), 7) in
add(add(a, b), add(add(c, d), add(e, f)))
|}
      in
      assert_nat "library_result" 31 result;
      assert_signature "library_result" "Result.map"
        "forall a b c. (Result.Result a c, (a) -> b) -> Result.Result b c"
        result;
      assert_signature "library_result" "Result.bind"
        "forall a b c. (Result.Result a c, (a) -> Result.Result b c) -> Result.Result b c"
        result;
      assert_signature "library_result" "Result.get_or"
        "forall a b. (Result.Result a b, a) -> a" result;
      assert_signature "library_result" "Result.is_ok"
        "forall a b. (Result.Result a b) -> Bool" result);

  Test_support.run_test "library_list" (fun () ->
      let result =
        run
          {|
import List

let xs = List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))) in
let mapped = List.map(xs, fun(x) = x * 2) in
let filtered = List.filter(mapped, fun(x) = 3 < x) in
let appended = List.append(filtered, List.Cons(5, List.Nil)) in
let reversed = List.reverse(appended) in
let total = List.sum(reversed) in
let count = List.length(reversed) in
let folded = List.fold(reversed, 0, fun(acc, x) = add(acc, x)) in
add(add(total, count), folded)
|}
      in
      assert_nat "library_list" 33 result;
      assert_signature "library_list" "List.length"
        "forall a. (List.List a) -> Nat" result;
      assert_signature "library_list" "List.append"
        "forall a. (List.List a, List.List a) -> List.List a" result;
      assert_signature "library_list" "List.map"
        "forall a b. (List.List a, (a) -> b) -> List.List b" result;
      assert_signature "library_list" "List.fold"
        "forall a b. (List.List a, b, (b, a) -> b) -> b" result;
      assert_signature "library_list" "List.sum"
        "(List.List Nat) -> Nat" result;
      assert_signature "library_list" "List.filter"
        "forall a. (List.List a, (a) -> Bool) -> List.List a" result;
      assert_signature "library_list" "List.reverse"
        "forall a. (List.List a) -> List.List a" result);

  Test_support.run_test "library_string" (fun () ->
      let result =
        run
          {|
import String
import List

let repeated = String.repeat(3, "ab") in
let joined =
  String.join(
    ",",
    List.Cons("a", List.Cons("b", List.Cons("c", List.Nil)))
  )
in
let single = String.join("-", List.Cons("solo", List.Nil)) in
let empty = String.join(",", List.Nil) in
String.print_line(
  concat(
    repeated,
    concat("|", concat(joined, concat("|", concat(single, concat("|", empty)))))
  )
)
|}
      in
      assert_nat "library_string result" 0 result;
      let expected = "ababab|a,b,c|solo|\n" in
      if result.output <> expected then
        Test_support.failf "library_string: expected output %S, got %S"
          expected result.output;
      assert_signature "library_string" "String.print_line"
        "(String) -> Nat" result;
      assert_signature "library_string" "String.repeat"
        "(Nat, String) -> String" result;
      assert_signature "library_string" "String.join"
        "(String, List.List String) -> String" result);

  Test_support.run_test "library_sort" (fun () ->
      let result =
        run
          {|
import Sort
import List

let encoded =
  List.fold(
    Sort.insertion_sort(
      List.Cons(5, List.Cons(1, List.Cons(3, List.Cons(1, List.Nil))))
    ),
    0,
    fun(acc, x) = add(mul(acc, 10), x)
  )
in
let inserted =
  List.fold(
    Sort.insert(4, List.Cons(2, List.Cons(5, List.Nil))),
    0,
    fun(acc, x) = add(mul(acc, 10), x)
  )
in
let empty_ok =
  if eq(List.length(Sort.insertion_sort(List.Nil)), 0) then 1 else 0
in
let singleton_sum = List.sum(Sort.insertion_sort(List.Cons(7, List.Nil))) in
add(add(encoded, inserted), add(empty_ok, singleton_sum))
|}
      in
      assert_nat "library_sort" 1388 result;
      assert_signature "library_sort" "Sort.insert"
        "(Nat, List.List Nat) -> List.List Nat" result;
      assert_signature "library_sort" "Sort.insertion_sort"
        "(List.List Nat) -> List.List Nat" result);

  Test_support.run_test "library_search" (fun () ->
      let result =
        run
          {|
import Search
import List
import Option

let xs = List.Cons(10, List.Cons(20, List.Cons(30, List.Nil))) in
let found = Option.get_or(Search.index_of(xs, 20), 99) in
let missing = Option.get_or(Search.index_of(xs, 40), 99) in
let has = if Search.contains(xs, 30) then 1 else 0 in
let nope = if Search.contains(xs, 31) then 1 else 0 in
let first_big = Option.get_or(Search.find(xs, fun(x) = 15 < x), 0) in
add(add(found, missing), add(has, add(nope, first_big)))
|}
      in
      assert_nat "library_search" 121 result;
      assert_signature "library_search" "Search.index_of"
        "(List.List Nat, Nat) -> Option.Option Nat" result;
      assert_signature "library_search" "Search.contains"
        "(List.List Nat, Nat) -> Bool" result;
      assert_signature "library_search" "Search.find"
        "forall a. (List.List a, (a) -> Bool) -> Option.Option a" result);

  Test_support.run_test "library_map" (fun () ->
      let result =
        run
          {|
import Map
import Option

let t0 = Map.Empty in
let t1 = Map.insert(t0, 2, 20) in
let t2 = Map.insert(t1, 1, 10) in
let t3 = Map.insert(t2, 3, 30) in
let t4 = Map.insert(t3, 2, 22) in
let v1 = Option.get_or(Map.lookup(t4, 1), 0) in
let v2 = Option.get_or(Map.lookup(t4, 2), 0) in
let v3 = Option.get_or(Map.lookup(t4, 9), 99) in
let count = Map.size(t4) in
let has = if Map.contains(t4, 3) then 1 else 0 in
add(add(v1, v2), add(v3, add(count, has)))
|}
      in
      assert_nat "library_map" 135 result;
      assert_signature "library_map" "Map.insert"
        "forall a. (Map.Tree a, Nat, a) -> Map.Tree a" result;
      assert_signature "library_map" "Map.lookup"
        "forall a. (Map.Tree a, Nat) -> Option.Option a" result;
      assert_signature "library_map" "Map.contains"
        "forall a. (Map.Tree a, Nat) -> Bool" result;
      assert_signature "library_map" "Map.size"
        "forall a. (Map.Tree a) -> Nat" result);

  Test_support.run_test "library_stack" (fun () ->
      let result =
        run
          {|
import Stack
import Option
import List

let empty = Stack.from_list(List.Nil) in
let s1 = Stack.push(Stack.push(empty, 1), 2) in
let top = Option.get_or(Stack.peek(s1), 0) in
let s2 = Stack.drop(s1) in
let top2 = Option.get_or(Stack.peek(s2), 0) in
let empty_top =
  Option.get_or(Stack.peek(Stack.drop(Stack.drop(s2))), 7)
in
let list_sum = List.sum(Stack.to_list(s1)) in
add(add(top, top2), add(empty_top, list_sum))
|}
      in
      assert_nat "library_stack" 13 result;
      assert_signature "library_stack" "Stack.from_list"
        "forall a. (List.List a) -> Stack.Stack a" result;
      assert_signature "library_stack" "Stack.to_list"
        "forall a. (Stack.Stack a) -> List.List a" result;
      assert_signature "library_stack" "Stack.push"
        "forall a. (Stack.Stack a, a) -> Stack.Stack a" result;
      assert_signature "library_stack" "Stack.peek"
        "forall a. (Stack.Stack a) -> Option.Option a" result;
      assert_signature "library_stack" "Stack.drop"
        "forall a. (Stack.Stack a) -> Stack.Stack a" result);

  Test_support.run_test "library_queue" (fun () ->
      let result =
        run
          {|
import Queue
import Option
import List

let q0 =
  Queue.from_list(
    List.Cons(1, List.Cons(2, List.Cons(3, List.Nil)))
  )
in
let q1 = Queue.enqueue(q0, 4) in
let q2 = Queue.drop(Queue.drop(q1)) in
let peek1 = Option.get_or(Queue.peek(q1), 0) in
let peek2 = Option.get_or(Queue.peek(q2), 0) in
let encoded =
  List.fold(
    Queue.to_list(q1),
    0,
    fun(acc, x) = add(mul(acc, 10), x)
  )
in
let emptyq = Queue.from_list(List.Nil) in
let q3 = Queue.enqueue(Queue.enqueue(emptyq, 5), 6) in
let peek3 = Option.get_or(Queue.peek(q3), 0) in
let q4 = Queue.drop(q3) in
let peek4 = Option.get_or(Queue.peek(q4), 0) in
let q5 = Queue.drop(q4) in
let empty_peek = Option.get_or(Queue.peek(q5), 7) in
let q3_encoded =
  List.fold(
    Queue.to_list(q3),
    0,
    fun(acc, x) = add(mul(acc, 10), x)
  )
in
add(
  add(peek1, peek2),
  add(encoded, add(peek3, add(peek4, add(empty_peek, q3_encoded))))
)
|}
      in
      assert_nat "library_queue" 1312 result;
      assert_signature "library_queue" "Queue.from_list"
        "forall a. (List.List a) -> Queue.Queue a" result;
      assert_signature "library_queue" "Queue.to_list"
        "forall a. (Queue.Queue a) -> List.List a" result;
      assert_signature "library_queue" "Queue.enqueue"
        "forall a. (Queue.Queue a, a) -> Queue.Queue a" result;
      assert_signature "library_queue" "Queue.peek"
        "forall a. (Queue.Queue a) -> Option.Option a" result;
      assert_signature "library_queue" "Queue.drop"
        "forall a. (Queue.Queue a) -> Queue.Queue a" result);

  Test_support.run_test "library_extended_math" (fun () ->
      let result =
        run
          {|import Math

let flags =
  add(
    add(
      add(
        add(if Math.xor(True, False) then 1 else 0,
            if Math.xor(True, True) then 1 else 0),
        add(if Math.geq(5, 3) then 1 else 0,
            if Math.geq(3, 5) then 1 else 0)),
      add(
        add(if Math.gt(5, 3) then 1 else 0,
            if Math.gt(3, 5) then 1 else 0),
        add(if Math.neq(4, 5) then 1 else 0,
            if Math.neq(5, 5) then 1 else 0))),
    add(
      add(if Math.is_even(6) then 1 else 0,
          if Math.is_odd(7) then 1 else 0),
      add(if Math.is_even(7) then 1 else 0,
          if Math.is_odd(0) then 1 else 0)))
in
let numbers =
  add(
    add(
      add(
        add(Math.sub(7, 3), Math.sub(2, 5)),
        add(Math.diff(7, 3), Math.diff(3, 7))),
      add(
        add(Math.clamp(12, 0, 10), Math.clamp(5, 0, 10)),
        add(Math.clamp(3, 5, 10), add(Math.square(6), Math.fact(5))))),
    add(
      add(
        add(Math.sum_to(5), Math.div(17, 5)),
        add(Math.div(5, 0), Math.mod(17, 5))),
      add(
        add(Math.mod(5, 0), Math.gcd(48, 18)),
        Math.gcd(0, 5))))
in
add(flags, numbers)
|}
      in
      assert_nat "library_extended_math" 225 result;
      assert_signature "library_extended_math" "Math.sub" "(Nat, Nat) -> Nat" result;
      assert_signature "library_extended_math" "Math.gcd" "(Nat, Nat) -> Nat" result;);

  Test_support.run_test "library_extended_option" (fun () ->
      let result =
        run
          {|import Option

def bit(b) = if b then 1 else 0

let values =
  add(
    add(
      add(Option.get_or(Option.map2(Option.Some(3), Option.Some(4), fun(a, b) = add(a, b)), 0),
          Option.get_or(Option.map2(Option.Some(3), Option.None, fun(a, b) = add(a, b)), 5)),
      add(Option.get_or(Option.map2(Option.None, Option.Some(4), fun(a, b) = add(a, b)), 6),
          Option.get_or(Option.or_else(Option.None, Option.Some(8)), 0))),
    add(
      add(Option.get_or(Option.or_else(Option.Some(3), Option.Some(8)), 0),
          add(Option.get_or(Option.filter(Option.Some(4), fun(x) = eq(x, 4)), 0),
              Option.get_or(Option.filter(Option.Some(5), fun(x) = eq(x, 4)), 9))),
      add(
        add(Option.fold(Option.Some(6), 1, fun(x) = add(x, 1)),
            Option.fold(Option.None, 10, fun(x) = add(x, 1))),
        add(Option.get_or(Option.flatten(Option.Some(Option.Some(11))), 0),
            Option.get_or(Option.flatten(Option.Some(Option.None)), 3)))))
in
let booleans =
  add(
    add(bit(Option.is_none(Option.None)), bit(Option.is_none(Option.Some(1)))),
    add(
      add(bit(Option.equal(Option.Some(5), Option.Some(5), fun(a, b) = eq(a, b))),
          bit(Option.equal(Option.Some(5), Option.Some(6), fun(a, b) = eq(a, b)))),
      add(bit(Option.equal(Option.None, Option.None, fun(a, b) = eq(a, b))),
          bit(Option.equal(Option.None, Option.Some(1), fun(a, b) = eq(a, b))))))
in
add(values, booleans)
|}
      in
      assert_nat "library_extended_option" 76 result;
      assert_signature "library_extended_option" "Option.map2" "forall a b c. (Option.Option a, Option.Option b, (a, b) -> c) -> Option.Option c" result;
      assert_signature "library_extended_option" "Option.fold" "forall a b. (Option.Option b, a, (b) -> a) -> a" result;);

  Test_support.run_test "library_extended_result" (fun () ->
      let result =
        run
          {|import Result

def bit(b) = if b then 1 else 0

add(
  add(
    add(Result.get_err_or(Result.map_err(Result.Err(4), fun(x) = add(x, 1)), 0),
        Result.get_or(Result.map_err(Result.Ok(7), fun(x) = add(x, 1)), 0)),
    add(Result.get_err_or(Result.Ok(3), 9),
        Result.get_err_or(Result.Err(4), 0))),
  add(
    add(Result.get_or(Result.or_else(Result.Err(1), Result.Ok(8)), 0),
        Result.get_or(Result.or_else(Result.Ok(3), Result.Ok(8)), 0)),
    add(
      add(Result.fold(Result.Ok(5), fun(x) = add(x, 2), fun(e) = 0),
          Result.fold(Result.Err(2), fun(x) = 0, fun(e) = add(e, 1))),
      add(
        add(Result.get_or(Result.flatten(Result.Ok(Result.Ok(6))), 0),
            Result.get_or(Result.flatten(Result.Ok(Result.Err(3))), 9)),
        add(Result.get_or(Result.flatten(Result.Err(1)), 9),
            add(bit(Result.is_err(Result.Err(1))), bit(Result.is_err(Result.Ok(1)))))))))
|}
      in
      assert_nat "library_extended_result" 71 result;
      assert_signature "library_extended_result" "Result.map_err" "forall a b c. (Result.Result b a, (a) -> c) -> Result.Result b c" result;
      assert_signature "library_extended_result" "Result.flatten" "forall a b. (Result.Result (Result.Result a b) b) -> Result.Result a b" result;);

  Test_support.run_test "library_extended_list" (fun () ->
      let result =
        run
          {|import List

def bit(b) = if b then 1 else 0

def encode(xs) = List.fold(xs, 0, fun(acc, x) = add(mul(acc, 10), x))

let r1 = bit(List.is_empty(List.Nil)) in
let r2 = bit(List.is_empty(List.Cons(1, List.Nil))) in
let r3 = encode(List.concat(List.Cons(List.Cons(1, List.Cons(2, List.Nil)), List.Cons(List.Cons(3, List.Nil), List.Nil)))) in
let r4 = List.sum(List.flat_map(List.Cons(1, List.Cons(2, List.Nil)), fun(x) = List.Cons(x, List.Cons(add(x, 10), List.Nil)))) in
let r5 = List.fold_right(List.Cons(1, List.Cons(2, List.Nil)), 0, fun(x, acc) = add(mul(x, 10), acc)) in
let r6 = List.product(List.Cons(2, List.Cons(3, List.Cons(4, List.Nil)))) in
let r7 = List.count(List.Cons(2, List.Cons(2, List.Cons(3, List.Nil))), fun(x) = eq(x, 2)) in
let r8 = bit(List.any(List.Cons(1, List.Cons(3, List.Cons(4, List.Nil))), fun(x) = eq(x, 4))) in
let r9 = bit(List.any(List.Cons(1, List.Cons(2, List.Nil)), fun(x) = eq(x, 4))) in
let r10 = bit(List.all(List.Cons(2, List.Cons(2, List.Nil)), fun(x) = eq(x, 2))) in
let r11 = bit(List.all(List.Cons(2, List.Cons(3, List.Nil)), fun(x) = eq(x, 2))) in
let r12 = List.head_or(List.Cons(5, List.Cons(6, List.Nil)), 0) in
let r13 = List.head_or(List.Nil, 9) in
let r14 = List.sum(List.tail(List.Cons(1, List.Cons(2, List.Nil)))) in
let r15 = List.sum(List.tail(List.Nil)) in
let r16 = List.last_or(List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))), 0) in
let r17 = List.last_or(List.Nil, 8) in
let r18 = List.nth_or(List.Cons(10, List.Cons(20, List.Nil)), 1, 0) in
let r19 = List.nth_or(List.Cons(10, List.Cons(20, List.Nil)), 5, 7) in
let r20 = List.sum(List.take(2, List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))))) in
let r21 = List.sum(List.take(2, List.Cons(1, List.Nil))) in
let r22 = List.sum(List.skip(1, List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))))) in
let r23 = List.sum(List.skip(5, List.Cons(1, List.Nil))) in
let r24 = List.sum(List.range(2, 5)) in
let r25 = List.sum(List.range(5, 2)) in
let r26 = List.sum(List.replicate(3, 7)) in
let r27 = List.sum(List.zip_with(List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))), List.Cons(10, List.Cons(20, List.Nil)), fun(a, b) = add(a, b))) in
let r28 = List.sum(List.intersperse(9, List.Cons(1, List.Cons(2, List.Cons(3, List.Nil))))) in
let r29 = List.head_or(List.intersperse(9, List.Cons(4, List.Nil)), 0) in
let r30 = bit(List.is_empty(List.intersperse(9, List.Nil))) in
add(add(add(add(r1,r2),add(r3,r4)),add(add(r5,r6),add(r7,r8))),
    add(add(add(r9,r10),add(r11,r12)),add(add(r13,r14),add(r15,r16)))) +
add(add(add(add(r17,r18),add(r19,r20)),add(add(r21,r22),add(r23,r24))),
    add(add(add(r25,r26),add(r27,r28)),add(add(r29,r30),0)))
|}
      in
      assert_nat "library_extended_list" 363 result;);

  Test_support.run_test "library_extended_string" (fun () ->
      let result =
        run
          {|import String
import List

String.print_line(
  String.join(
    "|",
    List.Cons(
      String.join(",", List.Cons("abc", List.Cons(String.join("-", List.Cons("x", List.Cons("y", List.Nil))), List.Nil))),
      List.Cons(String.surround("[", "]", "mid"),
      List.Cons(String.quote("hi"),
      List.Cons(String.parens("x"),
      List.Cons(String.pad_left(3, "0", "7"),
      List.Cons(String.pad_right(2, "!", "hi"),
      List.Cons(String.concat_all(List.Cons("a", List.Cons("b", List.Nil))),
      List.Cons(String.join_lines(List.Cons("l1", List.Cons("l2", List.Nil))), List.Nil)))))))
    )
  )
)
|}
      in
      assert_nat "library_extended_string value" 0 result;
      assert_output "library_extended_string output"
        "abc,x-y|[mid]|\"hi\"|(x)|0007|hi!!|ab|l1\nl2\n" result;
      assert_signature "library_extended_string" "String.concat_all"
        "(List.List String) -> String" result;
      assert_signature "library_extended_string" "String.print_list"
        "(String, List.List String) -> Nat" result;
      assert_signature "library_extended_string" "String.pad_left"
        "(Nat, String, String) -> String" result;
      let result = run "import String\n\nString.print_nat(42)" in
      assert_nat "library_extended_string print_nat value" 0 result;
      assert_output "library_extended_string print_nat output" "42" result;
      let result = run "import String\n\nString.print_nat_line(7)" in
      assert_nat "library_extended_string print_nat_line value" 0 result;
      assert_output "library_extended_string print_nat_line output" "7\n"
        result;
      let result =
        run
          "import String\nimport List\n\nString.print_list(\",\", List.Cons(\"x\", List.Cons(\"y\", List.Nil)))"
      in
      assert_nat "library_extended_string print_list value" 0 result;
      assert_output "library_extended_string print_list output" "x,y\n" result);

  Test_support.run_test "library_extended_sort" (fun () ->
      let result =
        run
          {|import Sort
import List

def bit(b) = if b then 1 else 0

def encode(xs) = List.fold(xs, 0, fun(acc, x) = add(mul(acc, 10), x))

let r1 = encode(Sort.sort_desc(List.Cons(3, List.Cons(1, List.Cons(2, List.Cons(1, List.Nil)))))) in
let r2 = bit(Sort.is_sorted(List.Cons(1, List.Cons(2, List.Cons(2, List.Cons(3, List.Nil)))))) in
let r3 = bit(Sort.is_sorted(List.Cons(1, List.Cons(3, List.Cons(2, List.Nil))))) in
let r4 = encode(Sort.merge(List.Cons(1, List.Cons(3, List.Cons(5, List.Nil))), List.Cons(2, List.Cons(4, List.Nil)))) in
let r5 = encode(Sort.dedup_sorted(List.Cons(1, List.Cons(1, List.Cons(2, List.Cons(3, List.Cons(3, List.Nil))))))) in
let r6 = encode(Sort.unique_sorted(List.Cons(3, List.Cons(1, List.Cons(3, List.Cons(2, List.Cons(1, List.Nil))))))) in
let r7 = bit(Sort.is_sorted(List.Nil)) in
let r8 = bit(Sort.is_sorted(List.Cons(5, List.Nil))) in
add(add(add(r1,r2),add(r3,r4)),add(add(r5,r6),add(r7,r8)))
|}
      in
      assert_nat "library_extended_sort" 15805 result;
      assert_signature "library_extended_sort" "Sort.merge" "(List.List Nat, List.List Nat) -> List.List Nat" result;
      assert_signature "library_extended_sort" "Sort.unique_sorted" "(List.List Nat) -> List.List Nat" result;);

  Test_support.run_test "library_extended_search" (fun () ->
      let result =
        run
          {|import Search
import List
import Option

def bit(b) = if b then 1 else 0

def encode(xs) = List.fold(xs, 0, fun(acc, x) = add(mul(acc, 10), x))

add(
  add(
    add(Option.get_or(Search.find_index(List.Cons(5, List.Cons(7, List.Cons(9, List.Nil))), fun(x) = eq(x, 9)), 99),
        Option.get_or(Search.find_index(List.Cons(5, List.Cons(7, List.Nil)), fun(x) = eq(x, 9)), 99)),
    add(Option.get_or(Search.head(List.Cons(4, List.Cons(5, List.Nil))), 0),
        Option.get_or(Search.head(List.Nil), 7))),
  add(
    add(Option.get_or(Search.last(List.Cons(4, List.Cons(5, List.Cons(6, List.Nil)))), 0),
        Option.get_or(Search.last(List.Nil), 8)),
    add(
      add(Option.get_or(Search.nth(List.Cons(10, List.Cons(20, List.Cons(30, List.Nil))), 1), 0),
          Option.get_or(Search.nth(List.Cons(10, List.Nil), 5), 9)),
      add(Option.get_or(Search.min_nat(List.Cons(5, List.Cons(2, List.Cons(7, List.Nil)))), 0),
          Option.get_or(Search.min_nat(List.Nil), 8)))))
|}
      in
      assert_nat "library_extended_search queries" 165 result;
      assert_signature "library_extended_search" "Search.find_index"
        "forall a. (List.List a, (a) -> Bool) -> Option.Option Nat" result;
      assert_signature "library_extended_search" "Search.min_nat"
        "(List.List Nat) -> Option.Option Nat" result;
      let result =
        run
          {|import Search
import List
import Option

def bit(b) = if b then 1 else 0

def encode(xs) = List.fold(xs, 0, fun(acc, x) = add(mul(acc, 10), x))

add(
  add(
    add(Option.get_or(Search.max_nat(List.Cons(5, List.Cons(2, List.Cons(7, List.Nil)))), 0),
        Option.get_or(Search.max_nat(List.Nil), 8)),
    add(Search.count_nat(List.Cons(1, List.Cons(2, List.Cons(2, List.Cons(3, List.Cons(2, List.Nil))))), 2),
        encode(Search.remove_nat(List.Cons(1, List.Cons(2, List.Cons(3, List.Cons(2, List.Nil)))), 2)))),
  add(bit(Search.contains(List.Cons(1, List.Cons(2, List.Nil)), 2)),
      bit(Search.contains(List.Cons(1, List.Cons(2, List.Nil)), 3))))
|}
      in
      assert_nat "library_extended_search stats" 32 result);

  Test_support.run_test "library_extended_map" (fun () ->
      let result =
        run
          {|import Map
import Option
import List

def bit(b) = if b then 1 else 0

let t0 = Map.Empty in
let t1 = Map.insert(t0, 4, 40) in
let t2 = Map.insert(t1, 2, 20) in
let t3 = Map.insert(t2, 6, 60) in
let t4 = Map.insert(t3, 1, 10) in
let t5 = Map.insert(t4, 3, 30) in
let t6 = Map.insert(t5, 5, 50) in
let t = Map.insert(t6, 7, 70) in
let m1 = Map.insert(Map.insert(Map.Empty, 1, 10), 3, 30) in
let m2 = Map.insert(Map.insert(Map.Empty, 2, 20), 3, 33) in
let merged = Map.merge(m1, m2) in
let d1 = Map.delete(t, 1) in
let d2 = Map.delete(d1, 2) in
let d3 = Map.delete(d2, 7) in
let d4 = Map.delete(d3, 4) in
add(
  add(
    add(bit(Map.is_empty(Map.Empty)), bit(Map.is_empty(t))),
    add(Map.size(t), Map.height(t))),
  add(
    add(List.sum(Map.keys(t)), List.sum(Map.values(t))),
    add(
      Option.get_or(Map.lookup(Map.map_values(t, fun(v) = add(v, 1)), 3), 0),
      Option.get_or(Map.lookup(Map.update(t, 2, fun(v) = add(v, 100)), 2), 0))))
+
add(
  add(
    add(Option.get_or(Map.min_key(t), 0), Option.get_or(Map.max_key(t), 0)),
    add(Option.get_or(Map.min_key(Map.Empty), 9), Option.get_or(Map.max_key(Map.Empty), 9))),
  add(
    add(Map.fold(t, 0, fun(acc, key, value) = add(acc, add(key, value))),
        Option.get_or(Map.lookup(merged, 3), 0)),
    add(
      add(Map.size(merged), bit(Map.contains(d1, 1))),
      add(
        add(Map.size(d2), bit(Map.contains(d2, 2))),
        add(
          add(Map.size(d3), Map.size(d4)),
          add(Option.get_or(Map.lookup(d4, 5), 0), bit(Map.contains(d4, 4))))))))
|}
      in
      assert_nat "library_extended_map" 902 result;
      assert_signature "library_extended_map" "Map.delete" "forall a. (Map.Tree a, Nat) -> Map.Tree a" result;
      assert_signature "library_extended_map" "Map.fold" "forall a b. (Map.Tree a, b, (b, Nat, a) -> b) -> b" result;
      assert_signature "library_extended_map" "Map.map_values" "forall a b. (Map.Tree a, (a) -> b) -> Map.Tree b" result;);

  Test_support.run_test "library_extended_stack" (fun () ->
      let result =
        run
          {|import Stack
import List
import Option

def bit(b) = if b then 1 else 0

let empty = Stack.from_list(List.Nil) in
let s = Stack.from_list(List.Cons(1, List.Cons(2, List.Cons(3, List.Nil)))) in
let p = Stack.push_all(s, List.Cons(4, List.Cons(5, List.Nil))) in
let m = Stack.map(s, fun(x) = mul(x, 2)) in
let r = Stack.reverse(s) in
let c = Stack.clear(s) in
add(
  add(
    add(bit(Stack.is_empty(empty)), bit(Stack.is_empty(s))),
    add(Stack.size(s), Stack.size(p))),
  add(
    add(List.sum(Stack.to_list(p)), Option.get_or(Stack.peek(p), 0)),
    add(
      add(List.sum(Stack.to_list(m)), Option.get_or(Stack.peek(m), 0)),
      add(
        add(List.sum(Stack.to_list(r)), Option.get_or(Stack.peek(r), 0)),
        add(
          add(bit(Stack.contains_nat(s, 2)), bit(Stack.contains_nat(s, 9))),
          add(Stack.size(c), bit(Stack.is_empty(c))))))))
|}
      in
      assert_nat "library_extended_stack" 54 result;
      assert_signature "library_extended_stack" "Stack.push_all" "forall a. (Stack.Stack a, List.List a) -> Stack.Stack a" result;
      assert_signature "library_extended_stack" "Stack.clear" "forall a. (Stack.Stack a) -> Stack.Stack a" result;);

  Test_support.run_test "library_extended_queue" (fun () ->
      let result =
        run
          {|import Queue
import List
import Option

def bit(b) = if b then 1 else 0

let empty = Queue.from_list(List.Nil) in
let q = Queue.from_list(List.Cons(1, List.Cons(2, List.Cons(3, List.Nil)))) in
let e = Queue.enqueue_all(q, List.Cons(4, List.Cons(5, List.Nil))) in
let m = Queue.map(q, fun(x) = mul(x, 2)) in
let r = Queue.reverse(q) in
let c = Queue.clear(q) in
add(
  add(
    add(bit(Queue.is_empty(empty)), bit(Queue.is_empty(q))),
    add(Queue.size(q), Queue.size(e))),
  add(
    add(List.sum(Queue.to_list(e)), Option.get_or(Queue.peek(e), 0)),
    add(
      add(List.sum(Queue.to_list(m)), Option.get_or(Queue.peek(m), 0)),
      add(
        add(List.sum(Queue.to_list(r)), Option.get_or(Queue.peek(r), 0)),
        add(Queue.size(c), bit(Queue.is_empty(c)))))))
|}
      in
      assert_nat "library_extended_queue" 49 result;
      assert_signature "library_extended_queue" "Queue.reverse" "forall a. (Queue.Queue a) -> Queue.Queue a" result;
      assert_signature "library_extended_queue" "Queue.clear" "forall a. (Queue.Queue a) -> Queue.Queue a" result;);

  Test_support.run_test "library_cli" (fun () ->
      let binary =
        match Sys.getenv_opt "RAVEL_BIN" with
        | Some path -> path
        | None -> "_build/default/src/main.exe"
      in
      let binary =
        if Filename.is_relative binary then
          Filename.concat (Sys.getcwd ()) binary
        else binary
      in
      let run_cli args =
        let output_file = Filename.temp_file "ravel_cli_" ".out" in
        let command =
          Printf.sprintf "cd /tmp && %s %s > %s 2>&1"
            (Filename.quote binary) args (Filename.quote output_file)
        in
        let status = Sys.command command in
        let output = Driver.read_file output_file in
        Sys.remove output_file;
        (status, output)
      in
      let source =
        "import List\n\nList.length(List.Cons(1, List.Nil))"
      in
      let status, output =
        run_cli ("-e " ^ Filename.quote source)
      in
      if status <> 0 then
        Test_support.failf "library_cli -e: expected success, got %d: %s"
          status output;
      if output <> "1\n" then
        Test_support.failf "library_cli -e: expected %S, got %S" "1\n" output;
      let status, help = run_cli "--help" in
      if status <> 0 then
        Test_support.failf "library_cli --help: expected success, got %d: %s"
          status help;
      if Test_support.contains help "--no-prelude" then
        Test_support.failf
          "library_cli --help: removed --no-prelude flag still documented";
      if not (Test_support.contains help "standard library") then
        Test_support.failf
          "library_cli --help: expected standard library import note";
      let status, args_output =
        run_cli ("-e " ^ Filename.quote "argc()" ^ " -- one two")
      in
      if status <> 0 || args_output <> "2\n" then
        Test_support.failf "library_cli argv: expected %S, got %S" "2\n"
          args_output;
      let status, argv_output =
        run_cli
          ("-e " ^ Filename.quote "concat(argv(0), argv(1))"
         ^ " -- hello world")
      in
      if status <> 0 || argv_output <> "helloworld\n" then
        Test_support.failf "library_cli argv values: expected %S, got %S"
          "helloworld\n" argv_output;
      let run_cli_stdin input args =
        let output_file = Filename.temp_file "ravel_cli_stdin_" ".out" in
        let command =
          Printf.sprintf "printf %%s %s | (cd /tmp && %s %s > %s 2>&1)"
            (Filename.quote input) (Filename.quote binary) args
            (Filename.quote output_file)
        in
        let status = Sys.command command in
        let output = Driver.read_file output_file in
        Sys.remove output_file;
        (status, output)
      in
      let status, line_output =
        run_cli_stdin "line from stdin\n"
          ("-e " ^ Filename.quote "read_line()")
      in
      if status <> 0 || line_output <> "line from stdin\n" then
        Test_support.failf "library_cli read_line: expected %S, got %S"
          "line from stdin\n" line_output;
      let status, stdin_output =
        run_cli_stdin "all stdin" ("-e " ^ Filename.quote "read_stdin()")
      in
      if status <> 0 || stdin_output <> "all stdin\n" then
        Test_support.failf "library_cli read_stdin: expected %S, got %S"
          "all stdin\n" stdin_output;
      let source =
        "import String\n\nlet x = String.print_line(\"before\") in\nadd(add(4611686018427387903, x), 1)"
      in
      let status, partial_output =
        run_cli ("-e " ^ Filename.quote source)
      in
      if status = 0 then
        Test_support.failf "library_cli partial output: expected failure";
      if not (Test_support.contains partial_output "before\n") then
        Test_support.failf
          "library_cli partial output: lost output before error: %S"
          partial_output;
      if not (Test_support.contains partial_output "natural overflow in addition")
      then
        Test_support.failf
          "library_cli partial output: missing runtime error: %S" partial_output);
  ()

open Base
open OUnit2

module ConstantConditions = Sail_katamaran_rewrites.ConstantConditions


(*
   Each test runs a function f through Sail's type checker and ConstantConditions.rewrite, and compares f's body
   with that of the expected function (see RewriteTesting).
*)

let prelude : string list = [
  {| default Order dec |};
  {| val eq_int   : forall 'n 'm. (int('n), int('m)) -> bool('n == 'm) |};
  {| val neq_int  : forall 'n 'm. (int('n), int('m)) -> bool('n != 'm) |};
  {| val lt_int   : forall 'n 'm. (int('n), int('m)) -> bool('n < 'm) |};
  {| val lteq_int : forall 'n 'm. (int('n), int('m)) -> bool('n <= 'm) |};
  {| val gt_int   : forall 'n 'm. (int('n), int('m)) -> bool('n > 'm) |};
  {| val gteq_int : forall 'n 'm. (int('n), int('m)) -> bool('n >= 'm) |};
  {| val not_bool : forall ('p : Bool). bool('p) -> bool(not('p)) |};
  {| val and_bool : forall ('p : Bool) ('q : Bool). (bool('p), bool('q)) -> bool('p & 'q) |};
  {| val or_bool  : forall ('p : Bool) ('q : Bool). (bool('p), bool('q)) -> bool('p | 'q) |};
  (* a model's own negation, with the same type as not_bool *)
  {| val not : forall ('p : Bool). bool('p) -> bool(not('p)) |};
  {| val one : unit -> int |};
  {| val two : unit -> int |};
]

let rewrites = [ ("fold_constant_conditions", ConstantConditions.rewrite) ]

(* f takes a bool b, or an x : int(4) whose type gives its value *)
let val_f (source : string) : string =
  if String.is_substring source ~substring:"f(x)" then {| val f : int(4) -> int |} else {| val f : bool -> int |}

let test (name : string) ~(source : string) ~(expected : string) : test =
  RewriteTesting.test_rewrite rewrites ~prelude:(prelude @ [ val_f source ]) name ~source ~expected

let test_unchanged (name : string) ~(source : string) : test =
  RewriteTesting.test_unchanged rewrites ~prelude:(prelude @ [ val_f source ]) name ~source


let test_suite =
  "constant conditions" >::: [
    "folded" >::: [
      test "true"
        ~source:  {| function f(b) = if true then one() else two() |}
        ~expected:{| function f(b) = one() |};

      test "false"
        ~source:  {| function f(b) = if false then one() else two() |}
        ~expected:{| function f(b) = two() |};

      test "comparison of literals"
        ~source:  {| function f(b) = if gteq_int(32, 64) then one() else two() |}
        ~expected:{| function f(b) = two() |};

      test "comparison with a variable whose type gives its value"
        ~source:  {| function f(x) = if eq_int(x, 4) then one() else two() |}
        ~expected:{| function f(x) = one() |};

      test "each comparison"
        ~source:  {| function f(x) = if lt_int(x, 5) then if lteq_int(x, 4) then if gt_int(x, 3) then if neq_int(x, 5) then one() else two() else two() else two() else two() |}
        ~expected:{| function f(x) = one() |};

      test "negation"
        ~source:  {| function f(b) = if not_bool(false) then one() else two() |}
        ~expected:{| function f(b) = one() |};

      test "conjunction with a false side, the other unknown"
        ~source:  {| function f(b) = if and_bool(b, false) then one() else two() |}
        ~expected:{| function f(b) = two() |};

      test "disjunction with a true side, the other unknown"
        ~source:  {| function f(b) = if or_bool(true, b) then one() else two() |}
        ~expected:{| function f(b) = one() |};

      test "nested in a branch that stays"
        ~source:  {| function f(b) = if b then (if true then one() else two()) else two() |}
        ~expected:{| function f(b) = if b then one() else two() |};
    ];

    "left as they are" >::: [
      test_unchanged "unknown condition"
        ~source:{| function f(b) = if b then one() else two() |};

      test_unchanged "conjunction with a true side, the other unknown"
        ~source:{| function f(b) = if and_bool(true, b) then one() else two() |};

      test_unchanged "disjunction with a false side, the other unknown"
        ~source:{| function f(b) = if or_bool(b, false) then one() else two() |};

      (* the rewrite knows not_bool, and_bool and or_bool by name only *)
      test_unchanged "negation by a function of another name"
        ~source:{| function f(b) = if not(true) then one() else two() |};
    ];
  ]

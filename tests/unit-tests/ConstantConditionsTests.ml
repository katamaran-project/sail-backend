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
  {| function not(b) = not_bool(b) |};
  (* a function whose result type gives its value when that of its argument is known *)
  {| val is_wide : forall 'n. int('n) -> bool('n > 32) |};
  {| function is_wide(n) = gt_int(n, 32) |};
  (* a platform setting, which exclude-functions-as-value can fix *)
  {| val enabled : unit -> bool |};
  (* returns true, and writes a register, so Sail considers a call to it effectful *)
  {| register counter : int |};
  {| val count_true : unit -> bool(true) |};
  {| function count_true() = { counter = 1; true } |};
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

      (* the condition's type is bool(false) *)
      test "negation by a function of another name"
        ~source:  {| function f(b) = if not(true) then one() else two() |}
        ~expected:{| function f(b) = two() |};

      test "call whose result type gives its value"
        ~source:  {| function f(x) = if is_wide(x) then one() else two() |}
        ~expected:{| function f(x) = two() |};

      test "negation of a negation"
        ~source:  {| function f(b) = if not(not(false)) then one() else two() |}
        ~expected:{| function f(b) = two() |};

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

      test_unchanged "negation of an unknown condition"
        ~source:{| function f(b) = if not(b) then one() else two() |};

      (* folding it would drop the call's effect *)
      test_unchanged "condition with an effect, even if its type gives its value"
        ~source:{| function f(b) = if count_true() then one() else two() |};

      (* only what the condition's type says is used, not what the solver knows from the context *)
      RewriteTesting.test_unchanged rewrites ~prelude:(prelude @ [ {| val f : int -> int |} ]) "condition known only from an earlier assert"
        ~source:{| function f(x) = { assert(eq_int(x, 40), "x"); if is_wide(x) then one() else two() } |};
    ];

    (*
      A setting fixed by exclude-functions-as-value: ExcludedCalls replaces the call before this rewrite runs,
      but the types around it are still those of the call (the negation's type is bool(not('p)), not bool(false)),
      so the condition is typed again.
    *)
    "after an excluded call" >:: (fun _ ->
        let excluded = Map.of_alist_exn (module String) [ ("enabled", Configuration.FunctionExclusion.Value "true") ]
        in
        RewriteTesting.with_setting Configuration.excluded_functions excluded @@ fun () ->
          RewriteTesting.assert_rewritten
            (("replace_excluded_calls", Sail_katamaran_rewrites.ExcludedCalls.rewrite) :: rewrites)
            ~prelude:(prelude @ [ {| val f : bool -> int |} ])
            ~source:  {| function f(b) = if not(enabled()) then one() else two() |}
            ~expected:{| function f(b) = two() |});
  ]

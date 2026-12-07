open Base
open OUnit2

module ExcludedCalls     = Sail_katamaran_rewrites.ExcludedCalls
module FunctionExclusion = Configuration.FunctionExclusion


(*
   Each test runs a function f through Sail's type checker, attach_effects and ExcludedCalls.rewrite,
   with exclude-functions-as-value set as the test says, and compares f's body with that of the expected
   function (see RewriteTesting). With ~recheck, recheck_defs follows, as in the plugin.
*)

let prelude : string list = [
  {| default Order dec |};
  {| register counter : int |};
  {| val setting : unit -> int |};
  {| val choose : (int, int) -> int |};
  {| val check : int -> bool |};
  {| val plus : (int, int) -> int |};
  {| function plus(x, y) = x |};
  (* writes a register, so Sail considers a call to it effectful *)
  {| val count : int -> int |};
  {| function count(x) = { counter = x; x } |};
  {| val f : (int, int) -> int |};
  {| val internal_pick : forall ('a : Type). list('a) -> 'a |};
  {| union option ('a : Type) = { Some : 'a, None : unit } |};
  {| val lookup : int -> option(int) |};
]

let rewrites = [ ("replace_excluded_calls", ExcludedCalls.rewrite) ]

(* The rewrite followed by recheck_defs, as the plugin runs it *)
let rewrites_and_recheck = rewrites @ Libsail.Rewrites.instantiate_rewrites [ ("recheck_defs", []) ]

(* The exclusions, as exclude-functions-as-value and the other exclusions of the configuration set them *)
let exclusions (pairs : (string * FunctionExclusion.t) list) : FunctionExclusion.t Map.M(String).t =
  Map.of_alist_exn (module String) pairs

let excluding_as_value : (string * FunctionExclusion.t) list = [
  ("setting", Value "5");
  ("choose" , Value "7");
  ("check"  , Value "true");
]

let test
    ?(excluded : (string * FunctionExclusion.t) list = excluding_as_value)
    ?(recheck  : bool                                = false             )
    (name      : string                                                  )
    ~(source   : string                                                  )
    ~(expected : string                                                  ) : test
  =
  name >:: fun _ ->
    RewriteTesting.with_setting Configuration.excluded_functions (exclusions excluded) @@ fun () ->
      RewriteTesting.assert_rewritten (if recheck then rewrites_and_recheck else rewrites) ~prelude ~source ~expected

let test_unchanged
    ?(excluded : (string * FunctionExclusion.t) list = excluding_as_value)
    (name      : string                                                  )
    ~(source   : string                                                  ) : test
  =
  test ~excluded name ~source ~expected:source


let test_suite =
  "excluded calls" >::: [
    "replaced by their value" >::: [
      test "call without arguments"
        ~source:  {| function f(x, y) = plus(setting(), x) |}
        ~expected:{| function f(x, y) = plus(5, x) |};

      test "pure arguments are dropped"
        ~source:  {| function f(x, y) = choose(plus(x, y), y) |}
        ~expected:{| function f(x, y) = 7 |};

      test "an effectful argument is still computed"
        ~source:  {| function f(x, y) = choose(count(x), y) |}
        ~expected:{| function f(x, y) = let excluded_call_arguments = count(x) in 7 |};

      test "several effectful arguments are computed as a tuple"
        ~source:  {| function f(x, y) = choose(count(x), count(y)) |}
        ~expected:{| function f(x, y) = let excluded_call_arguments = (count(x), count(y)) in 7 |};

      test "value of another type than int"
        ~source:  {| function f(x, y) = if check(x) then x else y |}
        ~expected:{| function f(x, y) = if true then x else y |};
    ];

    (*
       The value is type-checked at the call's type, which recheck_defs does not know where it infers the
       type of an expression, as for the subject of a match: None() alone does not say what option holds.
    *)
    "type-checked again afterwards" >::: [
      test "a value whose type only the call gives, as the subject of a match"
        ~recheck:true
        ~excluded:[ ("lookup", Value "None()") ]
        ~source:  {| function f(x, y) = match lookup(x) { Some(z) => z, None() => y } |}
        ~expected:{| function f(x, y) = match (None() : option(int)) { Some(z) => z, None() => y } |};

      test "a value whose type only the call gives, bound by a let"
        ~recheck:true
        ~excluded:[ ("lookup", Value "None()") ]
        ~source:  {| function f(x, y) = { let r = lookup(x); match r { Some(z) => z, None() => y } } |}
        ~expected:{| function f(x, y) = { let r = (None() : option(int)); match r { Some(z) => z, None() => y } } |};

      test "an effectful argument with such a value"
        ~recheck:true
        ~excluded:[ ("lookup", Value "None()") ]
        ~source:  {| function f(x, y) = match lookup(count(x)) { Some(z) => z, None() => y } |}
        ~expected:{| function f(x, y) = match (let excluded_call_arguments = count(x) in None() : option(int)) { Some(z) => z, None() => y } |};
    ];

    "left as they are" >::: [
      test_unchanged "function that is not excluded"
        ~excluded:[]
        ~source:{| function f(x, y) = plus(setting(), x) |};

      test_unchanged "value that does not type-check at the call's type"
        ~excluded:[ ("setting", Value "true") ]
        ~source:{| function f(x, y) = plus(setting(), x) |};

      test_unchanged "value that does not parse"
        ~excluded:[ ("setting", Value "(") ]
        ~source:{| function f(x, y) = plus(setting(), x) |};

      test_unchanged "excluded as a failure"
        ~excluded:[ ("setting", Failure) ]
        ~source:{| function f(x, y) = plus(setting(), x) |};

      test_unchanged "excluded as a no-op"
        ~excluded:[ ("setting", NoOp) ]
        ~source:{| function f(x, y) = plus(setting(), x) |};

      test_unchanged "excluded as unconstrained"
        ~excluded:[ ("setting", Unconstrained) ]
        ~source:{| function f(x, y) = plus(setting(), x) |};
    ];
  ]

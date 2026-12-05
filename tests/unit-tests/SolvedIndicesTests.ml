open Base
open OUnit2

module SolvedIndices = Sail_katamaran_rewrites.SolvedIndices


(*
   Each test runs a function f through Sail's type checker, attach_effects and SolvedIndices.rewrite,
   and compares f's body with that of the expected function (see RewriteTesting).
*)

let prelude : string list = [
  {| default Order dec |};
  {| type bits('n) = bitvector('n) |};
  {| register counter : int |};
  {| val eq_int : forall 'n 'm. (int('n), int('m)) -> bool('n == 'm) |};
  {| val sub_atom : forall 'n 'm. (int('n), int('m)) -> int('n - 'm) |};
  {| val subrange_bits : forall 'n 'm 'o, 0 <= 'o <= 'm < 'n. (bits('n), int('m), int('o)) -> bits('m - 'o + 1) |};
  {| val bitvector_access : forall 'n 'm, 0 <= 'm < 'n. (bits('n), int('m)) -> bits(1) |};
  (* returns its argument, and writes a register, so Sail considers a call to it effectful *)
  {| val count : forall 'n. int('n) -> int('n) |};
  {| function count(x) = { counter = x; x } |};
]

let rewrites = [ ("literal_solved_indices", SolvedIndices.rewrite) ]

let test (signature : string) (name : string) ~(source : string) ~(expected : string) : test =
  RewriteTesting.test_rewrite rewrites ~prelude:(prelude @ [ signature ]) name ~source ~expected

let test_unchanged (signature : string) (name : string) ~(source : string) : test =
  RewriteTesting.test_unchanged rewrites ~prelude:(prelude @ [ signature ]) name ~source

(* n is any integer: the assert in each body tells Sail's solver its value *)
let val_slice = {| val f : (bits(64), int) -> bits(32) |}
let val_bit   = {| val f : (bits(64), int) -> bits(1) |}

(* n has several possible values *)
let val_range = {| val f : forall 'n, 1 <= 'n <= 64. (bits(64), int('n)) -> bits('n) |}


let test_suite =
  "solved indices" >::: [
    "made literals" >::: [
      test val_slice "slice index fixed by an assert"
        ~source:  {| function f(v, n) = { assert(eq_int(n, 32), "n"); subrange_bits(v, sub_atom(n, 1), 0) } |}
        ~expected:{| function f(v, n) = { assert(eq_int(n, 32), "n"); subrange_bits(v, 31, 0) } |};

      test val_slice "both indices"
        ~source:  {| function f(v, n) = { assert(eq_int(n, 32), "n"); subrange_bits(v, sub_atom(n, 1), sub_atom(n, 32)) } |}
        ~expected:{| function f(v, n) = { assert(eq_int(n, 32), "n"); subrange_bits(v, 31, 0) } |};

      test val_bit "index of a bit access"
        ~source:  {| function f(v, n) = { assert(eq_int(n, 3), "n"); bitvector_access(v, n) } |}
        ~expected:{| function f(v, n) = { assert(eq_int(n, 3), "n"); bitvector_access(v, 3) } |};
    ];

    "left as they are" >::: [
      test_unchanged val_slice "literal indices"
        ~source:{| function f(v, n) = subrange_bits(v, 31, 0) |};

      test_unchanged val_range "index with several possible values"
        ~source:{| function f(v, n) = subrange_bits(v, sub_atom(n, 1), 0) |};

      test_unchanged val_slice "effectful index"
        ~source:{| function f(v, n) = { assert(eq_int(n, 32), "n"); subrange_bits(v, sub_atom(count(n), 1), 0) } |};
    ];
  ]

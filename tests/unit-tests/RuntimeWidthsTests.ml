open Base
open OUnit2

module RuntimeWidths = Sail_katamaran_rewrites.RuntimeWidths


(*
   Each test runs a function f through Sail's type checker and RuntimeWidths.rewrite,
   and compares f's body with that of the expected function (see RewriteTesting).
*)

let prelude : string list = [
  {| default Order dec |};
  {| type bits('n) = bitvector('n) |};
  {| val sail_zeros : forall 'n, 'n >= 0. int('n) -> bits('n) |};
  {| val sail_ones : forall 'n, 'n >= 0. int('n) -> bits('n) |};
  {| val sail_zero_extend : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m) |};
  (* a model's own zero extension, which takes the width first *)
  {| val zero_extend : forall 'n 'm, 'm >= 'n. (int('m), bits('n)) -> bits('m) |};
  {| val truncate : forall 'm 'n, 0 <= 'm <= 'n. (bits('n), int('m)) -> bits('m) |};
  {| val bitvector_concat : forall 'n 'm. (bits('n), bits('m)) -> bits('n + 'm) |};
  {| val sail_shiftleft : forall 'n. (bits('n), int) -> bits('n) |};
  {| val not_vec : forall 'n. bits('n) -> bits('n) |};
  {| val and_vec : forall 'n. (bits('n), bits('n)) -> bits('n) |};
  {| val add_atom : forall 'n 'm. (int('n), int('m)) -> int('n + 'm) |};
  {| val subrange_bits : forall 'n 'm 'o, 0 <= 'o <= 'm < 'n. (bits('n), int('m), int('o)) -> bits('m - 'o + 1) |};
]

let rewrites = [ ("remove_runtime_widths", RuntimeWidths.rewrite) ]

let test (signature : string) (name : string) ~(source : string) ~(expected : string) : test =
  RewriteTesting.test_rewrite rewrites ~prelude:(prelude @ [ signature ]) name ~source ~expected

let test_unchanged (signature : string) (name : string) ~(source : string) : test =
  RewriteTesting.test_unchanged rewrites ~prelude:(prelude @ [ signature ]) name ~source


let test_truncated_zero_padding =
  "truncation of zero padding" >::: [
    test {| val f : forall 'n, 4 <= 'n <= 8. (bits(4), int('n)) -> bits(8) |} "padding longer than the prefix"
      ~source:  {| function f(x, n) = truncate(bitvector_concat(x, sail_zeros(n)), 8) |}
      ~expected:{| function f(x, n) = sail_shiftleft(sail_zero_extend(x, 8), n) |};

    test {| val f : forall 'n, 0 <= 'n <= 8. (bits(8), int('n)) -> bits(4) |} "result narrower than the prefix"
      ~source:  {| function f(x, n) = truncate(bitvector_concat(x, sail_zeros(n)), 4) |}
      ~expected:{| function f(x, n) = sail_shiftleft(truncate(x, 4), n) |};

    test {| val f : forall 'n, 4 <= 'n <= 8. (bits(2), bits(2), int('n)) -> bits(8) |} "prefix of several parts"
      ~source:  {| function f(x, y, n) = truncate(bitvector_concat(x, bitvector_concat(y, sail_zeros(n))), 8) |}
      ~expected:{| function f(x, y, n) = sail_shiftleft(sail_zero_extend(bitvector_concat(x, y), 8), n) |};

    test {| val f : forall 'n, 4 <= 'n <= 8. (bits(2), bits(2), int('n)) -> bits(8) |} "concatenation nested the other way"
      ~source:  {| function f(x, y, n) = truncate(bitvector_concat(bitvector_concat(x, y), sail_zeros(n)), 8) |}
      ~expected:{| function f(x, y, n) = sail_shiftleft(sail_zero_extend(bitvector_concat(x, y), 8), n) |};

    test_unchanged {| val f : (bits(4), int(4)) -> bits(8) |} "padding of known length"
      ~source:{| function f(x, n) = truncate(bitvector_concat(x, sail_zeros(n)), 8) |};

    test_unchanged {| val f : forall 'n 'k, 'n >= 2 & 'k >= 0. (bits('n), int('k)) -> bits(2) |} "prefix of unknown width"
      ~source:{| function f(x, k) = truncate(bitvector_concat(x, sail_zeros(k)), 2) |};
  ]


let test_zero_extended_ones =
  "zero extension of ones" >::: [
    test {| val f : forall 'n, 0 <= 'n <= 8. int('n) -> bits(8) |} "sail_zero_extend"
      ~source:  {| function f(n) = sail_zero_extend(sail_ones(n), 8) |}
      ~expected:{| function f(n) = not_vec(sail_shiftleft(sail_ones(8), n)) |};

    test {| val f : forall 'n, 0 <= 'n <= 8. int('n) -> bits(8) |} "zero_extend with the width first"
      ~source:  {| function f(n) = zero_extend(8, sail_ones(n)) |}
      ~expected:{| function f(n) = not_vec(sail_shiftleft(sail_ones(8), n)) |};

    test_unchanged {| val f : int(4) -> bits(8) |} "ones of known length"
      ~source:{| function f(n) = sail_zero_extend(sail_ones(n), 8) |};

    test_unchanged {| val f : forall 'n 'm, 0 <= 'n <= 'm. (int('n), int('m)) -> bits('m) |} "result of unknown width"
      ~source:{| function f(n, m) = sail_zero_extend(sail_ones(n), m) |};
  ]


let test_zero_extended_low_slice =
  "zero extension of a low slice" >::: [
    test {| val f : forall 'h, 0 <= 'h <= 15. (bits(32), int('h)) -> bits(16) |} "result narrower than the bitvector"
      ~source:  {| function f(v, h) = sail_zero_extend(subrange_bits(v, h, 0), 16) |}
      ~expected:{| function f(v, h) = truncate(and_vec(v, not_vec(sail_shiftleft(sail_ones(32), add_atom(h, 1)))), 16) |};

    test {| val f : forall 'h, 0 <= 'h <= 7. (bits(8), int('h)) -> bits(16) |} "result wider than the bitvector"
      ~source:  {| function f(v, h) = zero_extend(16, subrange_bits(v, h, 0)) |}
      ~expected:{| function f(v, h) = sail_zero_extend(and_vec(v, not_vec(sail_shiftleft(sail_ones(8), add_atom(h, 1)))), 16) |};

    test_unchanged {| val f : (bits(32), int(7)) -> bits(16) |} "known high index"
      ~source:{| function f(v, h) = sail_zero_extend(subrange_bits(v, h, 0), 16) |};

    test_unchanged {| val f : forall 'h, 1 <= 'h <= 15. (bits(32), int('h)) -> bits(16) |} "low index other than 0"
      ~source:{| function f(v, h) = sail_zero_extend(subrange_bits(v, h, 1), 16) |};
  ]


let test_suite =
  "run-time widths" >::: [
    test_truncated_zero_padding;
    test_zero_extended_ones;
    test_zero_extended_low_slice;
  ]

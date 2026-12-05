open Base
open OUnit2

module Bitvector  = Nanosail.NanosailToMicrosail.Bitvector
module Expression = Nanosail.Ast.Expression
module Identifier = Nanosail.Ast.Identifier


(*
   Nanosail.NanosailToMicrosail.Bitvector.of_elements: how Sail's [e1, ..., en] is built in Rocq. Bits known at compile time
   are gathered into runs (literals); other elements stay expressions. Bit literals such as 0b1 are
   themselves bitvectors of one bit, so they appear here as Value (Bitvector [true]).
*)

(* the bit literal bitone or bitzero *)
let bit (value : bool) : Expression.t = Value (Bit value)

(* the bitvector literal 0b1 or 0b0, as Function.expression_of_literal gives it for a bit literal *)
let one_bit_literal (value : bool) : Expression.t = Value (Bitvector [ value ])

(* a variable b : bit, unknown at compile time *)
let variable (name : string) : Expression.t = Variable (Identifier.mk name, Bitvector (Constant (Z.of_int 1)))

let b = variable "b"
let c = variable "c"


let test_of_elements =
  let test (description : string) (elements : Expression.t list) (expected : Bitvector.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Bitvector.to_string ~cmp:Bitvector.equal expected (Bitvector.of_elements elements)
      end
  in
  "of_elements" >::: [
    test "[bitone, 0b0] is one literal"
      [ bit true; one_bit_literal false ]
      (Literal [ true; false ]);

    test "[] is a literal of size 0"
      []
      (Literal []);

    test "[0b1, [0b0, 0b1]] is flattened into one literal"
      [ one_bit_literal true; Bitvector [ one_bit_literal false; one_bit_literal true ] ]
      (Literal [ true; false; true ]);

    test "[b, 0b1, 0b0, c] has the run 10 between b and c"
      [ b; one_bit_literal true; one_bit_literal false; c ]
      (Concatenation [ Element b; Known [ true; false ]; Element c ]);

    test "[0b1, b, 0b0] starts and ends with a run"
      [ one_bit_literal true; b; one_bit_literal false ]
      (Concatenation [ Known [ true ]; Element b; Known [ false ] ]);

    test "[b, c] is two elements, without empty runs"
      [ b; c ]
      (Concatenation [ Element b; Element c ]);

    test "[0b1, [b, 0b0]] is flattened before the runs are formed"
      [ one_bit_literal true; Bitvector [ b; one_bit_literal false ] ]
      (Concatenation [ Known [ true ]; Element b; Known [ false ] ]);

    test "a literal of two bits [0b10] is an element, not a run"
      [ Value (Bitvector [ true; false ]); bit true ]
      (Concatenation [ Element (Value (Bitvector [ true; false ])); Known [ true ] ]);
  ]


let test_suite =
  "Bitvector" >::: [
    test_of_elements;
  ]

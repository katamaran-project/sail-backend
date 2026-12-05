open Base
open OUnit2

module Numeric    = Nanosail.Ast.Numeric
module Identifier = Nanosail.Ast.Identifier


(*
   Ast.Numeric.Expression.normalise_linear: a linear numeric expression as the sum of its variables, each
   with its coefficient, and its constant. In these tests 'n and 'm are size variables.
*)

type t = Numeric.Expression.t

let constant (value : int) : t = Constant (Z.of_int value)
let var_n : t = Var (Identifier.mk "kid__n")
let var_m : t = Var (Identifier.mk "kid__m")

let ( + ) (left : t) (right : t) : t = BinaryOperation (Add, left, right)
let ( - ) (left : t) (right : t) : t = BinaryOperation (Sub, left, right)
let ( * ) (left : t) (right : t) : t = BinaryOperation (Mul, left, right)

let to_string (expression : t option) : string =
  Option.value_map expression ~default:"not linear" ~f:Numeric.Expression.to_string


let test_normalise_linear =
  let test (description : string) (expression : t) (expected : t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Numeric.Expression.equal) expected (Numeric.Expression.normalise_linear expression)
      end
  in
  "normalise_linear" >::: [
    test "('n - 1) - (0 - 1) is 'n" ((var_n - constant 1) - (constant 0 - constant 1)) (Some var_n);

    test "'n + 3 stays 'n + 3" (var_n + constant 3) (Some (var_n + constant 3));

    test "'n - 3 stays 'n - 3" (var_n - constant 3) (Some (var_n - constant 3));

    test "2 * 'n - 'n + 3 is 'n + 3" (((constant 2 * var_n) - var_n) + constant 3) (Some (var_n + constant 3));

    test "'n * 2 is 2 * 'n" (var_n * constant 2) (Some (constant 2 * var_n));

    test "'n - 'n + 4 is 4" ((var_n - var_n) + constant 4) (Some (constant 4));

    test "-('n) is -1 * 'n" (Neg var_n) (Some (constant (-1) * var_n));

    test "'n + 'm + 'n keeps the variables in order of first appearance: 2 * 'n + 'm"
      ((var_n + var_m) + var_n) (Some ((constant 2 * var_n) + var_m));

    test "'n * 'm is not linear" (var_n * var_m) None;

    test "'n / 2 is not linear" (BinaryOperation (Div, var_n, constant 2)) None;

    test "2 ^ 'n is not linear" (PowerOf2 var_n) None;
  ]


let test_suite =
  "LinearNormalisation" >::: [
    test_normalise_linear;
  ]

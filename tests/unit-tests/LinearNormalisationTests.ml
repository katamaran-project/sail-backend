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


(*
   Ast.Numeric.Expression.normalise_polynomial: a numeric expression without divisions or powers as the sum
   of its products of variables, each with its coefficient, and its constant. 'o and 's are size variables too.
*)
let test_normalise_polynomial =
  let var_o : t = Var (Identifier.mk "kid__o")
  and var_s : t = Var (Identifier.mk "kid__s")
  in
  let test (description : string) (expression : t) (expected : t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Numeric.Expression.equal) expected (Numeric.Expression.normalise_polynomial expression)
      end
  in
  "normalise_polynomial" >::: [
    (* the width of data[(8 * ('o + 1) * 's) - 1 .. 8 * 'o * 's], a piece of width 's bytes at offset 'o *)
    test "((8 * ('o + 1) * 's - 1) - 8 * 'o * 's) + 1 is 8 * 's: the products of 'o and 's cancel"
      ((((constant 8 * (var_o + constant 1)) * var_s - constant 1) - (constant 8 * var_o) * var_s) + constant 1)
      (Some (constant 8 * var_s));

    test "'n * 'm - 'm * 'n is 0: the order of the factors does not matter"
      ((var_n * var_m) - (var_m * var_n)) (Some (constant 0));

    test "('n + 1) * ('n - 1) is 'n * 'n - 1"
      ((var_n + constant 1) * (var_n - constant 1)) (Some ((var_n * var_n) - constant 1));

    test "2 * 'n * 'm + 'n keeps the product, its factors sorted by name: 2 * ('m * 'n) + 'n"
      (((constant 2 * var_n) * var_m) + var_n) (Some ((constant 2 * (var_m * var_n)) + var_n));

    test "'n * 'm is 'm * 'n: the factors of a product are sorted by name"
      (var_n * var_m) (Some (var_m * var_n));

    test "2 * 3 is 6" (constant 2 * constant 3) (Some (constant 6));

    (* on a linear expression, the same as normalise_linear *)
    test "('n - 1) - (0 - 1) is 'n" ((var_n - constant 1) - (constant 0 - constant 1)) (Some var_n);
    test "2 * 'n - 'n + 3 is 'n + 3" (((constant 2 * var_n) - var_n) + constant 3) (Some (var_n + constant 3));
    test "'n + 'm + 'n is 2 * 'n + 'm" ((var_n + var_m) + var_n) (Some ((constant 2 * var_n) + var_m));
    test "-('n) is -1 * 'n" (Neg var_n) (Some (constant (-1) * var_n));

    test "'n / 2 has no normal form" (BinaryOperation (Div, var_n, constant 2)) None;
    test "'n % 2 has no normal form" (BinaryOperation (Mod, var_n, constant 2)) None;
    test "2 ^ 'n has no normal form" (PowerOf2 var_n) None;
    test "'n * 2 ^ 'm has no normal form" (var_n * PowerOf2 var_m) None;
  ]


let test_suite =
  "LinearNormalisation" >::: [
    test_normalise_linear;
    test_normalise_polynomial;
  ]

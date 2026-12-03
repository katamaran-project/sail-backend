open Base
open OUnit2

module Type       = Nanosail.Ast.Type
module Identifier = Nanosail.Ast.Identifier
module Numeric    = Nanosail.Ast.Numeric


(*
   Numeric.Expression.substitute and the substitutions built on it: an identifier the substitution
   does not replace keeps its constructor, so a size variable 'n (Var kid__n) stays a Var and a value
   identifier (Id) stays an Id. A monomorph of index : forall 'n 'i. (bits('n), int('i)) -> bits(1) for 'i = 5
   used to turn kid__n into Id kid__n.
*)

let id = Identifier.mk

let kid (name : string) : Identifier.t = id ("kid__" ^ name)

let var (name : string) : Numeric.Expression.t = Var (kid name)

let constant (value : int) : Numeric.Expression.t = Constant (Z.of_int value)

let plus (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Numeric.Expression.t = BinaryOperation (Add, left, right)

(* replaces only kid__i, by 5, as a monomorphization request for 'i = 5 does *)
let only_i (identifier : Identifier.t) : Numeric.Expression.t option =
  if Identifier.equal identifier (kid "i") then Some (constant 5) else None


let test_substitute =
  let test (description : string) (substitution : Identifier.t -> Numeric.Expression.t option) (input : Numeric.Expression.t) (expected : Numeric.Expression.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Numeric.Expression.to_string ~cmp:Numeric.Expression.equal expected (Numeric.Expression.substitute substitution input)
      end
  in
  "substitute" >::: [
    test "'i is replaced, wherever it is"
      only_i (plus (var "i") (var "n")) (plus (constant 5) (var "n"));

    test "a size variable it does not replace stays a Var"
      only_i (var "n") (var "n");

    test "a value identifier it does not replace stays an Id"
      only_i (Id (id "xlen")) (Id (id "xlen"));

    test "an Id it names is replaced too"
      (fun identifier -> if Identifier.equal identifier (id "xlen") then Some (constant 32) else None)
      (plus (Id (id "xlen")) (var "n")) (plus (constant 32) (var "n"));
  ]


let test_size_variable_substitution =
  let test (description : string) (values : (Identifier.t * Z.t) list) (input : Type.t) (expected : Type.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Type.to_string ~cmp:Type.equal expected
          (Type.substitute_numeric_expression_identifier (Numeric.size_variable_substitution values) input)
      end
  in
  "size_variable_substitution" >::: [
    test "bits('n + 'm) with 'n = 8 becomes bits(8 + 'm), 'm still a Var"
      [ (kid "n", Z.of_int 8) ] (Bitvector (plus (var "n") (var "m"))) (Bitvector (plus (constant 8) (var "m")));

    test "bits('n + xlen) with 'n = 8 keeps xlen an Id"
      [ (kid "n", Z.of_int 8) ] (Bitvector (plus (var "n") (Id (id "xlen")))) (Bitvector (plus (constant 8) (Id (id "xlen"))));

    test "a monomorph's parameter type bits('n) with 'i = 5 keeps 'n a Var"
      [ (kid "i", Z.of_int 5) ] (Bitvector (var "n")) (Bitvector (var "n"));
  ]


let test_suite =
  "NumericSubstitution" >::: [
    test_substitute;
    test_size_variable_substitution;
  ]

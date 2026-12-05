open Base
open OUnit2

module TypeFamily     = Nanosail.Ast.TypeFamily
module Identifier     = Nanosail.Ast.Identifier
module Kind           = Nanosail.Ast.Kind
module TypeQuantifier = Nanosail.Ast.TypeQuantifier


(* Ast.TypeFamily: a union or record is a width family when it has exactly one parameter, of kind Int *)

let quantifier (parameters : (string * Kind.t) list) : TypeQuantifier.t =
  TypeQuantifier.TypeQuantifier (List.map parameters ~f:(fun (name, kind) -> (Identifier.mk name, kind)))


let test_parameters =
  let test (description : string) (parameters : (string * Kind.t) list) (expected : string list) =
    description >:: fun _ -> begin
        let actual = TypeFamily.parameters (quantifier parameters)
        in
        assert_equal
          ~printer:(String.concat ~sep:", ")
          ~cmp:(List.equal String.equal)
          expected
          (List.map ~f:Identifier.to_string actual);
        assert_equal ~printer:Bool.to_string (not (List.is_empty expected)) (TypeFamily.is_family (quantifier parameters))
      end
  in
  "parameters and is_family" >::: [
    test "no parameters"                    []                                            [];
    test "one size: S('m)"                  [ ("kid__m", Kind.Int) ]                      [ "kid__m" ];
    test "a type parameter"                 [ ("a", Kind.Type) ]                          [];
    test "a bool parameter"                 [ ("b", Kind.Bool) ]                          [];
    test "two sizes"                        [ ("kid__n", Kind.Int); ("kid__m", Kind.Int) ] [];
    test "a size and a type parameter"      [ ("kid__n", Kind.Int); ("a", Kind.Type) ]     [];
  ]


let test_suite =
  "TypeFamily" >::: [
    test_parameters;
  ]

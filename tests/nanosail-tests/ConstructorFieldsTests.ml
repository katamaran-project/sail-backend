open Base
open OUnit2

module ConstructorFields = Nanosail.Ast.ConstructorFields
module Type              = Nanosail.Ast.Type


(* Ast.ConstructorFields: the fields of a union constructor as one value *)

let test_of_fields =
  let test (description : string) (fields : string list) (expected : string ConstructorFields.t) =
    description >:: fun _ -> begin
        assert_equal
          ~printer:(ConstructorFields.to_string Fn.id)
          ~cmp:(ConstructorFields.equal String.equal)
          expected
          (ConstructorFields.of_fields fields)
      end
  in
  "of_fields" >::: [
    test "no field"       []                     NoField;
    test "one field"      [ "a" ]                (OneField "a");
    test "two fields"     [ "a"; "b" ]           (Pair ("a", "b"));
    test "three fields"   [ "a"; "b"; "c" ]      (Tuple [ "a"; "b"; "c" ]);
    test "four fields"    [ "a"; "b"; "c"; "d" ] (Tuple [ "a"; "b"; "c"; "d" ]);
  ]


let test_packed_type =
  let test (description : string) (field_types : Type.t list) (expected : Type.t) =
    description >:: fun _ -> begin
        assert_equal
          ~printer:(fun typ -> Nanosail.FExpr.to_string @@ Type.to_fexpr typ)
          ~cmp:Type.equal
          expected
          (ConstructorFields.packed_type field_types)
      end
  in
  "packed_type" >::: [
    test "no field is unit"               []                                          Unit;
    test "one field is itself"            [ Bool ]                                    Bool;
    test "a unit field is unit"           [ Unit ]                                    Unit;
    test "two fields are a pair"          [ Bool; String ]                            (Tuple [ Bool; String ]);
    test "three fields are a tuple"       [ Bool; String; Bit ]                       (Tuple [ Bool; String; Bit ]);
  ]


let test_suite =
  "ConstructorFields" >::: [
    test_of_fields;
    test_packed_type;
  ]

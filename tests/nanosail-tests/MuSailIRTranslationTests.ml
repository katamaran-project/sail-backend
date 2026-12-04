open Base
open OUnit2

module Exp         = Nanosail.MuSailIR.Exp
module Translation = Nanosail.MuSailIR.Translation
module Ast         = Nanosail.Ast
module Expression  = Nanosail.Ast.Expression
module Identifier  = Nanosail.Ast.Identifier
module ValueNames  = Nanosail.Ast.ValueNames


(*
   MuSailIR.Translation: what nanosail expressions become in the muSail IR. In these tests, the program has

     type width : Int = 32      and   let width = 64     so the value width is named width_value in Rocq
     type size and type size                              two types named size: the value size cannot be named
     union U('n) = { ... }                                a width family, with the parameter kid__n
     union V = { ... }                                    a union without parameters
     union W twice                                        a union defined twice
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

let x : Expression.t = Variable (id "x", Int None)
let y : Expression.t = Variable (id "y", Int None)
let b : Expression.t = Variable (id "b", Bit)
let c : Expression.t = Variable (id "c", Bit)

let bit (value : bool) : Expression.t = Value (Bit value)

let context : Translation.context = {
  value_names      = Identifier.Map.of_alist_exn [ (id "width", ValueNames.Renamed (id "width_value")); (id "size", ValueNames.Ambiguous) ];
  union_parameters = (fun identifier ->
      match Identifier.to_string identifier with
      | "U" -> Ok [ id "kid__n" ]
      | "W" -> Error "expected exactly one matching definition"
      | _   -> Ok []
    );
}

let test (description : string) (expression : Expression.t) (expected : Exp.t) =
  description >:: fun _ -> begin
      assert_equal ~printer:Exp.to_string ~cmp:Exp.equal expected (Translation.of_expression ~context expression)
    end


let test_values =
  "values" >::: [
    test "4 is an integer literal" (int 4) (Int (Z.of_int 4));

    test "true is a boolean literal" (Value (Bool true)) (Bool true);

    test "a bit is a bit, a bitvector(1)" (bit true) (Bit true);

    test "an enum value has its type: exp_val (ty.enum E) A"
      (Value (Enum { type_identifier = id "E"; constructor_identifier = id "A" }))
      (Value { typ = Enum (id "E"); value = Enum { type_identifier = id "E"; constructor_identifier = id "A" } });

    test "a bitvector value cannot be translated: a hole" (Value (Bitvector [ true ])) (Hole { message = None });
  ]


let test_variables =
  "variables" >::: [
    test "a local variable" x (Variable (id "x"));

    test "a top-level value keeps its name if no type has it"
      (TopLevelValue (id "limit", Int None)) (TopLevelValue { typ = Int None; rocq_name = id "limit" });

    test "a top-level value named like a type is renamed: width_value"
      (TopLevelValue (id "width", Int None)) (TopLevelValue { typ = Int None; rocq_name = id "width_value" });

    test "a top-level value named like two types cannot be named: the translation fails"
      (TopLevelValue (id "size", Int None)) (Failure "expected exactly one matching definition");
  ]


let test_operations =
  "operations" >::: [
    test "x + 1" (BinaryOperation (Plus, x, int 1)) (BinaryOperation { operator = Plus; left = Variable (id "x"); right = Int Z.one });

    test "x <=s y, a signed bitvector comparison"
      (BinaryOperation (BitvectorComparison (Signed, LessThanOrEqualTo), x, y))
      (BinaryOperation { operator = BitvectorComparison (Signed, LessThanOrEqualTo); left = Variable (id "x"); right = Variable (id "y") });

    test "-x is a negation" (UnaryOperation (Neg, x)) (Negation (Variable (id "x")));

    test "not x" (UnaryOperation (Not, x)) (Not (Variable (id "x")));
  ]


let test_constructors =
  let variant (type_name : string) (fields : Expression.t list) : Expression.t =
    Variant { type_identifier = id type_name; constructor_identifier = id "C"; fields }
  and union (type_name : string) (parameters : string list) (field : Exp.t) : Exp.t =
    Union { tag = { type_identifier = id type_name; parameters = List.map parameters ~f:id }; constructor_identifier = id "C"; field }
  in
  "constructors" >::: [
    test "C() of V has the field tt" (variant "V" []) (union "V" [] Unit);

    test "C(x) of V has the field x" (variant "V" [ x ]) (union "V" [] (Variable (id "x")));

    test "C(x, y) of V has the pair of x and y as its field"
      (variant "V" [ x; y ]) (union "V" [] (BinaryOperation { operator = Pair; left = Variable (id "x"); right = Variable (id "y") }));

    test "C(x, y, 1) of V has the tuple as its field"
      (variant "V" [ x; y; int 1 ]) (union "V" [] (Tuple [ Variable (id "x"); Variable (id "y"); Int Z.one ]));

    test "C(x) of the family U has U's parameter in its tag" (variant "U" [ x ]) (union "U" [ "kid__n" ] (Variable (id "x")));

    test "C(x) of W, defined twice: the translation fails" (variant "W" [ x ]) (Failure "expected exactly one matching definition");

    test "a record of a family has its indices simplified: (Rs 8), not (Rs (2 * 4))"
      (Record { type_identifier = id "S"; indices = [ BinaryOperation (Mul, Constant (Z.of_int 2), Constant (Z.of_int 4)) ]; fields = [ id "a" ] })
      (Record { type_identifier = id "S"; indices = [ Constant (Z.of_int 8) ]; fields = [ id "a" ] });

    test "inl(x) of int + bool has the type of the other side, bool"
      (Injection { side = Left; left_type = Int None; right_type = Bool; value = x })
      (Injection { side = Left; other_type = Bool; value = Variable (id "x") });

    test "inr(x) of bool + int has the type of the other side, bool"
      (Injection { side = Right; left_type = Bool; right_type = Int None; value = x })
      (Injection { side = Right; other_type = Bool; value = Variable (id "x") });
  ]


let test_bitvectors =
  let append (low_width : int) (high_width : int) (low : Exp.t) (high : Exp.t) : Exp.t =
    BinaryOperation { operator = BitvectorAppend { low_width; high_width }; left = low; right = high }
  in
  "bitvectors" >::: [
    test "[0b1, 0b0] is the literal 0b10" (Bitvector [ bit true; bit false ]) (BitvectorLiteral [ true; false ]);

    test "[b, 0b1, 0b0, c] is (b @ 0b10) @ c, appended from c, the least significant"
      (Bitvector [ b; bit true; bit false; c ])
      (append 3 1 (append 1 2 (Variable (id "c")) (BitvectorLiteral [ true; false ])) (Variable (id "b")));
  ]


let test_suite =
  "MuSailIR.Translation" >::: [
    test_values;
    test_variables;
    test_operations;
    test_constructors;
    test_bitvectors;
  ]

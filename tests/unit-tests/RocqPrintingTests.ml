open ExtBase
open OUnit2


module Ast         = Nanosail.Ast
module Exp         = Microsail.Ast.Exp
module Stm         = Microsail.Ast.Stm
module Ty          = Microsail.Ast.Ty
module Expressions = Microsail.Rocq.Expressions
module Statements  = Microsail.Rocq.Statements


(*
   Microsail.Rocq prints microsail: here, the nodes of a branch that Sail's flow typing specialises
   (Exp.Cast, Stm.DecideEquality and Stm.DecideFacts), printed for an empty program.
*)

let id = Ast.Identifier.mk

let kid_n = id "kid__n"

let render (document : PP.t Microsail.Rocq.GenerationContext.t) : string =
  PP.to_string @@ Microsail.Rocq.GenerationContext.generate document

let lines (strings : string list) : string =
  String.concat ~sep:"\n" strings

let test_expression (description : string) (expression : Exp.t) (expected : string) =
  description >:: fun _ -> begin
      assert_equal ~printer:Fn.id expected (render @@ Expressions.pp_exp expression)
    end

let test_statement (description : string) (statement : Stm.t) (expected : string) =
  description >:: fun _ -> begin
      assert_equal ~printer:Fn.id expected (render @@ Statements.pp_stm statement)
    end

(* ty.bvec kid__n and ty.bvec kid__m, as functions of kid__n and kid__m *)
let step (variable : string) : Exp.cast_step =
  { variable = id variable; family = Bitvector (Size (Var (id variable))) }


let test_cast =
  "casts" >::: [
    test_expression "one step: sail_cast with the proof Heq_kid__n"
      (Cast { steps = [ step "kid__n" ]; backwards = false; operand = Variable (id "v") })
      "(sail_cast (fun kid__n => ty.bvec (kid__n)) Heq_kid__n (exp_var \"v\"))";

    test_expression "backwards: the proof is (eq_sym Heq_kid__n)"
      (Cast { steps = [ step "kid__n" ]; backwards = true; operand = Variable (id "v") })
      "(sail_cast (fun kid__n => ty.bvec (kid__n)) (eq_sym Heq_kid__n) (exp_var \"v\"))";

    test_expression "two steps: the first step is innermost"
      (Cast { steps = [ step "kid__n"; step "kid__m" ]; backwards = false; operand = Variable (id "v") })
      "(sail_cast (fun kid__m => ty.bvec (kid__m)) Heq_kid__m (sail_cast (fun kid__n => ty.bvec (kid__n)) Heq_kid__n (exp_var \"v\")))";
  ]


let test_decisions =
  let unit : Stm.t = Expression Unit
  and fails : Stm.t = Fail { typ = Unit; message = "unreachable" }
  in
  "decisions" >::: [
    test_statement "an equality: a match on PeanoNat.Nat.eq_dec, whose left case names the proof"
      (DecideEquality { variable = kid_n; value = Z.of_int 8; when_equal = unit; otherwise = fails })
      (lines [
          "(match PeanoNat.Nat.eq_dec kid__n 8 with";
          " | left Heq_kid__n => stm_exp (exp_val (ty.unit) (tt))";
          " | right _         => stm_fail (ty.unit) \"unreachable\"";
          " end)";
        ]);

    test_statement "facts: a match on sail_decide of their conjunction"
      (DecideFacts { facts = [ GreaterThan (Var kid_n, Constant (Z.of_int 4)) ]; when_true = unit; otherwise = fails })
      (lines [
          "(match sail_decide (4 <? Z.of_nat kid__n)%Z with";
          " | left Hfact => stm_exp (exp_val (ty.unit) (tt))";
          " | right _    => stm_fail (ty.unit) \"unreachable\"";
          " end)";
        ]);
  ]


(* The Rocq type of a muSail type's values, Val σ (see Type.pp_value_type), next to the muSail type itself *)
let test_value_types =
  let test (description : string) (typ : Ty.t) ~(ty : string) ~(value_type : string) =
    description >:: fun _ -> begin
        assert_equal ~printer:Fn.id ty         (render @@ Microsail.Rocq.Typ.pp_ty typ);
        assert_equal ~printer:Fn.id value_type (render @@ Microsail.Rocq.Typ.pp_value_type typ)
      end
  in
  "value types" >::: [
    test "an int" Int ~ty:"ty.int" ~value_type:"Z";
    test "a bitvector of width 8" (Bitvector (Size (Constant (Z.of_int 8)))) ~ty:"ty.bvec (8)" ~value_type:"bv 8";
    test "a pair" (Prod (Int, Bool)) ~ty:"ty.prod (ty.int) (ty.bool)" ~value_type:"(Z * Datatypes.bool)%type";
    test "a tuple of three: Katamaran's EnvRec starts with unit" (Tuple [ Int; Bool; Unit ])
      ~ty:(lines [ "ty.tuple ["; "           ty.int;"; "           ty.bool;"; "           ty.unit"; "         ]" ])
      ~value_type:"(unit * Z * Datatypes.bool * Datatypes.unit)%type";
    test "a record family at the index 4" (Record { identifier = id "S"; index = Some (Size (Constant (Z.of_int 4))) })
      ~ty:"ty.record (RS 4)" ~value_type:"S (4)";
    test "a list of ints" (List Int) ~ty:"(ty.list (ty.int))" ~value_type:"list (Z)";
    test "a list of records: the element is one argument of ty.list" (List (Record { identifier = id "S"; index = None }))
      ~ty:"(ty.list (ty.record RS))" ~value_type:"list (S)";
    test "a list of lists" (List (List Bool)) ~ty:"(ty.list ((ty.list (ty.bool))))" ~value_type:"list (list (Datatypes.bool))";
  ]


(* The bounds on the values of arguments that a signature does not express, as the text of a comment *)
let test_argument_bounds =
  let module Numeric = Microsail.Ast.Numeric
  in
  let n : Numeric.Expression.t = Var (id "n")
  and l : Numeric.Expression.t = Var (id "kid__l")
  and zero : Numeric.Expression.t = Constant Z.zero
  in
  let test (description : string) (function_name : string) (bounds : Numeric.Constraint.t list) (expected : string) =
    description >:: fun _ ->
      assert_equal ~printer:Fn.id expected (PP.to_string @@ Microsail.Rocq.TypeLevelParameterPrinting.pp_argument_bounds (id function_name) bounds)
  in
  "argument bounds" >::: [
    test "to_bits: the argument n and the size kid__l" "to_bits"
      [ LessThanOrEqualTo (zero, n); LessThan (n, PowerOf2 l) ]
      "to_bits requires of its arguments: 0 <= n & n < 2 ^ kid__l";

    test "a sum and an equality" "f"
      [ Equal (BinaryOperation (Add, n, Constant Z.one), l) ]
      "f requires of its arguments: n + 1 == kid__l";
  ]


(*
   The name of a union constructor's kind (its entry in the union's Constructor enum).
   Rocq constructor names share one namespace, so constructors of different unions whose names
   differ only in case, such as Load and LOAD, need different kinds.
*)
let test_constructor_kinds =
  let kind (constructor : string) : string =
    Ast.Identifier.to_string @@ Microsail.Rocq.RocqIdentifier.reified_variant_constructor_name (id constructor)
  in
  let test (description : string) (constructor : string) (expected : string) =
    description >:: fun _ -> assert_equal ~printer:Fn.id expected (kind constructor)
  in
  "constructor kinds" >::: [
    test "K before the name" "Regidx" "KRegidx";
    test "capitals kept" "LOAD" "KLOAD";
    test "a lowercase name" "some" "Ksome";
    "Load and LOAD get different kinds" >:: (fun _ ->
        assert_bool "the kinds of Load and LOAD are equal" (not (String.equal (kind "Load") (kind "LOAD"))));
  ]


(*
   The names of the reified enums, records and unions (the entries of Enums, Records and Unions):
   E, R or U followed by the Sail name, its case kept, since Sail names are case-sensitive
*)
let test_reified_type_names =
  let test (description : string) (reify : Ast.Identifier.t -> Ast.Identifier.t) (name : string) (expected : string) =
    description >:: fun _ -> assert_equal ~printer:Fn.id expected (Ast.Identifier.to_string @@ reify (id name))
  in
  "reified type names" >::: [
    test "an enum"                          Microsail.Rocq.RocqIdentifier.reified_enum_name    "Privilege"        "EPrivilege";
    test "a record"                         Microsail.Rocq.RocqIdentifier.reified_record_name  "Mstatus"          "RMstatus";
    test "a union"                          Microsail.Rocq.RocqIdentifier.reified_variant_name "MemoryAccessType" "UMemoryAccessType";
    test "a lowercase name stays lowercase" Microsail.Rocq.RocqIdentifier.reified_variant_name "instruction"      "Uinstruction";
  ]


let test_suite =
  "Rocq printing" >::: [
    test_cast;
    test_decisions;
    test_value_types;
    test_argument_bounds;
    test_constructor_kinds;
    test_reified_type_names;
  ]

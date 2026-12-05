open Base
open OUnit2

module CompileTimeIntegers = Nanosail.NanosailToMicrosail.CompileTimeIntegers
module Ast                 = Nanosail.Ast
module Expression          = Nanosail.Ast.Expression
module Statement           = Nanosail.Ast.Statement
module Identifier          = Nanosail.Ast.Identifier


(*
   Nanosail.NanosailToMicrosail.CompileTimeIntegers: the value of an integer expression or statement, if it is known at compile
   time. The top-level values in these tests are

     let width = 32
     let name  = "core"
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

(* the local variable or top-level value x, of type int *)
let variable (name : string) : Expression.t = Variable (id name, Int None)

let plus  (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Plus , left, right)
let minus (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Minus, left, right)
let times (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Times, left, right)

(* let x = 4, as one scope binding; let x = f(), whose value is unknown, as x bound to None *)
let known   (name : string) (value : int) : Identifier.t * Z.t option = (id name, Some (Z.of_int value))
let unknown (name : string)               : Identifier.t * Z.t option = (id name, None)

let scope (bindings : (Identifier.t * Z.t option) list) : CompileTimeIntegers.scope =
  Identifier.Map.of_alist_exn bindings

(*
   The top-level values of the program let width = 32; let name = "core". The Sail definition paired
   with each is a dummy, which CompileTimeIntegers ignores. Built inside a test: type-checking the dummy
   needs the test runner's SMT handler.
*)
let top_level () : CompileTimeIntegers.top_level =
  let dummy =
    let ast, _ = EarlyReturnsTests.type_check [ {| val dummy : unit -> unit |} ]
    in
    List.last_exn ast.defs
  in
  let definitions : Ast.Definition.t list = [
    ValueDefinition { identifier = id "width"; value = Int (Z.of_int 32) };
    ValueDefinition { identifier = id "name" ; value = String "core" };
  ]
  in
  CompileTimeIntegers.top_level_of_program { Ast.Program.empty with definitions = List.map definitions ~f:(fun definition -> (dummy, definition)) }

let to_string (value : Z.t option) : string =
  Option.value_map value ~default:"unknown" ~f:Z.to_string

let expected (value : int) : Z.t option = Some (Z.of_int value)


let test_of_expression =
  let test (description : string) ?(bindings : (Identifier.t * Z.t option) list = []) (expression : Expression.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_expression ~scope:(scope bindings) ~top_level:(top_level ()) expression)
      end
  in
  "of_expression" >::: [
    test "a literal" (int 4) (expected 4);

    test "(2 + 3) * 4 - 1" (minus (times (plus (int 2) (int 3)) (int 4)) (int 1)) (expected 19);

    test "-(4)" (UnaryOperation (Neg, int 4)) (expected (-4));

    test "a local variable bound to 8" ~bindings:[ known "n" 8 ] (plus (variable "n") (int 1)) (expected 9);

    test "an unknown local in the left operand: unknown" ~bindings:[ unknown "n" ] (plus (variable "n") (int 1)) None;

    test "an unknown local in the right operand: unknown" ~bindings:[ unknown "n" ] (plus (int 1) (variable "n")) None;

    test "a variable that is no local falls back on the top-level value width" (variable "width") (expected 32);

    test "a top-level value" (TopLevelValue (id "width", Int None)) (expected 32);

    test "a local width bound to 8 hides the top-level width" ~bindings:[ known "width" 8 ] (variable "width") (expected 8);

    test "a local width of unknown value hides the top-level width too" ~bindings:[ unknown "width" ] (variable "width") None;

    test "a top-level value that is no integer is unknown" (variable "name") None;

    test "a variable neither local nor top-level is unknown" (variable "m") None;

    test "a comparison is not evaluated" (BinaryOperation (EqualTo, int 1, int 1)) None;
  ]


let test_of_statement =
  let test (description : string) ?(bindings : (Identifier.t * Z.t option) list = []) (statement : Statement.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_statement ~scope:(scope bindings) ~top_level:(top_level ()) statement)
      end
  in
  let let_in (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
    Let { binder = id binder; binding_statement_type = Int None; binding_statement; body_statement }
  in
  "of_statement" >::: [
    test "an expression" (Expression (int 4)) (expected 4);

    test "through a location and a cast" (Located (Shared.dummy_location, Cast (Expression (int 4), Int None))) (expected 4);

    test "make_the_value(4) is 4" (Call (id "make_the_value", [ int 4 ])) (expected 4);

    test "size_itself_int(4) is 4" (Call (id "size_itself_int", [ int 4 ])) (expected 4);

    test "another call is unknown" (Call (id "f", [ int 4 ])) None;

    test "let x = 4 in make_the_value(x + 4) is 8"
      (let_in "x" (Expression (int 4)) (Call (id "make_the_value", [ plus (variable "x") (int 4) ]))) (expected 8);

    test "let x = x + 1 in x sees the outer x in its bound value"
      ~bindings:[ known "x" 1 ]
      (let_in "x" (Expression (plus (variable "x") (int 1))) (Expression (variable "x"))) (expected 2);

    test "let width = f() in width hides the top-level width"
      (let_in "width" (Call (id "f", [])) (Expression (variable "width"))) None;
  ]


let let_in ?(typ : Ast.Type.t = Int None) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
  Let { binder = id binder; binding_statement_type = typ; binding_statement; body_statement }

let call (name : string) (arguments : Expression.t list) : Statement.t = Call (id name, arguments)

(* x = value, the assignment to a mutable variable *)
let assign (name : string) (value : int) : Statement.t = AssignVariable { variable_identifier = id name; assigned_value = Expression (int value) }


let test_of_let_binder =
  let test (description : string) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_let_binder ~scope:(scope []) ~top_level:(top_level ()) ~binder:(id binder) ~binding_statement ~body_statement)
      end
  in
  "of_let_binder" >::: [
    test "let x = 4 in f(x) binds x to 4" "x" (Expression (int 4)) (call "f" [ variable "x" ]) (expected 4);

    test "let x = 4 in { x = 5; f(x) } binds x to nothing known: the body assigns to it"
      "x" (Expression (int 4)) (Seq (assign "x" 5, call "f" [ variable "x" ])) None;

    test "let x = 4 in { y = 5; f(x) } binds x to 4: the body assigns to another variable"
      "x" (Expression (int 4)) (Seq (assign "y" 5, call "f" [ variable "x" ])) (expected 4);
  ]


let test_suite =
  "CompileTimeIntegers" >::: [
    test_of_expression;
    test_of_statement;
    test_of_let_binder;
  ]

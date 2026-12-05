open Base
open OUnit2

module CompileTimeStrings = Nanosail.NanosailToMicrosail.CompileTimeStrings
module Ast                = Nanosail.Ast
module Expression         = Nanosail.Ast.Expression
module Identifier         = Nanosail.Ast.Identifier


(*
   Nanosail.NanosailToMicrosail.CompileTimeStrings: the value of a string expression, if it is known at compile time. The
   top-level values in these tests are

     let unaligned = "unaligned access"
     let width     = 32
     let twice     = "first"
     let twice     = "second"

   (the last two are a name defined twice, which Sail rejects).
*)

let id = Identifier.mk

(*
   The top-level values above. The Sail definition paired with each is a dummy, which CompileTimeStrings
   ignores. Built inside a test: type-checking the dummy needs the test runner's SMT handler.
*)
let top_level () : CompileTimeStrings.top_level =
  let dummy =
    let ast, _ = EarlyReturnsTests.type_check [ {| val dummy : unit -> unit |} ]
    in
    List.last_exn ast.defs
  in
  let definitions : Ast.Definition.t list = [
    ValueDefinition { identifier = id "unaligned"; value = String "unaligned access" };
    ValueDefinition { identifier = id "width"    ; value = Int (Z.of_int 32) };
    ValueDefinition { identifier = id "twice"    ; value = String "first" };
    ValueDefinition { identifier = id "twice"    ; value = String "second" };
  ]
  in
  CompileTimeStrings.top_level_of_program { Ast.Program.empty with definitions = List.map definitions ~f:(fun definition -> (dummy, definition)) }

let to_string (value : string option) : string =
  Option.value_map value ~default:"unknown" ~f:(Printf.sprintf "%S")


let test_of_expression =
  let test (description : string) (expression : Expression.t) (expected : string option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal String.equal) expected
          (CompileTimeStrings.of_expression ~top_level:(top_level ()) expression)
      end
  in
  "of_expression" >::: [
    test "a literal" (Value (String "too large")) (Some "too large");

    test "a variable named after a top-level string value" (Variable (id "unaligned", String)) (Some "unaligned access");

    test "a top-level value" (TopLevelValue (id "unaligned", String)) (Some "unaligned access");

    test "a top-level value that is no string is unknown" (Variable (id "width", Int None)) None;

    test "a name defined twice is unknown" (Variable (id "twice", String)) None;

    test "a variable that is no top-level value is unknown" (Variable (id "message", String)) None;

    test "an integer literal is unknown" (Value (Int (Z.of_int 4))) None;
  ]


let test_suite =
  "CompileTimeStrings" >::: [
    test_of_expression;
  ]

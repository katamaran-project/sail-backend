open Base
open OUnit2

module ValueNames = Nanosail.NanosailToMicrosail.ValueNames
module Ast        = Nanosail.Ast
module Identifier = Nanosail.Ast.Identifier


(*
   Nanosail.NanosailToMicrosail.ValueNames: the Rocq names of a program's top-level values (Sail lets). A value that shares
   its name with a type gets the suffix _value, as in

     type width : Int = 32
     let width = sizeof(width)

   where the value becomes width_value; other values keep their name.
*)

let id = Identifier.mk

(* type name : Int = 32 *)
let numeric_type (name : string) : Ast.Definition.t =
  TypeDefinition (Abbreviation { identifier = id name; abbreviation = NumericExpression (TypeQuantifier [], Constant (Z.of_int 32)) })

(* enum name = { name_a } *)
let enum_type (name : string) : Ast.Definition.t =
  TypeDefinition (Enum { identifier = id name; cases = [ id (name ^ "_a") ] })

(* let name = 32 *)
let value (name : string) : Ast.Definition.t =
  ValueDefinition { identifier = id name; value = Int (Z.of_int 32) }

(*
   A program with the definitions; the Sail definition paired with each is a dummy, which ValueNames ignores.
   Built inside a test: type-checking the dummy needs the test runner's SMT handler.
*)
let program (definitions : Ast.Definition.t list) : Ast.Program.t =
  let dummy =
    let ast, _ = EarlyReturnsTests.type_check [ {| val dummy : unit -> unit |} ]
    in
    List.last_exn ast.defs
  in
  { Ast.Program.empty with definitions = List.map definitions ~f:(fun definition -> (dummy, definition)) }


let to_string (result : (Identifier.t, ValueNames.error) Result.t) : string =
  match result with
  | Ok identifier               -> Identifier.to_string identifier
  | Error (AmbiguousName name)  -> "ambiguous " ^ Identifier.to_string name

let equal (result : (Identifier.t, ValueNames.error) Result.t) (result' : (Identifier.t, ValueNames.error) Result.t) : bool =
  Result.equal Identifier.equal ValueNames.equal_error result result'


let test_rocq_name =
  let test (description : string) (definitions : Ast.Definition.t list) (name : string) (expected : (Identifier.t, ValueNames.error) Result.t) =
    description >:: fun _ -> begin
        let names = ValueNames.of_program (program definitions)
        in
        assert_equal ~printer:to_string ~cmp:equal expected (ValueNames.rocq_name names (id name))
      end
  in
  "rocq_name" >::: [
    test "a value without a type of the same name keeps its name"
      [ numeric_type "xlen"; value "xlen_bytes" ] "xlen_bytes" (Ok (id "xlen_bytes"));

    test "a value with a numeric type of the same name gets _value"
      [ numeric_type "width"; value "width" ] "width" (Ok (id "width_value"));

    test "a value with an enum of the same name gets _value too: every kind of type counts"
      [ enum_type "mode"; value "mode" ] "mode" (Ok (id "mode_value"));

    test "the type may come after the value"
      [ value "width"; numeric_type "width" ] "width" (Ok (id "width_value"));

    test "a name that is no type keeps its name"
      [ numeric_type "width" ] "other" (Ok (id "other"));

    test "a value named like two types cannot be named"
      [ numeric_type "mode"; enum_type "mode"; value "mode" ] "mode" (Error (AmbiguousName (id "mode")));
  ]


let test_of_program =
  "of_program" >::: [
    "every type name is in the table, with or without a value of its name" >:: (fun _ ->
        let names = ValueNames.of_program (program [ numeric_type "xlen"; numeric_type "width"; value "width"; value "xlen_bytes" ])
        in
        assert_bool "unexpected table"
          (ValueNames.equal names (Identifier.Map.of_alist_exn [
               (id "width", ValueNames.Renamed (id "width_value"));
               (id "xlen",           ValueNames.Renamed (id "xlen_value"));
             ])));
  ]


let test_suite =
  "ValueNames" >::: [
    test_rocq_name;
    test_of_program;
  ]

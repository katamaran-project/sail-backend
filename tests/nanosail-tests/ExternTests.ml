open Base
open OUnit2

module Extern     = Nanosail.Ast.Extern
module Ast        = Nanosail.Ast
module Type       = Nanosail.Ast.Type
module Identifier = Nanosail.Ast.Identifier


(*
   Ast.Extern: which externs of a program can become foreign functions. The Sail definitions are parsed
   and type-checked (with EarlyReturnsTests' helper); each val specification is paired with its nanosail
   signature, built by hand, as the translation pairs them in Ast.Program.
*)

let id = Identifier.mk

(* The Sail definitions of the sources, in order, without those of EarlyReturnsTests' prelude *)
let sail_definitions (sources : string list) : Nanosail.Sail.sail_definition list =
  let ast, _ = EarlyReturnsTests.type_check sources
  in
  List.drop ast.defs (List.length ast.defs - List.length sources)

(* A Sail val specification paired with its signature, and a Sail function body paired with nothing translated *)
type source =
  | Val      of string * string * Type.t list * Type.t (* source, name, parameter types, result type *)
  | Function of string                                 (* source *)

let program (sources : source list) : Ast.Program.t =
  let texts = List.map sources ~f:(function Val (text, _, _, _) -> text | Function text -> text)
  in
  let definitions =
    List.map2_exn (sail_definitions texts) sources ~f:(fun sail_definition source ->
        match source with
        | Val (_, name, parameter_types, result_type) -> begin
            let signature : Ast.Definition.t =
              TopLevelTypeConstraintDefinition {
                identifier      = id name;
                type_quantifier = TypeQuantifier [];
                typ             = Function { parameter_types; result_type };
                polymorphic     = false;
                monomorphs      = [];
              }
            in
            (sail_definition, signature)
          end
        | Function _ -> (sail_definition, Ast.Definition.IgnoredDefinition)
      )
  in
  { Ast.Program.empty with definitions }

let names (externs : Extern.t list) : string =
  String.concat ~sep:", " @@ List.map externs ~f:(fun (extern : Extern.t) -> Identifier.to_string extern.identifier)


(* val gcd_int = pure {_: "gcd_int"} : (int, int) -> int *)
let gcd_int = Val ({| val gcd_int = pure {_: "gcd_int"} : (int, int) -> int |}, "gcd_int", [ Int None; Int None ], Int None)

(* val read_device = monadic {c: "read_device"} : unit -> int *)
let read_device = Val ({| val read_device = monadic {c: "read_device"} : unit -> int |}, "read_device", [ Unit ], Int None)

(* an extern that the model also gives a body *)
let double = Val ({| val double = pure {_: "double"} : int -> int |}, "double", [ Int None ], Int None)
let double_body = Function {| function double(x) = x |}

(* an extern whose result type is a type variable: Rocq cannot construct a value of it *)
let pick = Val ({| val pick = pure {_: "pick"} : forall ('a : Type). list('a) -> 'a |}, "pick", [ List (TypeVariable (id "a")) ], TypeVariable (id "a"))

(* an extern with a vector type, which a FunX signature cannot have *)
let first = Val ({| val first = pure {_: "first"} : vector(2, int) -> int |}, "first", [ Vector (Int None, Constant (Z.of_int 2)) ], Int None)

(* a val specification without an extern binding *)
let plain = Val ({| val plain : int -> int |}, "plain", [ Int None ], Int None)


let test_of_program =
  let test (description : string) (sources : source list) (expected : string list) =
    description >:: fun _ -> begin
        assert_equal ~printer:Fn.id (String.concat ~sep:", " expected) (names @@ Extern.of_program @@ program sources)
      end
  in
  "of_program" >::: [
    test "externs without a body, in order"
      [ read_device; gcd_int ] [ "read_device"; "gcd_int" ];

    test "an extern with a Sail body is no foreign function"
      [ gcd_int; double; double_body ] [ "gcd_int" ];

    test "an extern whose result type is a type variable is no foreign function"
      [ pick; gcd_int ] [ "gcd_int" ];

    test "an extern with a type muSail cannot express is no foreign function"
      [ first ] [];

    test "a val specification without an extern binding is no extern"
      [ plain ] [];
  ]


let test_table =
  (* built inside each test: type-checking needs the test runner's SMT handler *)
  let table () = Extern.table_of_program @@ program [ gcd_int; read_device; double; double_body ]
  in
  "table" >::: [
    "find gives the extern" >:: (fun _ ->
        assert_equal ~printer:Fn.id "gcd_int" (names @@ Option.to_list @@ Extern.find (table ()) (id "gcd_int")));

    "find gives nothing for an extern with a body" >:: (fun _ ->
        assert_bool "double found" (Option.is_none @@ Extern.find (table ()) (id "double")));

    "among keeps the order of the Sail definitions, not of the names" >:: (fun _ ->
        assert_equal ~printer:Fn.id "gcd_int, read_device"
          (names @@ Extern.among (table ()) (Identifier.Set.of_list [ id "read_device"; id "gcd_int"; id "double" ])));
  ]


let test_suite =
  "Extern" >::: [
    test_of_program;
    test_table;
  ]

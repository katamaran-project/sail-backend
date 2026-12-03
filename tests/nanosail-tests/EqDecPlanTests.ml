open Base
open OUnit2

module EqDecPlan      = Nanosail.NanosailToMicrosail.EqDecPlan
module Ast            = Nanosail.Ast
module Identifier     = Nanosail.Ast.Identifier
module Kind           = Nanosail.Ast.Kind
module TypeQuantifier = Nanosail.Ast.TypeQuantifier
module TypeDefinition = Nanosail.Ast.Definition.Type


(*
   EqDecPlan: which EqDec instance each type definition gets, whether it needs Derive NoConfusion,
   and how the tag types Unions and Records are compared. The definitions below are built by hand.
*)

let id = Identifier.mk

let quantifier (parameters : (string * Kind.t) list) : TypeQuantifier.t =
  TypeQuantifier.TypeQuantifier (List.map parameters ~f:(fun (name, kind) -> (id name, kind)))

(* union name(parameters) = { A : unit, B : bool } *)
let variant (name : string) (parameters : (string * Kind.t) list) : TypeDefinition.Variant.t =
  {
    identifier      = id name;
    type_quantifier = quantifier parameters;
    constructors    = [ (id "A", [ Ast.Type.Unit ]); (id "B", [ Ast.Type.Bool ]) ];
  }

(* struct name(parameters) = { field : bool } *)
let record (name : string) (parameters : (string * Kind.t) list) : TypeDefinition.Record.t =
  {
    identifier      = id name;
    type_quantifier = quantifier parameters;
    fields          = [ (id "field", Ast.Type.Bool) ];
  }

let enum (name : string) : TypeDefinition.Enum.t =
  { identifier = id name; cases = [ id "X"; id "Y" ] }


let test_of_type_definition =
  let test (description : string) (type_definition : TypeDefinition.t) (expected : EqDecPlan.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:EqDecPlan.to_string ~cmp:EqDecPlan.equal expected (EqDecPlan.of_type_definition type_definition)
      end
  in
  "of_type_definition" >::: [
    test "enum is numbered"                                  (Enum (enum "color"))                                        Numbered;
    test "union without type parameters goes via its tag"    (Variant (variant "ast" []))                                 ViaTag;
    test "union with a type parameter is derived"            (Variant (variant "option" [ ("a", Kind.Type) ]))            Derived;
    test "union width family is derived"                     (Variant (variant "MemoryOpResult_bits" [ ("n", Kind.Int) ])) Derived;
    test "record is derived"                                 (Record (record "S" []))                                     Derived;
    test "record width family is derived"                    (Record (record "S" [ ("m", Kind.Int) ]))                    Derived;
  ]


let test_needs_no_confusion =
  let test (description : string) (type_definition : TypeDefinition.t) (expected : bool) =
    description >:: fun _ -> begin
        assert_equal ~printer:Bool.to_string expected (EqDecPlan.needs_no_confusion @@ EqDecPlan.of_type_definition type_definition)
      end
  in
  "needs_no_confusion" >::: [
    test "enum"                              (Enum (enum "color"))                              false;
    test "union without type parameters"     (Variant (variant "ast" []))                       false;
    test "union with a type parameter"       (Variant (variant "option" [ ("a", Kind.Type) ]))  true;
    test "record"                            (Record (record "S" []))                           true;
  ]


(* a union or record is a family when it has exactly one parameter, of kind Int (for this test) *)
let is_family (parameters : (string * Kind.t) list) : bool =
  match parameters with
  | [ (_, Kind.Int) ]                         -> true
  | [ (_, Kind.Type) ] | [ (_, Kind.Bool) ]   -> false
  | []                                        -> false
  | _ :: _ :: _                               -> false


let test_tags =
  let test (description : string) (definitions : (string * Kind.t) list list) (expected : EqDecPlan.Tags.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:EqDecPlan.Tags.to_string ~cmp:EqDecPlan.Tags.equal expected (EqDecPlan.Tags.of_definitions ~is_family definitions)
      end
  in
  "Tags.of_definitions" >::: [
    test "no definitions"            []                                              Numbered;
    test "no families"               [ []; [ ("a", Kind.Type) ] ]                     Numbered;
    test "one family among others"   [ []; [ ("n", Kind.Int) ]; [ ("a", Kind.Type) ] ] Indexed;
  ]


let test_needs_indexed_generic_definitions =
  let test (unions : EqDecPlan.Tags.t) (records : EqDecPlan.Tags.t) (expected : bool) =
    let description = Printf.sprintf "unions %s, records %s" (EqDecPlan.Tags.to_string unions) (EqDecPlan.Tags.to_string records)
    in
    description >:: fun _ -> begin
        assert_equal ~printer:Bool.to_string expected (EqDecPlan.Tags.needs_indexed_generic_definitions ~unions ~records)
      end
  in
  "Tags.needs_indexed_generic_definitions" >::: [
    test Numbered Numbered false;
    test Indexed  Numbered true;
    test Numbered Indexed  true;
    test Indexed  Indexed  true;
  ]


let test_suite =
  "EqDecPlan" >::: [
    test_of_type_definition;
    test_needs_no_confusion;
    test_tags;
    test_needs_indexed_generic_definitions;
  ]

open Base
open OUnit2

module EqDecPlan      = Microsail.Ast.EqDecPlan
module Kind           = Microsail.Ast.Kind
module TypeQuantifier = Microsail.Ast.TypeQuantifier
module TypeDefinition = Microsail.Ast.TypeDef


(*
   EqDecPlan: which EqDec instance each type definition gets, whether it needs Derive NoConfusion,
   and how the tag types Unions and Records are compared. The definitions below are built by hand.
*)

let id = Identifier.mk

let quantifier (parameters : (string * Kind.t) list) : TypeQuantifier.t =
  TypeQuantifier.TypeQuantifier (List.map parameters ~f:(fun (name, kind) -> (id name, kind)))

(* The size of a width family: n for a single parameter n of kind Int, as the translation decides it (see Nanosail.Ast.TypeFamily) *)
let family_parameters (parameters : (string * Kind.t) list) : Identifier.t list =
  match parameters with
  | [ (name, Int) ]               -> [ id name ]
  | [ (_, Type) ] | [ (_, Bool) ] -> []
  | []                            -> []
  | _ :: _ :: _                   -> []

(* union name(parameters) = { A : unit, B : bool } *)
let variant (name : string) (parameters : (string * Kind.t) list) : TypeDefinition.Variant.t =
  {
    identifier        = id name;
    type_quantifier   = quantifier parameters;
    family_parameters = family_parameters parameters;
    constructors      = [ (id "A", [ Microsail.Ast.Ty.Unit ]); (id "B", [ Microsail.Ast.Ty.Bool ]) ];
  }

(* struct name(parameters) = { field : bool } *)
let record (name : string) (parameters : (string * Kind.t) list) : TypeDefinition.Record.t =
  {
    identifier        = id name;
    type_quantifier   = quantifier parameters;
    family_parameters = family_parameters parameters;
    fields            = [ (id "field", Microsail.Ast.Ty.Bool) ];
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


let test_tags =
  let test_variants (description : string) (definitions : TypeDefinition.Variant.t list) (expected : EqDecPlan.Tags.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:EqDecPlan.Tags.to_string ~cmp:EqDecPlan.Tags.equal expected (EqDecPlan.Tags.of_variants definitions)
      end
  and test_records (description : string) (definitions : TypeDefinition.Record.t list) (expected : EqDecPlan.Tags.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:EqDecPlan.Tags.to_string ~cmp:EqDecPlan.Tags.equal expected (EqDecPlan.Tags.of_records definitions)
      end
  in
  "Tags" >::: [
    test_variants "no unions"                     []                                                                                     Numbered;
    test_variants "unions without families"       [ variant "ast" []; variant "option" [ ("a", Kind.Type) ] ]                             Numbered;
    test_variants "a union width family"          [ variant "ast" []; variant "MemoryOpResult_bits" [ ("n", Kind.Int) ] ]                Indexed;
    test_records  "records without families"      [ record "S" []; record "T" [ ("n", Kind.Int); ("m", Kind.Int) ] ]                     Numbered;
    test_records  "a record family"               [ record "S" [ ("m", Kind.Int) ] ]                                                     Indexed;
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

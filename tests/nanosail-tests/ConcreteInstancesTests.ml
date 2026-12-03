open Base
open OUnit2

module Ast                    = Nanosail.Ast
module Identifier             = Nanosail.Ast.Identifier
module Function               = Nanosail.Ast.Definition.Function
module TopLevelTypeConstraint = Nanosail.Ast.Definition.TopLevelTypeConstraint


(*
   Ast.Definition.Function.concrete_instances: the functions that become Rocq functions (a function, or its
   monomorphs), and TopLevelTypeConstraint.find_for_function/for_concrete_instances: their type constraints.
   The definitions are built by hand; only their names matter. A type constraint comes with a string,
   standing for its Sail definition.
*)

let id = Identifier.mk

(* function name() -> unit = () *)
let mk_function ?(monomorphs : Function.t list = []) (name : string) : Function.t =
  {
    function_name    = id name;
    function_type    = { parameters = []; return_type = Ast.Type.Unit };
    function_body    = Expression (Value Unit);
    polymorphic      = not (List.is_empty monomorphs);
    monomorphs;
    type_constraints = [];
  }

(* val name : unit *)
let mk_constraint ?(monomorphs : TopLevelTypeConstraint.t list = []) (name : string) : TopLevelTypeConstraint.t =
  {
    identifier      = id name;
    type_quantifier = Ast.TypeQuantifier.TypeQuantifier [];
    typ             = Ast.Type.Unit;
    polymorphic     = not (List.is_empty monomorphs);
    monomorphs;
  }

let function_names (functions : Function.t list) : string list =
  List.map functions ~f:(fun (f : Function.t) -> Identifier.to_string f.function_name)

let string_of_names (names : string list) : string =
  "[" ^ String.concat ~sep:"; " names ^ "]"


let test_concrete_instances =
  let test (description : string) (function_definition : Function.t) (expected : string list) =
    description >:: fun _ -> begin
        assert_equal ~printer:string_of_names ~cmp:(List.equal String.equal) expected (function_names @@ Function.concrete_instances function_definition)
      end
  in
  "Function.concrete_instances" >::: [
    test "a function without monomorphs is itself"         (mk_function "f")                                                       [ "f" ];
    test "a function with monomorphs is its monomorphs"    (mk_function "f" ~monomorphs:[ mk_function "f_8"; mk_function "f_16" ]) [ "f_8"; "f_16" ];
    test "a single monomorph replaces the function"        (mk_function "f" ~monomorphs:[ mk_function "f_8" ])                     [ "f_8" ];
  ]


(* the name of each instance, with the name and source of its constraint: f_8 (val f_8 from f.sail) *)
let describe_pairs (pairs : (Function.t * (string * TopLevelTypeConstraint.t) option) list) : string list =
  List.map pairs ~f:(fun ((f : Function.t), type_constraint) ->
      match type_constraint with
      | Some (source, c) -> Printf.sprintf "%s (val %s from %s)" (Identifier.to_string f.function_name) (Identifier.to_string c.identifier) source
      | None             -> Identifier.to_string f.function_name
    )


let test_find_for_function =
  let constraints =
    [ ("f.sail", mk_constraint "f"); ("g.sail", mk_constraint "g"); ("h1.sail", mk_constraint "h"); ("h2.sail", mk_constraint "h") ]
  in
  let test (description : string) (name : string) (expected : string option) =
    description >:: fun _ -> begin
        assert_equal
          ~printer:(fun source -> Option.value source ~default:"None")
          ~cmp:(Option.equal String.equal)
          expected
          (Option.map ~f:fst @@ TopLevelTypeConstraint.find_for_function (id name) constraints)
      end
  in
  "TopLevelTypeConstraint.find_for_function" >::: [
    test "the constraint of that name"          "g" (Some "g.sail");
    test "no constraint of that name"           "k" None;
    test "two constraints of that name: none"   "h" None;
  ]


let test_for_concrete_instances =
  let test (description : string) (function_definition : Function.t) (type_constraint : (string * TopLevelTypeConstraint.t) option) (expected : string list) =
    description >:: fun _ -> begin
        assert_equal
          ~printer:string_of_names
          ~cmp:(List.equal String.equal)
          expected
          (describe_pairs @@ TopLevelTypeConstraint.for_concrete_instances function_definition type_constraint)
      end
  in
  "TopLevelTypeConstraint.for_concrete_instances" >::: [
    test "function with its constraint"
      (mk_function "f") (Some ("f.sail", mk_constraint "f"))
      [ "f (val f from f.sail)" ];
    test "function without constraint"
      (mk_function "f") None
      [ "f" ];
    test "monomorphs get the constraint's monomorphs in order"
      (mk_function "f" ~monomorphs:[ mk_function "f_8"; mk_function "f_16" ])
      (Some ("f.sail", mk_constraint "f" ~monomorphs:[ mk_constraint "f_8"; mk_constraint "f_16" ]))
      [ "f_8 (val f_8 from f.sail)"; "f_16 (val f_16 from f.sail)" ];
    test "monomorphs without constraint"
      (mk_function "f" ~monomorphs:[ mk_function "f_8"; mk_function "f_16" ]) None
      [ "f_8"; "f_16" ];
    "monomorphs and constraint monomorphs that do not match in number" >:: (fun _ ->
        assert_raises
          (Invalid_argument "length mismatch in zip_exn: 2 <> 1")
          (fun () ->
             TopLevelTypeConstraint.for_concrete_instances
               (mk_function "f" ~monomorphs:[ mk_function "f_8"; mk_function "f_16" ])
               (Some ("f.sail", mk_constraint "f" ~monomorphs:[ mk_constraint "f_8" ]))));
  ]


let test_suite =
  "ConcreteInstances" >::: [
    test_concrete_instances;
    test_find_for_function;
    test_for_concrete_instances;
  ]

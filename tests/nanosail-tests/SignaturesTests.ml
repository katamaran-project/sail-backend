open Base
open OUnit2

module Signatures          = Nanosail.NanosailToMicrosail.Signatures
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters
module Ast                 = Nanosail.Ast
module Type                = Nanosail.Ast.Type
module Identifier          = Nanosail.Ast.Identifier
module Kind                = Nanosail.Ast.Kind


(*
   Nanosail.NanosailToMicrosail.Signatures: the signatures of a program's functions, computed once each.
   Whatever the table holds, find must give exactly TypeLevelParameters.of_function of the definition asked for.
   The functions are built by hand; a function f_n takes bits('n), so that its signature has the parameter kid__n.
*)

let id = Identifier.mk

(* function name(v : bits('size)) -> unit *)
let mk_function ?(monomorphs : Ast.Definition.Function.t list = []) (name : string) (size : string) : Ast.Definition.Function.t =
  {
    function_name    = id name;
    function_type    = { parameters = [ (id "v", Type.Bitvector (Var (id ("kid__" ^ size)))) ]; return_type = Unit };
    function_body    = Expression (Value Unit);
    polymorphic      = not (List.is_empty monomorphs);
    monomorphs;
    type_constraints = [];
  }

let parameter_names (signature : TypeLevelParameters.signature) : string list =
  List.map signature.parameters ~f:(fun (identifier, _) -> Identifier.to_string identifier)

let assert_parameters (expected : string list) (signature : TypeLevelParameters.signature) : unit =
  assert_equal ~printer:(String.concat ~sep:", ") ~cmp:(List.equal String.equal) expected (parameter_names signature)


let test_find =
  let f        = mk_function "f" "n"
  and g_8      = mk_function "g_8" "a"
  and g_16     = mk_function "g_16" "b"
  in
  let g        = mk_function "g" "p" ~monomorphs:[ g_8; g_16 ]
  in
  let signatures = Signatures.of_functions [ f; g ]
  in
  "find" >::: [
    "a function of the program" >:: (fun _ ->
        assert_parameters [ "kid__n" ] (Signatures.find signatures f));

    "a polymorphic function" >:: (fun _ ->
        assert_parameters [ "kid__p" ] (Signatures.find signatures g));

    "a monomorph" >:: (fun _ ->
        assert_parameters [ "kid__b" ] (Signatures.find signatures g_16));

    "a function that is not in the program" >:: (fun _ ->
        assert_parameters [ "kid__m" ] (Signatures.find signatures (mk_function "h" "m")));

    "another definition with the name of a function of the program" >:: (fun _ ->
        assert_parameters [ "kid__q" ] (Signatures.find signatures (mk_function "f" "q")));

    "two functions with the same name: the first is in the table, the second is computed afresh" >:: (fun _ ->
        let first  = mk_function "k" "x"
        and second = mk_function "k" "y"
        in
        let signatures = Signatures.of_functions [ first; second ]
        in
        assert_parameters [ "kid__x" ] (Signatures.find signatures first);
        assert_parameters [ "kid__y" ] (Signatures.find signatures second));
  ]


let test_suite =
  "Signatures" >::: [
    test_find;
  ]

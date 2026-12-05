open Base
open OUnit2

module TC         = Nanosail.SailToNanosail.TranslationContext
module Identifier = Nanosail.Ast.Identifier
open Monads.Notations.Star(TC)


(*
   TC.refers_to_top_level_value: a reference refers to the top-level value of its name
   unless a local variable of that name is in scope (TC.with_locals_in_scope).
*)
let sail_identifier (name : string) : Libsail.Ast.id =
  Libsail.Ast_util.mk_id name

(* Whether a reference to the given name refers to a top-level value, after storing the top-level values with the given names *)
let refers_to_top_level_value
    ~(top_level_values : string list)
    (name              : string     )
    (scope             : bool TC.t -> bool TC.t) : bool
  =
  let check =
    let* () =
      TC.iter top_level_values ~f:(fun value_name ->
          TC.store_definition @@ Nanosail.Ast.Definition.ValueDefinition { identifier = Identifier.mk value_name; value = Unit })
    in
    scope @@ TC.refers_to_top_level_value (sail_identifier name) (Identifier.mk name)
  in
  match TC.run check with
  | TC.Success (result, _) -> result
  | TC.Failure _           -> assert_failure "translation context failed"

let in_scope (names : string list) (action : bool TC.t) : bool TC.t =
  TC.with_locals_in_scope (List.map ~f:sail_identifier names) action

let test (name : string) (expected : bool) (actual : bool) =
  name >:: fun _ -> assert_equal ~printer:Bool.to_string expected actual


let test_suite =
  "top-level value scope" >::: [
    test "top-level value, nothing in scope"
      true  (refers_to_top_level_value ~top_level_values:[ "x" ] "x" Fn.id);
    test "local variable that is no top-level value"
      false (refers_to_top_level_value ~top_level_values:[ "x" ] "y" (in_scope [ "y" ]));
    test "unknown name"
      false (refers_to_top_level_value ~top_level_values:[ "x" ] "y" Fn.id);
    test "shadowed by a local variable in scope"
      false (refers_to_top_level_value ~top_level_values:[ "x" ] "x" (in_scope [ "x" ]));
    test "other local variables in scope"
      true  (refers_to_top_level_value ~top_level_values:[ "x" ] "x" (in_scope [ "y"; "z" ]));
    test "shadowed by an enclosing scope"
      false (refers_to_top_level_value ~top_level_values:[ "x" ] "x" (fun action -> in_scope [ "x" ] @@ in_scope [ "y" ] action));
    test "after the scope ends"
      true  (refers_to_top_level_value ~top_level_values:[ "x" ] "x" (fun action ->
          let* _ = in_scope [ "x" ] (TC.return true)
          in
          action));
  ]

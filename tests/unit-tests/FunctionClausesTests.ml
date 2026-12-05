open Base
open OUnit2

module S               = Libsail.Ast
module FunctionClauses = Sail_katamaran_rewrites.FunctionClauses


(*
   FunctionClauses.rewrite_bodies applies a rewrite to the bodies of the functions that are translated.
   The rewrite in these tests replaces each body it is given by (), so that the tests can see which bodies it got.
*)

let prelude : string list = [
  {| default Order dec |};
  {| val gt_int : forall 'n 'm. (int('n), int('m)) -> bool('n > 'm) |};
  {| val translated : int -> unit |};
  {| function translated(x) = { let y = x; () } |};
  {| val ignored : int -> unit |};
  {| function ignored(x) = { let y = x; () } |};
  {| val guarded : int -> unit |};
  {| function guarded(x if gt_int(x, 0)) = { let y = x; () } |};
  {| let limit : int = 5 |};
]

(* Replaces the body by () *)
let to_unit (body : Libsail.Type_check.tannot S.exp) : Libsail.Type_check.tannot S.exp =
  let S.E_aux (_, (location, annotation)) = body
  in
  S.E_aux (E_lit (L_aux (L_unit, location)), (location, annotation))

(* The program after rewrite_bodies with to_unit, with the function ignored excluded (and so ignored) *)
let rewritten () : Libsail.Type_check.typed_ast =
  let excluded = Map.of_alist_exn (module String) [ ("ignored", Configuration.FunctionExclusion.NoOp) ]
  in
  let result = ref None
  in
  RewriteTesting.with_setting Configuration.excluded_functions excluded (fun () ->
      let ast, env = RewriteTesting.type_check prelude
      in
      result := Some (fst @@ RewriteTesting.run_rewrites [ ("to_unit", FunctionClauses.rewrite_bodies to_unit) ] ast env));
  Option.value_exn !result

(* The body of a function's single clause, guarded or not, as Sail prints it *)
let body (name : string) (ast : Libsail.Type_check.typed_ast) : string =
  let S.Pat_aux (clause, _) = RewriteTesting.clause_of name ast
  in
  match clause with
  | Pat_exp (_, body)     -> RewriteTesting.to_string body
  | Pat_when (_, _, body) -> RewriteTesting.to_string body

(* The values of the top-level lets, as Sail prints them *)
let lets (ast : Libsail.Type_check.typed_ast) : string list =
  List.filter_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
      match definition with
      | DEF_let (_, value)         -> Some (RewriteTesting.to_string value)
      | DEF_fundef _             -> None
      | DEF_type _               -> None
      | DEF_constraint _         -> None
      | DEF_val _                -> None
      | DEF_register _           -> None
      | DEF_internal_mutrec _    -> None
      | DEF_impl _               -> None
      | DEF_mapdef _             -> None
      | DEF_outcome (_, _)       -> None
      | DEF_scattered _          -> None
      | DEF_measure (_, _, _)    -> None
      | DEF_loop_measures (_, _) -> None
      | DEF_instantiation (_, _) -> None
      | DEF_overload (_, _)      -> None
      | DEF_fixity (_, _, _)     -> None
      | DEF_default _            -> None
      | DEF_pragma (_, _)        -> None)


let test_body (name : string) ~(function_name : string) ~(rewritten_body : bool) : test =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    let original = body function_name @@ fst @@ RewriteTesting.type_check prelude
    in
    let expected = if rewritten_body then "()" else original
    in
    assert_equal ~printer:Fn.id expected (body function_name @@ rewritten ())


let test_suite =
  "function clauses" >::: [
    test_body "a translated function is rewritten"        ~function_name:"translated" ~rewritten_body:true;
    test_body "an ignored function is not"                ~function_name:"ignored"    ~rewritten_body:false;
    test_body "a clause with a guard is not"              ~function_name:"guarded"    ~rewritten_body:false;

    "a top-level let is not" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let original = lets @@ fst @@ RewriteTesting.type_check prelude
        in
        assert_equal ~printer:(String.concat ~sep:"; ") original (lets @@ rewritten ()));
  ]

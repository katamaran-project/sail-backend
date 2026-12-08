(*
   Helpers for the tests of Sail-to-Sail rewrites (sail_rewrites).

   A test gives Sail definitions as source, one definition per string. They are parsed and type-checked,
   the rewrites under test run on them, and the body of a function is compared, as Sail prints it,
   with the body of an expected function that went through the type checker the same way.
*)
open Base
open OUnit2

module S        = Libsail.Ast
module U        = Libsail.Ast_util
module R        = Libsail.Rewrites
module Rewriter = Libsail.Rewriter


(*
   Parses and type-checks the definitions, each given as source; the result is the AST, its environment,
   and the parsing context, which knows the type synonyms of the definitions
*)
let type_check_with_context (sources : string list) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t * Libsail.Initial_check.ctx =
  let definitions, context =
    List.fold sources ~init:([], Libsail.Initial_check.initial_ctx) ~f:(fun (definitions, context) source ->
        let definitions', context' = Libsail.Initial_check.defs_of_string Stdlib.__POS__ context source
        in
        (definitions @ definitions', context'))
  in
  let typed_definitions, env =
    try Libsail.Type_check.check_defs Libsail.Type_check.initial_env definitions with
    | Libsail.Type_error.Type_error (location, error) ->
       assert_failure (Printf.sprintf "%s: %s" (Libsail.Reporting.loc_to_string location) (fst (Libsail.Type_error.string_of_type_error error)))
  in
  ({ Libsail.Ast_defs.defs = typed_definitions; comments = [] }, env, context)


(* Parses and type-checks the definitions, each given as source; the result is the AST and its environment *)
let type_check (sources : string list) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t =
  let ast, env, _ = type_check_with_context sources
  in
  (ast, env)


(* Runs the rewrites on the AST, as the plugin runs its own (see sail_plugin/Rewrites.ml) *)
let run_rewrites
    ?(context : Libsail.Initial_check.ctx = Libsail.Initial_check.initial_ctx)
    (rewrites : R.rewrite_sequence           )
    (ast      : Libsail.Type_check.typed_ast )
    (env      : Libsail.Type_check.Env.t     ) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t
  =
  let effect_info = Libsail.Effects.infer_side_effects true ast
  in
  let _, ast, _, env = R.rewrite context effect_info env rewrites ast
  in
  (ast, env)


(* The clause of the function with the given name, which must be the only clause of its function *)
let clause_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.pexp =
  let clauses =
    List.filter_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
        match definition with
        | DEF_fundef (FD_aux (FD_function (_, _, clauses), _)) -> begin
            match clauses with
            | [ FCL_aux (FCL_funcl (identifier, clause), _) ] when String.equal (U.string_of_id identifier) name -> Some clause
            | [ FCL_aux (FCL_funcl (_, _), _) ] -> None
            | []                                -> None
            | _ :: _ :: _                       -> None
          end
        | DEF_type _               -> None
        | DEF_constraint _         -> None
        | DEF_val _                -> None
        | DEF_register _           -> None
        | DEF_internal_mutrec _    -> None
        | DEF_let (_, _)           -> None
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
  in
  match clauses with
  | [ clause ] -> clause
  | _          -> assert_failure (Printf.sprintf "no single function %s" name)


(* The body of the function with the given name, whose single clause has no guard *)
let body_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.exp =
  let S.Pat_aux (clause, _) = clause_of name ast
  in
  match clause with
  | Pat_exp (_, body)     -> body
  | Pat_when (_, _, _)    -> assert_failure (Printf.sprintf "function %s has a guard" name)


(* The parameters of the function with the given name, whose single clause has no guard *)
let parameters_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.pat =
  let S.Pat_aux (clause, _) = clause_of name ast
  in
  match clause with
  | Pat_exp (parameters, _) -> parameters
  | Pat_when (_, _, _)      -> assert_failure (Printf.sprintf "function %s has a guard" name)


(* Sail's printing of something, on one line, with its whitespace normalised *)
let one_line (text : string) : string =
  String.split_on_chars ~on:[ ' '; '\n'; '\t' ] text
  |> List.filter ~f:(Fn.non String.is_empty)
  |> String.concat ~sep:" "


(* The body as Sail prints it, without casts and without blocks of a single expression *)
let to_string (body : 'a S.exp) : string =
  let without_casts =
    Rewriter.fold_exp
      {
        Rewriter.id_exp_alg with
        e_typ   = (fun (_, S.E_aux (inner, _)) -> inner);
        e_block = (fun statements ->
                     match statements with
                     | [ S.E_aux (single, _) ] -> single
                     | []                      -> S.E_block statements
                     | _ :: _ :: _             -> S.E_block statements);
      }
      body
  in
  one_line (U.string_of_exp without_casts)


(* Runs the test with the setting changed to the value, and restores the setting afterwards *)
let with_setting
    (setting : 'a Configuration.Setting.t)
    (value   : 'a                        )
    (test    : unit -> unit              ) : unit
  =
  let saved = Configuration.get setting
  in
  Configuration.set setting value;
  Exn.protect ~f:test ~finally:(fun () -> Configuration.set setting saved)


(*
   The body of the function f after the rewrites, as Sail prints it.
   attach_effects runs first, as in the plugin, since some rewrites read the effects.
*)
let rewritten_body
    (rewrites : R.rewrite_sequence)
    (sources  : string list       ) : string
  =
  let ast, env = type_check sources
  in
  let ast, _ = run_rewrites (R.instantiate_rewrites [ ("attach_effects", []) ] @ rewrites) ast env
  in
  to_string @@ body_of "f" ast


(* The body of the function f, type-checked, as Sail prints it *)
let checked_body (sources : string list) : string =
  to_string @@ body_of "f" @@ fst @@ type_check sources


(*
   The rewrites turn the function f defined by source into the function f defined by expected.
   prelude is added to both; the val spec of f belongs in it.
*)
let assert_rewritten
    (rewrites : R.rewrite_sequence)
    ~(prelude : string list       )
    ~(source  : string            )
    ~(expected: string            ) : unit
  =
  Libsail.Parmap.toplevel_handler @@ fun () ->
    assert_equal ~printer:Fn.id (checked_body (prelude @ [ expected ])) (rewritten_body rewrites (prelude @ [ source ]))


let test_rewrite
    (rewrites : R.rewrite_sequence)
    ~(prelude : string list       )
    (name     : string            )
    ~(source  : string            )
    ~(expected: string            ) : test
  =
  name >:: fun _ -> assert_rewritten rewrites ~prelude ~source ~expected


(* Each definition as Sail prints it, on one line *)
let definitions_to_strings (ast : Libsail.Type_check.typed_ast) : string list =
  List.map ast.defs ~f:(fun definition ->
      one_line @@ Libsail.Pretty_print_sail.Document.to_string @@ Libsail.Pretty_print_sail.doc_def (Libsail.Type_check.strip_def definition))


(*
   The definitions that follow the prelude, after the rewrites and Sail's recheck_defs,
   which type checks the whole program again as the plugin does after its first rewrites
   (see sail_plugin/Rewrites.ml): a rewrite that adds or removes definitions must leave a program
   that type checks.
*)
let rewritten_definitions
    (rewrites : R.rewrite_sequence)
    ~(prelude : string list       )
    (sources  : string list       ) : string list
  =
  let prelude_length = List.length (fst (type_check prelude)).defs
  in
  let ast, env, context = type_check_with_context (prelude @ sources)
  in
  let ast, _ = run_rewrites ~context (R.instantiate_rewrites [ ("attach_effects", []) ] @ rewrites @ R.instantiate_rewrites [ ("recheck_defs", []) ]) ast env
  in
  List.drop (definitions_to_strings ast) prelude_length


(* The definitions that follow the prelude, type-checked, as Sail prints them *)
let checked_definitions
    ~(prelude : string list)
    (sources  : string list) : string list
  =
  let prelude_length = List.length (fst (type_check prelude)).defs
  in
  List.drop (definitions_to_strings (fst (type_check (prelude @ sources)))) prelude_length


(* The rewrites turn the definitions in source into those in expected; prelude is added to both *)
let assert_definitions_rewritten
    (rewrites : R.rewrite_sequence)
    ~(prelude : string list       )
    ~(source  : string list       )
    ~(expected: string list       ) : unit
  =
  Libsail.Parmap.toplevel_handler @@ fun () ->
    assert_equal ~printer:(String.concat ~sep:"\n") (checked_definitions ~prelude expected) (rewritten_definitions rewrites ~prelude source)


(* The rewrites leave the function f defined by source as it is *)
let test_unchanged
    (rewrites : R.rewrite_sequence)
    ~(prelude : string list       )
    (name     : string            )
    ~(source  : string            ) : test
  =
  name >:: fun _ -> assert_rewritten rewrites ~prelude ~source ~expected:source

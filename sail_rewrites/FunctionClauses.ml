(*
   Applies a rewrite to the functions that the translation translates.

   Several rewrites change only the bodies of functions, and only of the functions that are translated:

   * not the functions that the configuration ignores (see Configuration.should_ignore_function_definition),
     whose definitions the generated code lists as they are;
   * not a clause with a guard (function f(x) if x > 0 = ...), which the translation does not support;
   * not the top-level lets, whose values Sail's interpreter computes from the expressions as written.

   Each rewrite type checks what it changes in the environment of the original. The types of the expressions
   around a change stay as they were, so a recheck_defs follows these rewrites (see sail_plugin/Rewrites.ml).
*)
open ExtBase

module S = Libsail.Ast
module TC = Libsail.Type_check


(* The rewrite of the clauses of each translated function *)
let rewrite_clauses
    (rewrite_clause : TC.tannot S.funcl -> TC.tannot S.funcl)
    (ast            : TC.typed_ast                          ) : TC.typed_ast
  =
  let rewrite_definition (definition : TC.typed_def) : TC.typed_def =
    let S.DEF_aux (unwrapped, definition_annotation) = definition
    in
    match unwrapped with
    | DEF_fundef function_definition -> begin
        if
          Configuration.should_ignore_function_definition (Sail.identifier_of_function_definition function_definition)
        then
          definition
        else
          let S.FD_aux (FD_function (recursion, type_annotation, clauses), annotation) = function_definition
          in
          let clauses = List.map ~f:rewrite_clause clauses
          in
          S.DEF_aux (DEF_fundef (FD_aux (FD_function (recursion, type_annotation, clauses), annotation)), definition_annotation)
      end
    | DEF_type _                  -> definition
    | DEF_constraint _            -> definition
    | DEF_val _                   -> definition
    | DEF_register _              -> definition
    | DEF_internal_mutrec _       -> definition
    | DEF_let (_, _)              -> definition
    | DEF_impl _                  -> definition
    | DEF_mapdef _                -> definition
    | DEF_outcome (_, _)          -> definition
    | DEF_scattered _             -> definition
    | DEF_measure (_, _, _)       -> definition
    | DEF_loop_measures (_, _)    -> definition
    | DEF_instantiation (_, _)    -> definition
    | DEF_overload (_, _)         -> definition
    | DEF_fixity (_, _, _)        -> definition
    | DEF_default _               -> definition
    | DEF_pragma (_, _)           -> definition
  in
  { ast with defs = List.map ast.defs ~f:rewrite_definition }


(* The rewrite of the parameters and body of each clause without a guard of each translated function *)
let rewrite_unguarded_clauses
    (rewrite_clause : TC.tannot S.pat -> TC.tannot S.exp -> TC.tannot S.pat * TC.tannot S.exp)
    (ast            : TC.typed_ast                                                         ) : TC.typed_ast
  =
  let rewrite (clause : TC.tannot S.funcl) : TC.tannot S.funcl =
    let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (unwrapped_clause, clause_annotation)), annotation) = clause
    in
    match unwrapped_clause with
    | Pat_when (_, _, _)       -> clause
    | Pat_exp (parameters, body) -> begin
        let parameters, body = rewrite_clause parameters body
        in
        S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (Pat_exp (parameters, body), clause_annotation)), annotation)
      end
  in
  rewrite_clauses rewrite ast


(* A Sail rewrite (see Libsail.Rewrites.rewrite_sequence) that rewrites the body of each clause without a guard of each translated function *)
let rewrite_bodies
    (rewrite_body : TC.tannot S.exp -> TC.tannot S.exp)
    (context      : Libsail.Initial_check.ctx          )
    (effect_info  : Libsail.Effects.side_effect_info   )
    (env          : TC.Env.t                           )
    (ast          : TC.typed_ast                       ) : Libsail.Initial_check.ctx * TC.typed_ast * Libsail.Effects.side_effect_info * TC.Env.t
  =
  (context, rewrite_unguarded_clauses (fun parameters body -> (parameters, rewrite_body body)) ast, effect_info, env)

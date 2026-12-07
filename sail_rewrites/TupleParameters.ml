(*
   Sail's merge_function_clauses rewrite turns the clauses of a scattered function into one clause
   whose parameter is a single variable, merge#var, bound to the tuple of the arguments:

     val scatfoo : (MyEnum, int) -> int
     function scatfoo merge#var = match merge#var { (XXX, x) => x, (YYY, x) => x + 1 }

   muSail functions take one parameter per argument, as the callers pass them (scatfoo(XXX, 1)).
   This rewrite gives the function one parameter per element, and makes its body rebuild the tuple first:

     function scatfoo (merge#var#1, merge#var#2) = let merge#var = (merge#var#1, merge#var#2) in match merge#var { ... }

   A wildcard parameter becomes a tuple of wildcards. Only when the val spec declares as many parameters
   as the tuple has elements: a function of one tuple keeps its parameter.
*)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

module TypeCheck = Libsail.Type_check


(* The number of parameters that the val spec of the function declares, 1 if it is not a function type *)
let declared_parameter_count
    (identifier : S.id           )
    (env        : TypeCheck.Env.t) : int
  =
  match TypeCheck.Env.get_val_spec_orig identifier env with
  | (_, S.Typ_aux (Typ_fn (parameter_types, _), _)) -> List.length parameter_types
  | (_, _)                                         -> 1
  | exception Libsail.Type_error.Type_error _      -> 1


(* The element types of a tuple type with the given number of elements *)
let element_types
    (env   : TypeCheck.Env.t)
    (count : int            )
    (typ   : S.typ          ) : S.typ list option
  =
  let S.Typ_aux (unwrapped_type, _) = TypeCheck.Env.expand_synonyms env typ
  in
  match unwrapped_type with
  | Typ_tuple types when List.length types = count -> Some types
  | Typ_tuple _          -> None
  | Typ_internal_unknown -> None
  | Typ_id _             -> None
  | Typ_var _            -> None
  | Typ_fn (_, _)        -> None
  | Typ_bidir (_, _)     -> None
  | Typ_app (_, _)       -> None
  | Typ_exist (_, _, _)  -> None


(* The parameter pattern without its type annotations *)
let rec strip_annotations (pattern : TypeCheck.tannot S.pat) : TypeCheck.tannot S.pat =
  let S.P_aux (unwrapped_pattern, _) = pattern
  in
  match unwrapped_pattern with
  | P_typ (_, inner_pattern)    -> strip_annotations inner_pattern
  | P_id _                      -> pattern
  | P_wild                      -> pattern
  | P_lit _                     -> pattern
  | P_or (_, _)                 -> pattern
  | P_not _                     -> pattern
  | P_as (_, _)                 -> pattern
  | P_var (_, _)                -> pattern
  | P_app (_, _)                -> pattern
  | P_vector _                  -> pattern
  | P_vector_concat _           -> pattern
  | P_vector_subrange (_, _, _) -> pattern
  | P_list _                    -> pattern
  | P_cons (_, _)               -> pattern
  | P_string_append _           -> pattern
  | P_struct (_, _, _)          -> pattern
  | P_tuple _                   -> pattern


(*
   Splits the single parameter of a function that the val spec declares to take count parameters,
   if it is a name or a wildcard whose type is a tuple of count elements.
*)
let split_tuple_parameter
    (count      : int                   )
    (parameters : TypeCheck.tannot S.pat)
    (body       : TypeCheck.tannot S.exp) : TypeCheck.tannot S.pat * TypeCheck.tannot S.exp
  =
  let S.P_aux (_, (location, annotation)) = parameters
  in
  let env = TypeCheck.env_of_annot (location, annotation)
  in
  let element_pattern (unwrapped : TypeCheck.tannot S.pat_aux) (typ : S.typ) : TypeCheck.tannot S.pat =
    S.P_aux (unwrapped, (location, TypeCheck.mk_tannot env typ))
  in
  let tuple_pattern (elements : TypeCheck.tannot S.pat list) : TypeCheck.tannot S.pat =
    S.P_aux (P_tuple elements, (location, annotation))
  in
  if
    count <= 1
  then
    (parameters, body)
  else begin
    match element_types env count (TypeCheck.typ_of_pat parameters) with
    | None       -> (parameters, body)
    | Some types -> begin
        let S.P_aux (unwrapped_parameter, _) = strip_annotations parameters
        in
        match unwrapped_parameter with
        | P_wild -> (tuple_pattern (List.map types ~f:(element_pattern P_wild)), body)
        | P_id identifier -> begin
            let elements =
              List.mapi types ~f:(fun index typ -> (S.mk_id (Printf.sprintf "%s#%d" (S.string_of_id identifier) (index + 1)), typ))
            in
            (* the tuple of the elements, type-checked where they are bound *)
            let tuple =
              let tuple_env =
                List.fold elements ~init:env ~f:(fun env (element, typ) -> TypeCheck.Env.add_local element (S.Immutable, typ) env)
              in
              TypeCheck.check_exp tuple_env (S.mk_exp (E_tuple (List.map elements ~f:(fun (element, _) -> S.mk_exp (E_id element))))) (TypeCheck.typ_of_pat parameters)
            in
            let S.E_aux (_, body_annotation) = body
            in
            let rebuilt =
              S.E_aux (E_let (parameters, tuple, body), body_annotation)
            in
            (tuple_pattern (List.map elements ~f:(fun (element, typ) -> element_pattern (P_id element) typ)), rebuilt)
          end
        | P_typ (_, _) | P_lit _ | P_or (_, _) | P_not _ | P_as (_, _) | P_var (_, _) | P_app (_, _) | P_vector _
        | P_vector_concat _ | P_vector_subrange (_, _, _) | P_list _ | P_cons (_, _) | P_string_append _ | P_struct (_, _, _)
        | P_tuple _ -> (parameters, body)
      end
  end


let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : TypeCheck.Env.t                   )
    (ast         : TypeCheck.typed_ast               ) : Libsail.Initial_check.ctx * TypeCheck.typed_ast * Libsail.Effects.side_effect_info * TypeCheck.Env.t
  =
  let rewrite_clause (clause : TypeCheck.tannot S.funcl) : TypeCheck.tannot S.funcl =
    let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (unwrapped_clause, clause_annotation)), annotation) = clause
    in
    match unwrapped_clause with
    | Pat_when (_, _, _)         -> clause
    | Pat_exp (parameters, body) -> begin
        let count = declared_parameter_count identifier (TypeCheck.env_of_pat parameters)
        in
        let parameters, body = split_tuple_parameter count parameters body
        in
        S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (Pat_exp (parameters, body), clause_annotation)), annotation)
      end
  in
  (context, FunctionClauses.rewrite_clauses rewrite_clause ast, effect_info, env)

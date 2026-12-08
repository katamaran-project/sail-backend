(* Helpers for the rewrites that read and build typed Sail expressions *)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end


(* The called function and the arguments, if the expression is a function call *)
let sail_application_of (expression : Sail.type_annotation S.exp) : (string * Sail.type_annotation S.exp list) option =
  let S.E_aux (unwrapped_expression, _) = expression
  in
  match unwrapped_expression with
  | E_app (identifier, arguments) -> Some (Libsail.Ast_util.string_of_id identifier, arguments)
  | E_lit _                  -> None
  | E_vector _               -> None
  | E_block _                -> None
  | E_id _                   -> None
  | E_typ (_, _)             -> None
  | E_tuple _                -> None
  | E_if (_, _, _)           -> None
  | E_loop (_, _, _, _)      -> None
  | E_for (_, _, _, _, _, _) -> None
  | E_vector_append (_, _)   -> None
  | E_list _                 -> None
  | E_cons (_, _)            -> None
  | E_struct (_, _)          -> None
  | E_struct_update (_, _)   -> None
  | E_field (_, _)           -> None
  | E_match (_, _)           -> None
  | E_let (_, _, _)          -> None
  | E_assign (_, _)          -> None
  | E_sizeof _               -> None
  | E_return _               -> None
  | E_exit _                 -> None
  | E_config _               -> None
  | E_ref _                  -> None
  | E_throw _                -> None
  | E_try (_, _)             -> None
  | E_assert (_, _)          -> None
  | E_var (_, _, _)          -> None
  | E_undef                  -> None
  | E_internal_plet (_, _, _)-> None
  | E_internal_return _      -> None
  | E_internal_value _       -> None
  | E_internal_assume (_, _) -> None
  | E_constraint _           -> None


(* The value of a numeric expression that simplifies to a constant *)
let constant_of_sail_numeric_expression (numeric_expression : S.nexp) : Z.t option =
  let S.Nexp_aux (unwrapped_numeric_expression, _) = Libsail.Ast_util.nexp_simp numeric_expression
  in
  match unwrapped_numeric_expression with
  | Nexp_constant constant -> Some constant
  | Nexp_id _              -> None
  | Nexp_var _             -> None
  | Nexp_app (_, _)        -> None
  | Nexp_if (_, _, _)      -> None
  | Nexp_times (_, _)      -> None
  | Nexp_sum (_, _)        -> None
  | Nexp_minus (_, _)      -> None
  | Nexp_exp _             -> None
  | Nexp_neg _             -> None


(* The width of a bitvector expression, if it is known at compile time *)
let sail_bitvector_width (expression : Sail.type_annotation S.exp) : Z.t option =
  let module TypeCheck = Libsail.Type_check
  in
  Option.bind
    (TypeCheck.destruct_bitvector (TypeCheck.env_of expression) (TypeCheck.typ_of expression))
    ~f:constant_of_sail_numeric_expression


(* The value of an integer expression, if its type says what it is at compile time *)
let sail_integer_value (expression : Sail.type_annotation S.exp) : Z.t option =
  let module TypeCheck = Libsail.Type_check
  in
  Option.bind
    (TypeCheck.destruct_atom_nexp (TypeCheck.env_of expression) (TypeCheck.typ_of expression))
    ~f:constant_of_sail_numeric_expression


(*
   The value of an integer expression without an effect, if Sail's solver finds it unique in the
   environment of the expression: n after assert(n == 32), or a literal. None for an expression
   without a type annotation (one that a rewrite built, to be type checked).
*)
let sail_solved_integer_value (expression : Sail.type_annotation S.exp) : Z.t option =
  let module TypeCheck = Libsail.Type_check
  in
  let S.E_aux (_, (_, annotation)) = expression
  in
  if
    TypeCheck.is_empty_tannot annotation || Libsail.Ast_util.effectful (TypeCheck.effect_of expression)
  then
    None
  else
    let environment = TypeCheck.env_of expression
    in
    match TypeCheck.destruct_atom_nexp environment (TypeCheck.typ_of expression) with
    | None      -> None
    | Some nexp -> begin
        match constant_of_sail_numeric_expression nexp with
        | Some value -> Some value
        | None       -> (try TypeCheck.solve_unique environment nexp with _ -> None)
      end


(* The identifier, if the expression is one, also inside type annotations (x : T) *)
let rec sail_identifier_of (expression : Sail.type_annotation S.exp) : S.id option =
  let S.E_aux (unwrapped_expression, _) = expression
  in
  match unwrapped_expression with
  | E_id identifier          -> Some identifier
  | E_typ (_, inner)         -> sail_identifier_of inner
  | E_app (_, _)             -> None
  | E_lit _                  -> None
  | E_vector _               -> None
  | E_block _                -> None
  | E_tuple _                -> None
  | E_if (_, _, _)           -> None
  | E_loop (_, _, _, _)      -> None
  | E_for (_, _, _, _, _, _) -> None
  | E_vector_append (_, _)   -> None
  | E_list _                 -> None
  | E_cons (_, _)            -> None
  | E_struct (_, _)          -> None
  | E_struct_update (_, _)   -> None
  | E_field (_, _)           -> None
  | E_match (_, _)           -> None
  | E_let (_, _, _)          -> None
  | E_assign (_, _)          -> None
  | E_sizeof _               -> None
  | E_return _               -> None
  | E_exit _                 -> None
  | E_config _               -> None
  | E_ref _                  -> None
  | E_throw _                -> None
  | E_try (_, _)             -> None
  | E_assert (_, _)          -> None
  | E_var (_, _, _)          -> None
  | E_undef                  -> None
  | E_internal_plet (_, _, _)-> None
  | E_internal_return _      -> None
  | E_internal_value _       -> None
  | E_internal_assume (_, _) -> None
  | E_constraint _           -> None


(* A call to a function, without type annotations (to be type checked) *)
let untyped_sail_call (name : string) (arguments : Libsail.Ast_util.uannot S.exp list) : Libsail.Ast_util.uannot S.exp =
  Libsail.Ast_util.mk_exp (S.E_app (Libsail.Ast_util.mk_id name, arguments))


(*
   The ways to write sail_ones(length), without type annotations.
   sail_ones takes an int('n), unless Sail's atoms_to_singletons rewrite has run
   (see sail_plugin/Rewrites.ml), which turns that parameter into an itself('n)
   that is passed as make_the_value(length).
   first_well_typed picks the form that type checks.
*)
let untyped_sail_ones_calls (length : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp list =
  [
    untyped_sail_call "sail_ones" [ length ];
    untyped_sail_call "sail_ones" [ untyped_sail_call "make_the_value" [ length ] ];
  ]


(* The first of the candidates that type checks with the given type in the environment of the annotation *)
let first_well_typed
    (annotation : S.l * Sail.type_annotation          )
    (candidates : Libsail.Ast_util.uannot S.exp list   ) : Sail.type_annotation S.exp option
  =
  let module TypeCheck = Libsail.Type_check
  in
  let check (candidate : Libsail.Ast_util.uannot S.exp) : Sail.type_annotation S.exp option =
    try Some (TypeCheck.check_exp (TypeCheck.env_of_annot annotation) candidate (TypeCheck.typ_of_annot annotation))
    with _ -> None
  in
  List.find_map candidates ~f:check


(* A Sail-to-Sail rewrite that makes literals of the indices of slices and updates that Sail's solver knows *)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

open SailExpressions


(*
   Indices of slices and updates that Sail's solver knows, made literals.

     let n = unsigned(vlenb);
     assert(n == 32);
     let w = v[n - 1 .. 0]                 (subrange_bits(v, sub_atom(n, 1), 0))

   After the assert, Sail's flow typing knows n == 32, so the slice has type bits(32), but its index
   is not a literal, and muSail's slice operations take their indices as Rocq numbers. Each integer
   argument of such a call without an effect, whose value the solver finds unique in the environment
   of the call, becomes that value: subrange_bits(v, 31, 0). The call is type checked again in its
   environment; if that fails, it is kept as it is.
*)
let rewrite_solved_indices (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let indexing_functions = [ "subrange_bits"; "vector_subrange"; "update_subrange_bits"; "bitvector_access"; "vector_access"; "bitvector_update"; "vector_update"; "slice" ]
  in
  let solved_value (argument : Sail.type_annotation S.exp) : Z.t option =
    match sail_integer_value argument with
    | Some _ -> None   (* already a constant *)
    | None   -> begin
        if
          Libsail.Ast_util.effectful (TypeCheck.effect_of argument)
        then
          None
        else
          let environment = TypeCheck.env_of argument
          in
          match TypeCheck.destruct_atom_nexp environment (TypeCheck.typ_of argument) with
          | None      -> None
          | Some nexp -> (try TypeCheck.solve_unique environment nexp with _ -> None)
      end
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match sail_application_of original with
    | Some (name, arguments) when List.mem indexing_functions name ~equal:String.equal -> begin
        let solved = List.map arguments ~f:solved_value
        in
        if
          List.for_all solved ~f:Option.is_none
        then
          original
        else begin
          let replacement =
            untyped_sail_call name @@ List.map2_exn arguments solved ~f:(fun argument value ->
                match value with
                | Some value -> Libsail.Ast_util.mk_lit_exp (S.L_num value)
                | None       -> TypeCheck.strip_exp argument
              )
          in
          try TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation)
          with _ -> original
        end
      end
    | Some _ -> original
    | None   -> original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Libsail.Type_check.Env.t          )
    (ast         : Libsail.Type_check.typed_ast      ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  FunctionClauses.rewrite_bodies rewrite_solved_indices context effect_info env ast

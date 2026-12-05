(* A Sail-to-Sail rewrite that replaces the calls that exclude-functions-as-value excludes by their value *)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end


(*
   Replaces each call to a function that the configuration excludes with a value
   (exclude-functions-as-value) with that value: a Sail expression, parsed and then
   type-checked at the type of the call, in the call's environment.

     f(x, read_reg())        with  (exclude-functions-as-value '(("f" "None()")))

   becomes

     let excluded_call_arguments = read_reg() in None()

   Arguments with an effect are still computed; the others are dropped.
   A replacement that does not parse or type-check leaves the call as it is;
   its translation then fails with an error (see nanosail's Function.statement_of_application).
*)
let replace_calls_by_values (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux     )
      (annotation           : Sail.type_annotation S.annot       ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match unwrapped_expression with
    | S.E_app (identifier, arguments) -> begin
        match Configuration.function_exclusion (Libsail.Ast_util.string_of_id identifier) with
        | Some (Value value) -> begin
            try
              let value_expression =
                Libsail.Initial_check.exp_of_string Libsail.Initial_check.initial_ctx value
              in
              let replacement =
                let effectful_arguments =
                  List.filter arguments ~f:(fun argument -> Libsail.Ast_util.effectful (Libsail.Type_check.effect_of argument))
                in
                let untyped = TypeCheck.strip_exp
                (* not a wildcard: the translation does not support let _ = ... (Match.ml) *)
                and unused_binder = Libsail.Ast_util.mk_pat (S.P_id (Libsail.Ast_util.mk_id "excluded_call_arguments"))
                in
                match effectful_arguments with
                | []         -> value_expression
                | [ single ] -> Libsail.Ast_util.mk_exp (S.E_let (unused_binder, untyped single, value_expression))
                | several    -> begin
                    let tuple = Libsail.Ast_util.mk_exp (S.E_tuple (List.map ~f:untyped several))
                    in
                    Libsail.Ast_util.mk_exp (S.E_let (unused_binder, tuple, value_expression))
                  end
              in
              TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation)
            with _ -> original
          end
        | Some (NoOp | Failure | Unconstrained) -> original
        | None                                  -> original
      end
    | _ -> original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Libsail.Type_check.Env.t          )
    (ast         : Libsail.Type_check.typed_ast      ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  FunctionClauses.rewrite_bodies replace_calls_by_values context effect_info env ast

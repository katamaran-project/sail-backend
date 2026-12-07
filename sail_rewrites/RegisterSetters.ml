(*
   Inlines the calls to bitfield setters that take a register reference.

   Sail turns an assignment to a field of a bitfield register,

     status->IE() = v

   into a call of a setter that it generates for the bitfield, with a reference to the register:

     _set_Status_IE(ref status, v)

     function _set_Status_IE (r_ref, v) = { let r = __deref(r_ref); ( *r_ref) = _update_Status_IE(r, v) }

   muSail has no register references, but the register is known at the call, so this rewrite inlines the call:

     status = _update_Status_IE(status, v)

   The translation leaves out the setters, as they take a register reference. A call is left as it is,
   and reported by the translation, when the configuration ignores the update function; so is a call
   with a register reference to any other function.
*)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

module TypeCheck = Libsail.Type_check


(* The update function of a setter _set_<bitfield>_<field>, _update_<bitfield>_<field>, if the setter is one *)
let update_function_of
    (setter : S.id           )
    (env    : TypeCheck.Env.t) : S.id option
  =
  match String.chop_prefix (S.string_of_id setter) ~prefix:"_set_" with
  | None            -> None
  | Some field_path -> begin
      let update = S.mk_id ("_update_" ^ field_path)
      in
      let declared =
        match TypeCheck.Env.get_val_spec update env with
        | _                                         -> true
        | exception Libsail.Type_error.Type_error _ -> false
      in
      if
        declared && not (Configuration.should_ignore_function_definition (S.string_of_id update))
      then Some update
      else None
    end


(* The call setter(ref r, v), inlined as r = update(r, v), type-checked in the environment of the call *)
let inline_setter_call (expression : TypeCheck.tannot S.exp) : TypeCheck.tannot S.exp =
  let S.E_aux (unwrapped_expression, annotation) = expression
  in
  match unwrapped_expression with
  | E_app (setter, [ S.E_aux (E_ref register, _); value ]) -> begin
      let env = TypeCheck.env_of_annot annotation
      in
      let is_register =
        match TypeCheck.Env.lookup_id register env with
        | Register _                               -> true
        | Local (_, _) | Enum _ | Unbound _        -> false
      in
      match update_function_of setter env with
      | Some update when is_register -> begin
          let assignment =
            S.mk_exp (E_assign (S.mk_lexp (LE_id register), S.mk_exp (E_app (update, [ S.mk_exp (E_id register); TypeCheck.strip_exp value ]))))
          in
          TypeCheck.check_exp env assignment (TypeCheck.typ_of_annot annotation)
        end
      | Some _ | None -> expression
    end
  | _ -> expression


let rewrite
    (context     : Libsail.Initial_check.ctx       )
    (effect_info : Libsail.Effects.side_effect_info)
    (env         : TypeCheck.Env.t                 )
    (ast         : TypeCheck.typed_ast             ) : Libsail.Initial_check.ctx * TypeCheck.typed_ast * Libsail.Effects.side_effect_info * TypeCheck.Env.t
  =
  let rewrite_body (body : TypeCheck.tannot S.exp) : TypeCheck.tannot S.exp =
    Libsail.Rewriter.fold_exp
      { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> inline_setter_call (S.E_aux (unwrapped_expression, annotation))) }
      body
  in
  FunctionClauses.rewrite_bodies rewrite_body context effect_info env ast

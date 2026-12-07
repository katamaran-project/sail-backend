(*
   A Sail-to-Sail rewrite that makes each assert message a literal.

   A message known at compile time becomes its value: a literal, a top-level value whose value is one,
   or a concatenation (concat_str, the ^ of many models) of those. With

     let unaligned : string = "unaligned access"

   the message of assert(is_aligned(address), unaligned) becomes "unaligned access". A name counts as
   the top-level value only if the function binds no parameter or variable of that name, which could hide it.

   Other messages are computed at run time, and are replaced by a literal.

   muSail needs the message of an assert to be a string literal, but in Sail it can be
   any string expression, e.g., a helper that reports an internal error can do

     assert (false, file ^ ":" ^ dec_str(line) ^ ": " ^ s)

   Messages have no meaning for verification, so each message that is not a string literal
   is replaced by the literal dropped_assert_message. This happens before the conversion
   to ANF, so that the computation of the message (here calls to the string functions
   dec_str and concat_str, which have no muSail counterpart) disappears too.

   Sail evaluates the message even when the condition holds, so dropping it is only
   exact if computing the message has no side effects. That is what one expects of a
   message, but Sail cannot always tell: it considers every mapping possibly failing,
   so a message that calls a mapping counts as effectful. Messages are therefore dropped
   regardless, with a warning for each one Sail considers effectful.
   This relies on the effect annotations made by the attach_effects rewrite,
   which runs right before this one (see sail_plugin/Rewrites.ml).
*)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end


(*
   The message that replaces assert messages that are computed at run time,
   see drop_run_time_assert_messages.
*)
let dropped_assert_message : string = "assertion failed (message computed at run time, dropped by the translation)"


let is_string_literal (expression : Sail.type_annotation S.exp) : bool =
  let S.E_aux (unwrapped_expression, _annotation) = expression
  in
  match unwrapped_expression with
  | E_lit (L_aux (literal, _location)) -> begin
      match literal with
      | L_string _ -> true
      | L_true     -> false
      | L_false    -> false
      | L_num _    -> false
      | L_unit     -> false
      | L_bin _    -> false
      | L_hex _    -> false
      | L_real _   -> false
    end
  | E_vector _                  -> false
  | E_block _                   -> false
  | E_id _                      -> false
  | E_typ (_, _)                -> false
  | E_app (_, _)                -> false
  | E_tuple _                   -> false
  | E_if (_, _, _)              -> false
  | E_loop (_, _, _, _)         -> false
  | E_for (_, _, _, _, _, _)    -> false
  | E_vector_append (_, _)      -> false
  | E_list _                    -> false
  | E_cons (_, _)               -> false
  | E_struct (_, _)             -> false
  | E_struct_update (_, _)      -> false
  | E_field (_, _)              -> false
  | E_match (_, _)              -> false
  | E_let (_, _, _)             -> false
  | E_assign (_, _)             -> false
  | E_sizeof _                  -> false
  | E_return _                  -> false
  | E_exit _                    -> false
  | E_config _                  -> false
  | E_ref _                     -> false
  | E_throw _                   -> false
  | E_try (_, _)                -> false
  | E_assert (_, _)             -> false
  | E_var (_, _, _)             -> false
  | E_undef                     -> false
  | E_internal_plet (_, _, _)   -> false
  | E_internal_return _         -> false
  | E_internal_value _          -> false
  | E_internal_assume (_, _)    -> false
  | E_constraint _              -> false


(*
   The value of a string expression known at compile time: a literal, a name in known_names, or a
   concatenation of those. known_names gives the values of the top-level values that are not hidden.
*)
let rec value_at_compile_time
    ~(known_names : string -> string option)
    (expression   : Sail.type_annotation S.exp) : string option
  =
  let S.E_aux (unwrapped_expression, _annotation) = expression
  in
  match unwrapped_expression with
  | E_lit (L_aux (L_string value, _))                               -> Some value
  | E_typ (_, inner)                                               -> value_at_compile_time ~known_names inner
  | E_id identifier                                                -> known_names (S.string_of_id identifier)
  | E_app (identifier, [ left; right ]) when String.equal (S.string_of_id identifier) "concat_str" -> begin
      match value_at_compile_time ~known_names left, value_at_compile_time ~known_names right with
      | Some left, Some right -> Some (left ^ right)
      | Some _, None | None, Some _ | None, None -> None
    end
  | _ -> None


(*
   The values of the top-level values (let name : string = ...) known at compile time, in order, so that
   a value can use earlier ones. A name defined more than once is left out.
*)
let top_level_strings (definitions : Sail.sail_definition list) : string Map.M(String).t =
  let add (known : string Map.M(String).t) (definition : Sail.sail_definition) : string Map.M(String).t =
    let S.DEF_aux (unwrapped_definition, _) = definition
    in
    match unwrapped_definition with
    | DEF_let (pattern, value) -> begin
        match Libsail.Ast_util.pat_ids pattern |> Libsail.Ast_compare.IdSet.elements with
        | [ identifier ] -> begin
            let name = S.string_of_id identifier
            in
            match value_at_compile_time ~known_names:(Map.find known) value with
            | Some text when not (Map.mem known name) -> Map.set known ~key:name ~data:text
            | Some _ | None                          -> Map.remove known name
          end
        | [] | _ :: _ :: _ -> known
      end
    | DEF_type _ | DEF_fundef _ | DEF_mapdef _ | DEF_impl _ | DEF_val _ | DEF_outcome _ | DEF_instantiation _
    | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
    | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> known
  in
  List.fold definitions ~init:(Map.empty (module String)) ~f:add


(* The names that a function binds: its parameters, and the variables that its body binds anywhere *)
let bound_names
    (parameters : Sail.type_annotation S.pat)
    (body       : Sail.type_annotation S.exp) : string list
  =
  let names : string list ref = ref (List.map ~f:S.string_of_id @@ Libsail.Ast_compare.IdSet.elements (Libsail.Ast_util.pat_ids parameters))
  in
  let bind (identifier : S.id) : unit =
    names := S.string_of_id identifier :: !names
  in
  let algebra =
    {
      Libsail.Rewriter.id_exp_alg with
      e_for   = (fun (identifier, from, upto, step, order, loop_body) -> bind identifier; S.E_for (identifier, from, upto, step, order, loop_body));
      pat_alg = {
        Libsail.Rewriter.id_pat_alg with
        p_id = (fun identifier -> bind identifier; S.P_id identifier);
        p_as = (fun (pattern, identifier) -> bind identifier; S.P_as (pattern, identifier));
      };
      le_id   = (fun identifier -> bind identifier; S.LE_id identifier);
    }
  in
  ignore (Libsail.Rewriter.fold_exp algebra body : Sail.type_annotation S.exp);
  !names


(*
   The expression with its assert messages made literals (see value_at_compile_time for known_names),
   and the locations of the dropped messages that Sail considers effectful
*)
let drop_run_time_assert_messages
    ?(known_names : string -> string option = fun _ -> None)
    (expression   : Sail.type_annotation S.exp            ) : Sail.type_annotation S.exp * S.l list
  =
  let effectful_message_locations : S.l list ref = ref []
  in
  let replace_message (message : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
    let S.E_aux (_unwrapped_message, (location, annotation)) = message
    in
    let literal (text : string) : Sail.type_annotation S.exp =
      S.E_aux (S.E_lit (S.L_aux (S.L_string text, location)), (location, annotation))
    in
    if is_string_literal message
    then message
    else begin
      match value_at_compile_time ~known_names message with
      | Some text -> literal text
      | None      -> begin
          if Libsail.Ast_util.effectful (Libsail.Type_check.effect_of message)
          then effectful_message_locations := location :: !effectful_message_locations;
          literal dropped_assert_message
        end
    end
  in
  let algebra =
    {
      Libsail.Rewriter.id_exp_alg with
      e_assert = (fun (condition, message) -> S.E_assert (condition, replace_message message))
    }
  in
  let result = Libsail.Rewriter.fold_exp algebra expression
  in
  (result, List.rev !effectful_message_locations)


let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Libsail.Type_check.Env.t          )
    (ast         : Libsail.Type_check.typed_ast      ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  let top_level = top_level_strings ast.defs
  in
  let rewrite_clause (parameters : Sail.type_annotation S.pat) (body : Sail.type_annotation S.exp) : Sail.type_annotation S.pat * Sail.type_annotation S.exp =
    let bound = bound_names parameters body
    in
    let known_names (name : string) : string option =
      if List.mem bound name ~equal:String.equal then None else Map.find top_level name
    in
    let body, effectful_message_locations = drop_run_time_assert_messages ~known_names body
    in
    List.iter effectful_message_locations ~f:(fun location ->
        Logging.warning [%here] @@ lazy begin
          PP.format "Dropped the message of an assert although Sail considers its computation effectful, at %s" (Sail.string_of_location location)
        end
      );
    (parameters, body)
  in
  (context, FunctionClauses.rewrite_unguarded_clauses rewrite_clause ast, effect_info, env)

(*

   Unlike muSail, Sail does not make the distinction
   between statemens and expressions.

   Nanosail follows the same design as muSaqil.

*)
open ExtBase

module Type = Recursive.Type


(*
   What a Throw raises and a Try catches; SailToNanosail.Exceptions replaces both, one channel at a time.

   * SailException: an exception of the Sail model (Sail's throw, and try ... catch).
   * EarlyReturn f: a return from the function f that Sail's early_return rewrite and
     Sail_katamaran_rewrites.EarlyReturns could not remove, such as a return inside a loop of f:

       foreach (i from 0 to 7) if v[i] == bitone then return Some(i);

     It is thrown as a value of f's return type and caught by a Try around f's body.
*)
module Channel = struct
  type t =
    | SailException
    | EarlyReturn of Identifier.t

  let equal (channel_1 : t) (channel_2 : t) : bool =
    match channel_1, channel_2 with
    | SailException         , SailException          -> true
    | EarlyReturn function_1, EarlyReturn function_2 -> Identifier.equal function_1 function_2
    | SailException         , EarlyReturn _          -> false
    | EarlyReturn _         , SailException          -> false

  (* The name used in generated identifiers and messages: Early_Return_Loop_f for EarlyReturn f *)
  let to_string (channel : t) : string =
    match channel with
    | SailException                  -> "SailException"
    | EarlyReturn function_identifier -> "Early_Return_Loop_" ^ Identifier.to_string function_identifier

  let to_fexpr (channel : t) : FExpr.t =
    FExpr.mk_string @@ to_string channel
end


type t =
  | Match             of match_pattern
  | Expression        of Expression.t
  | Call              of Identifier.t * Expression.t list
  (*
    let <binder> : <binding_statement_type> = <binding_statement>
    in
    <body>
  *)
  | Let               of { binder                 : Identifier.t      ;
                           binding_statement_type : Type.t            ;
                           binding_statement      : t                 ;
                           body_statement         : t                 }
  | DestructureRecord of { record_type_identifier : Identifier.t      ;
                           field_identifiers      : Identifier.t list ;
                           binders                : Identifier.t list ;
                           destructured_record    : t                 ;
                           body                   : t                 }
  | Seq               of t * t
  | ReadRegister      of Identifier.t
  | WriteRegister     of { register_identifier : Identifier.t ;
                           written_value       : Identifier.t }
  (*
    Assignment to a mutable local variable (Sail's var), muSail's stm_assign.
    Like stm_assign, its value is the assigned value.
  *)
  | AssignVariable    of { variable_identifier : Identifier.t ;
                           assigned_value      : t            }
  | Cast              of t * Type.t
  | Fail              of Type.t * string
  (*
    An unconstrained value of the given type: every value of the type is possible.
    Used for the uses of definitions that the configuration excludes
    (Configuration.FunctionExclusion.Unconstrained, Configuration.is_excluded_register).
  *)
  | Unconstrained     of Type.t
  (*
    A branch in which Sail's flow typing fixes size variables (if width == 4 ... gives 'n == 4)
    or constrains them (facts: if 'n <= 8 ...).
    The body is already translated with each fixed variable replaced by its value.
    The generated Rocq decides each equality (Nat.eq_dec), rebinds the variables whose
    (outer) type mentions a fixed variable with a cast, and fails in the arm that Sail's
    typing makes unreachable. result_type is the type of the branch outside.
  *)
  | Specialize        of { equalities  : (Identifier.t * Z.t) list   ;
                           facts       : Numeric.Constraint.t list     ;
                           rebinds     : (Identifier.t * Type.t) list ;
                           result_type : Type.t                       ;
                           body        : t                            }
  (*
    Embellish a statement with its Sail code location.
    Used in error message production.
  *)
  | Located           of Libsail.Parse_ast.l * t
  (*
    throw <value>, where typ is the type of the throw statement and
    exception_type the type of the thrown value; channel says what is thrown (see Channel).
    Only produced by the translation of a function body; SailToNanosail.Exceptions
    replaces it by a raised value or a failure (see there).
  *)
  | Throw             of { value          : Expression.t ;
                           typ            : Type.t       ;
                           exception_type : Type.t       ;
                           channel        : Channel.t    }
  (*
    try { body } catch { handlers }, with result type result_type.
    The handler is a match on exception_binder (of type exception_type):
    the translation of Sail's handlers, plus a rethrow of what they do not catch.
    caught lists the constructors of exception_type that the handlers may catch.
    channel says what the try catches (see Channel); a try of an EarlyReturn channel catches everything.
    Only produced by the translation of a function body; SailToNanosail.Exceptions
    replaces it (see there).
  *)
  | Try               of { body             : t                 ;
                           result_type      : Type.t            ;
                           exception_binder : Identifier.t      ;
                           exception_type   : Type.t            ;
                           handler          : t                 ;
                           caught           : Identifier.t list ;
                           channel          : Channel.t         }

and match_pattern =
  | MatchList    of { matched      : Identifier.t                    ;
                      element_type : Type.t                          ;
                      when_cons    : Identifier.t * Identifier.t * t ;
                      when_nil     : t                               }
  | MatchProduct of { matched      : Identifier.t ;
                      type_fst     : Type.t       ;
                      type_snd     : Type.t       ;
                      id_fst       : Identifier.t ;
                      id_snd       : Identifier.t ;
                      body         : t            }
  | MatchTuple   of { matched      : Identifier.t                 ;
                      binders      : (Identifier.t * Type.t) list ;
                      body         : t                            }
  | MatchBool    of { condition    : Identifier.t ;
                      when_true    : t            ;
                      when_false   : t            }
  | MatchEnum    of { matched      : Identifier.t       ;
                      matched_type : Identifier.t       ;
                      cases        : t Identifier.Map.t }
  | MatchVariant of { matched      : Identifier.t                             ;
                      matched_type : Identifier.t                             ;
                      cases        : (Identifier.t list * t) Identifier.Map.t }
  (*
    match <matched> {
      inl <fst when_left>  => <snd when_left>,
      inr <fst when_right> => <snd when_right>
    }
  *)
  | MatchSum     of { matched      : Identifier.t     ;
                      left_type    : Type.t           ;
                      right_type   : Type.t           ;
                      when_left    : Identifier.t * t ;
                      when_right   : Identifier.t * t }


(*
   Removes any top-level Located wrappers from a statement, exposing the
   underlying statement. Useful when pattern matching on the structure of a
   statement, where the (purely informational) location wrappers would
   otherwise get in the way.
*)
(* TODO start using this function, or remove it *)
let rec strip_location (statement : t) : t =
  match statement with
  | Located (_, inner) -> strip_location inner
  | _                  -> statement


let rec equal
    (statement_1 : t)
    (statement_2 : t) : bool
  =
  let equal_match_patterns
    (pattern_1 : match_pattern)
    (pattern_2 : match_pattern) : bool
    =
    match pattern_1 with
    | MatchEnum { matched = matched_1; matched_type = matched_type_1; cases = cases_1 } -> begin
        match pattern_2 with
        | MatchEnum { matched = matched_2; matched_type = matched_type_2; cases = cases_2 } -> begin
            Identifier.equal
              matched_1
              matched_2
            &&
            Identifier.equal
              matched_type_1
              matched_type_2
            &&
            Identifier.Map.equal equal
              cases_1
              cases_2
          end
        | _ -> false
      end
    | MatchSum data_1 -> begin
        match pattern_2 with
        | MatchSum data_2 -> begin
            let equal_case
                ((binder_1, statement_1) : Identifier.t * t)
                ((binder_2, statement_2) : Identifier.t * t) : bool
              =
              Identifier.equal
                binder_1
                binder_2
              &&
              equal
                statement_1
                statement_2
            in
            Identifier.equal
              data_1.matched
              data_2.matched
            &&
            Type.equal
              data_1.left_type
              data_2.left_type
            &&
            Type.equal
              data_1.right_type
              data_2.right_type
            &&
            equal_case
              data_1.when_left
              data_2.when_left
            &&
            equal_case
              data_1.when_right
              data_2.when_right
          end
        | _ -> false
      end
    | MatchVariant { matched = matched_1; matched_type = matched_type_1; cases = cases_1 } -> begin
        match pattern_2 with
        | MatchVariant { matched = matched_2; matched_type = matched_type_2; cases = cases_2 } -> begin
            let equal_cases
                ((binder_identifiers_1, statement_1) : Identifier.t list * t)
                ((binder_identifiers_2, statement_2) : Identifier.t list * t)
              =
              List.equal Identifier.equal
                binder_identifiers_1
                binder_identifiers_2
              &&
              equal
                statement_1
                statement_2
            in
            Identifier.equal
              matched_1
              matched_2
            &&
            Identifier.equal
              matched_type_1
              matched_type_2
            &&
            Identifier.Map.equal equal_cases
              cases_1
              cases_2
          end
        | _ -> false
      end
    | MatchBool { condition = condition_1; when_true = when_true_1; when_false = when_false_1 } -> begin
        match pattern_2 with
        | MatchBool { condition = condition_2; when_true = when_true_2; when_false = when_false_2 } -> begin
            Identifier.equal
              condition_1
              condition_2
            &&
            equal
              when_true_1
              when_true_2
            &&
            equal
              when_false_1
              when_false_2
          end
        | _ -> false
      end
    | MatchTuple { matched = matched_1; binders = binders_1; body = body_1 } -> begin
        match pattern_2 with
        | MatchTuple { matched = matched_2; binders = binders_2; body = body_2 } -> begin
            Identifier.equal
              matched_1
              matched_2
            &&
            List.equal
              (Tuple.Pair.equal Identifier.equal Type.equal)
              binders_1
              binders_2
            &&
            equal
              body_1
              body_2
          end
        | _ -> false
      end
    | MatchProduct data_1 -> begin
        match pattern_2 with
        | MatchProduct data_2 -> begin
            Identifier.equal
              data_1.matched
              data_2.matched
            &&
            Type.equal
              data_1.type_fst
              data_2.type_fst
            &&
            Type.equal
              data_1.type_snd
              data_2.type_snd
            &&
            Identifier.equal
              data_1.id_fst
              data_2.id_fst
            &&
            Identifier.equal
              data_1.id_snd
              data_2.id_snd
            &&
            equal
              data_1.body
              data_2.body
          end
        | _ -> false
      end
    | MatchList data_1 -> begin
        match pattern_2 with
        | MatchList data_2 -> begin
            let id_head_1, id_tail_1, when_cons_1 = data_1.when_cons
            and id_head_2, id_tail_2, when_cons_2 = data_2.when_cons
            in
            Identifier.equal
              data_1.matched
              data_2.matched
            &&
            Type.equal
              data_1.element_type
              data_2.element_type
            &&
            Identifier.equal
              id_head_1
              id_head_2
            &&
            Identifier.equal
              id_tail_1
              id_tail_2
            &&
            equal
              when_cons_1
              when_cons_2
            &&
            equal
              data_1.when_nil
              data_2.when_nil
          end
        | _ -> false
      end
  in

  (* Statements' equality is modulo location information. *)
  match statement_1, statement_2 with
  | Located (_, inner_statement_1), _ -> equal inner_statement_1 statement_2
  | _, Located (_, inner_statement_2) -> equal statement_1 inner_statement_2
  | _, _ ->

  match statement_1 with
  | Match match_pattern_1 -> begin
      match statement_2 with
      | Match match_pattern_2 -> begin
          equal_match_patterns
            match_pattern_1
            match_pattern_2
        end
      | _                     -> false
    end

  | Expression expression_1 -> begin
      match statement_2 with
      | Expression expression_2 -> begin
          Expression.equal
            expression_1
            expression_2
        end
      | _                       -> false
    end

  | Call (identifier_1, arguments_1) -> begin
      match statement_2 with
      | Call (identifier_2, arguments_2) -> begin
          Identifier.equal
            identifier_1
            identifier_2
          &&
          List.equal Expression.equal
            arguments_1
            arguments_2
        end
      | _ -> false
    end

  | Let data_1 -> begin
      match statement_2 with
      | Let data_2 -> begin
          Identifier.equal
            data_1.binder
            data_2.binder
          &&
          Type.equal
            data_1.binding_statement_type
            data_2.binding_statement_type
          &&
          equal
            data_1.binding_statement
            data_2.binding_statement
          &&
          equal
            data_1.body_statement
            data_2.body_statement
        end
      | _ -> false
    end

  | DestructureRecord data_1 -> begin
      match statement_2 with
      | DestructureRecord data_2 -> begin
          Identifier.equal
            data_1.record_type_identifier
            data_2.record_type_identifier
          &&
          List.equal Identifier.equal
            data_1.field_identifiers
            data_2.field_identifiers
          &&
          List.equal Identifier.equal
            data_1.binders
            data_2.binders
          &&
          equal
            data_1.destructured_record
            data_2.destructured_record
          &&
          equal
            data_1.body
            data_2.body
        end
      | _ -> false
    end

  | Seq (left_1, right_1) -> begin
      match statement_2 with
      | Seq (left_2, right_2) -> begin
          equal
            left_1
            left_2
          &&
          equal
            right_1
            right_2
        end
      | _                     -> false
    end

  | ReadRegister register_identifier_1 -> begin
      match statement_2 with
      | ReadRegister register_identifier_2 -> begin
          Identifier.equal
            register_identifier_1
            register_identifier_2
        end
      | _                                  -> false
    end

  | WriteRegister data_1 -> begin
      match statement_2 with
      | WriteRegister data_2 -> begin
          Identifier.equal
            data_1.register_identifier
            data_2.register_identifier
          &&
          Identifier.equal
            data_1.written_value
            data_2.written_value
        end
      | _ -> false
    end

  | Cast (statement_1, type_1) -> begin
      match statement_2 with
      | Cast (statement_2, type_2) -> begin
          equal
            statement_1
            statement_2
          &&
          Type.equal
            type_1
            type_2
        end
      | _ -> false
    end

  | Fail (type_1, message_1) -> begin
      match statement_2 with
      | Fail (type_2, message_2) -> begin
        Type.equal
          type_1
          type_2
        &&
        String.equal
          message_1
          message_2
        end
      | _ -> false
    end

  | Unconstrained type_1 -> begin
      match statement_2 with
      | Unconstrained type_2 -> Type.equal type_1 type_2
      | _ -> false
    end

  | AssignVariable data_1 -> begin
      match statement_2 with
      | AssignVariable data_2 -> begin
          Identifier.equal
            data_1.variable_identifier
            data_2.variable_identifier
          &&
          equal
            data_1.assigned_value
            data_2.assigned_value
        end
      | _ -> false
    end

  | Specialize data_1 -> begin
      match statement_2 with
      | Specialize data_2 -> begin
          List.equal (fun (i1, v1) (i2, v2) -> Identifier.equal i1 i2 && Z.equal v1 v2) data_1.equalities data_2.equalities
          &&
          List.equal Numeric.Constraint.equal data_1.facts data_2.facts
          &&
          List.equal (fun (i1, t1) (i2, t2) -> Identifier.equal i1 i2 && Type.equal t1 t2) data_1.rebinds data_2.rebinds
          &&
          Type.equal data_1.result_type data_2.result_type
          &&
          equal data_1.body data_2.body
        end
      | _ -> false
    end

  | Throw data_1 -> begin
      match statement_2 with
      | Throw data_2 -> begin
          Expression.equal data_1.value data_2.value
          &&
          Type.equal data_1.typ data_2.typ
          &&
          Type.equal data_1.exception_type data_2.exception_type
          &&
          Channel.equal data_1.channel data_2.channel
        end
      | _ -> false
    end

  | Try data_1 -> begin
      match statement_2 with
      | Try data_2 -> begin
          equal data_1.body data_2.body
          &&
          Type.equal data_1.result_type data_2.result_type
          &&
          Identifier.equal data_1.exception_binder data_2.exception_binder
          &&
          Type.equal data_1.exception_type data_2.exception_type
          &&
          equal data_1.handler data_2.handler
          &&
          List.equal Identifier.equal data_1.caught data_2.caught
          &&
          Channel.equal data_1.channel data_2.channel
        end
      | _ -> false
    end

  (* Unreachable: Located is stripped above. Handled correctly for safety. *)
  | Located (_, inner_statement_1) -> equal inner_statement_1 statement_2


let rec to_fexpr (statement : t) : FExpr.t =
  let match_pattern_to_fexpr (pattern : match_pattern) : FExpr.t =
    match pattern with
    | MatchList { matched; element_type; when_cons; when_nil } -> begin
        let matched' =
          Identifier.to_fexpr matched
        and element_type' =
          Type.to_fexpr element_type
        and when_cons' =
          let head_identifier, tail_identifier, body = when_cons
          in
          FExpr.mk_application
            ~keyword:[
              ("head", Identifier.to_fexpr head_identifier);
              ("tail", Identifier.to_fexpr tail_identifier);
              ("body", to_fexpr body                      );
            ]
            "WhenCons"
        and when_nil' =
          to_fexpr when_nil
        in
        let keyword =
          [
            ("matched"     , matched'     );
            ("element_type", element_type');
            ("when_cons"   , when_cons'   );
            ("when_nil"    , when_nil'    );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchList"
      end

    | MatchProduct { matched; id_fst; id_snd; type_fst; type_snd; body } -> begin
        let keyword =
          [
            ("matched" , Identifier.to_fexpr matched);
            ("id_fst"  , Identifier.to_fexpr id_fst );
            ("id_snd"  , Identifier.to_fexpr id_snd );
            ("type_fst", Type.to_fexpr type_fst     );
            ("type_snd", Type.to_fexpr type_snd     );
            ("body"    , to_fexpr body              );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchProduct"
      end

    | MatchTuple { matched; binders; body } -> begin
        let fexpr_of_pair (identifier, typ) =
          FExpr.mk_application ~positional:[Identifier.to_fexpr identifier; Type.to_fexpr typ] "Stm:MatchTuple"
        in
        let keyword =
          [
            ("matched", Identifier.to_fexpr matched                       );
            ("binders", FExpr.mk_list @@ List.map binders ~f:fexpr_of_pair);
            ("body"   , to_fexpr body                                     )
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchTuple"
      end

    | MatchBool { condition; when_true; when_false } -> begin
        let keyword =
          [
            ("condition" , Identifier.to_fexpr condition);
            ("when_true" , to_fexpr when_true           );
            ("when_false", to_fexpr when_false          );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchBool"
      end

    | MatchEnum { matched; matched_type; cases } -> begin
        let cases' =
          let case_to_fexpr (enum_identifier, statement) =
            FExpr.mk_application ~positional:[Identifier.to_fexpr enum_identifier; to_fexpr statement] "Case"
          in
          let items =
            List.map ~f:case_to_fexpr @@ Identifier.Map.to_alist cases
          in
          FExpr.mk_list items
        in
        let keyword =
          [
            ("matched"     , Identifier.to_fexpr matched     );
            ("matched_type", Identifier.to_fexpr matched_type);
            ("cases"       , cases'                          );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchEnum"
      end

    | MatchVariant { matched; matched_type; cases } -> begin
        let cases' =
          let case_to_fexpr (constructor, (identifiers, clause)) =
            let keyword =
              [
                ("constructor", Identifier.to_fexpr constructor                             );
                ("binders"    , FExpr.mk_list @@ List.map ~f:Identifier.to_fexpr identifiers);
                ("clause"     , to_fexpr clause                                             );
              ]
            in
            FExpr.mk_application ~keyword:keyword "Case"
          in
          let items =
            List.map ~f:case_to_fexpr @@ Identifier.Map.to_alist cases
          in
          FExpr.mk_list items
        in
        let keyword =
          [
            ("matched"     , Identifier.to_fexpr matched     );
            ("matched_type", Identifier.to_fexpr matched_type);
            ("cases"       , cases'                          );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchVariant"
      end

    | MatchSum { matched; left_type; right_type; when_left; when_right } -> begin
        let case_to_fexpr ((binder, clause) : Identifier.t * t) : FExpr.t =
          let keyword =
            [
              ("binder", Identifier.to_fexpr binder);
              ("clause", to_fexpr clause           );
            ]
          in
          FExpr.mk_application ~keyword "Case"
        in
        let keyword =
          [
            ("matched"   , Identifier.to_fexpr matched );
            ("left_type" , Type.to_fexpr left_type     );
            ("right_type", Type.to_fexpr right_type    );
            ("when_left" , case_to_fexpr when_left     );
            ("when_right", case_to_fexpr when_right    );
          ]
        in
        FExpr.mk_application ~keyword "Stm:MatchSum"
      end

  and expression_to_fexpr (expression : Expression.t) : FExpr.t =
    FExpr.mk_application ~positional:[Expression.to_fexpr expression] "Stm:Expression"

  and call_to_fexpr
      (identifier : Identifier.t)
      (arguments : Expression.t list)
    =
    let keyword =
      [
        ("function_id", Identifier.to_fexpr identifier                            );
        ("arguments"  , FExpr.mk_list @@ List.map ~f:Expression.to_fexpr arguments);
      ]
    in
    FExpr.mk_application ~keyword "Stm:Call"

  and let_to_fexpr
      (binder                 : Identifier.t)
      (binding_statement_type : Type.t      )
      (binding_statement      : t           )
      (body_statement         : t           ) : FExpr.t
    =
    let keyword =
      [
        ("binder"     , Identifier.to_fexpr binder          );
        ("bound_type" , Type.to_fexpr binding_statement_type);
        ("bound_value", to_fexpr binding_statement          );
        ("body"       , to_fexpr body_statement             );
      ]
    in
    FExpr.mk_application ~keyword "Stm:Let"

  and destructure_record_to_fexpr
      (record_type_identifier : Identifier.t     )
      (field_identifiers      : Identifier.t list)
      (binders                : Identifier.t list)
      (destructured_record    : t                )
      (body                   : t                ) : FExpr.t
    =
    let keyword =
      [
        ("record_type", Identifier.to_fexpr record_type_identifier                        );
        ("fields"     , FExpr.mk_list @@ List.map ~f:Identifier.to_fexpr field_identifiers);
        ("binders"    , FExpr.mk_list @@ List.map ~f:Identifier.to_fexpr binders          );
        ("record"     , to_fexpr destructured_record                                      );
        ("body"       , to_fexpr body                                                     );
      ]
    in
    FExpr.mk_application ~keyword "Stm:DestructureRecord"

  and seq_to_fexpr
      (e1 : t)
      (e2 : t) : FExpr.t
    =
    FExpr.mk_application ~positional:[to_fexpr e1; to_fexpr e2] "Sequence"

  and read_register_to_fexpr (register_identifier : Identifier.t) : FExpr.t =
    FExpr.mk_application ~positional:[Identifier.to_fexpr register_identifier] "ReadRegister"

  and write_register_to_fexpr
      (register_identifier : Identifier.t)
      (value               : Identifier.t) : FExpr.t
    =
    let keyword =
      [
        ("register", Identifier.to_fexpr register_identifier);
        ("value", Identifier.to_fexpr value)
      ]
    in
    FExpr.mk_application ~keyword "Stm:WriteRegister"

  and assign_variable_to_fexpr
      (variable_identifier : Identifier.t)
      (assigned_value      : t           ) : FExpr.t
    =
    let keyword =
      [
        ("variable", Identifier.to_fexpr variable_identifier);
        ("value", to_fexpr assigned_value)
      ]
    in
    FExpr.mk_application ~keyword "Stm:AssignVariable"

  and cast_to_fexpr
      (expression : t     )
      (typ        : Type.t) : FExpr.t
    =
    let keyword =
      [
        ("type", Type.to_fexpr typ);
        ("value", to_fexpr expression)
      ]
    in
    FExpr.mk_application ~keyword "Stm:Cast"

  and fail_to_fexpr (typ : Type.t) (message : string) : FExpr.t =
    let keyword =
      [
        ("type", Type.to_fexpr typ);
        ("message", FExpr.mk_string message)
      ]
    in
    FExpr.mk_application ~keyword "Stm:Fail"

  and unconstrained_to_fexpr (typ : Type.t) : FExpr.t =
    let keyword =
      [
        ("type", Type.to_fexpr typ);
      ]
    in
    FExpr.mk_application ~keyword "Stm:Unconstrained"

  and located_to_fexpr (location : Libsail.Parse_ast.l) (statement : t) : FExpr.t =
    let keyword =
      [
        ("location" , FExpr.mk_string @@ Sail.string_of_location location);
        ("statement", to_fexpr statement                                 );
      ]
    in
    FExpr.mk_application ~keyword "Stm:Located"

  in
  match statement with
  | Match pattern                -> match_pattern_to_fexpr pattern
  | Expression expression        -> expression_to_fexpr expression
  | Call (identifier, arguments) -> call_to_fexpr identifier arguments
  | Seq (t1, t2)                 -> seq_to_fexpr t1 t2
  | ReadRegister id              -> read_register_to_fexpr id
  | Cast (expression, typ)       -> cast_to_fexpr expression typ
  | Fail (typ, message)          -> fail_to_fexpr typ message
  | Unconstrained typ            -> unconstrained_to_fexpr typ
  | Let {
      binder;
      binding_statement_type;
      binding_statement;
      body_statement
    }                            -> let_to_fexpr binder binding_statement_type binding_statement body_statement
  | DestructureRecord {
      record_type_identifier;
      field_identifiers;
      binders;
      destructured_record;
      body
    }                            -> destructure_record_to_fexpr record_type_identifier field_identifiers binders destructured_record body
  | WriteRegister {
      register_identifier;
      written_value
    }                            -> write_register_to_fexpr register_identifier written_value
  | AssignVariable {
      variable_identifier;
      assigned_value
    }                            -> assign_variable_to_fexpr variable_identifier assigned_value
  | Located (location, statement) -> located_to_fexpr location statement
  | Specialize { equalities; facts; rebinds; result_type; body } -> begin
      let keyword =
        [
          ("facts"      , FExpr.mk_list @@ List.map ~f:Numeric.Constraint.to_fexpr facts);
          ("equalities" , FExpr.mk_list @@ List.map equalities ~f:(fun (i, v) -> FExpr.mk_list [ Identifier.to_fexpr i; FExpr.mk_string (Z.to_string v) ]));
          ("rebinds"    , FExpr.mk_list @@ List.map rebinds ~f:(fun (i, t) -> FExpr.mk_list [ Identifier.to_fexpr i; Type.to_fexpr t ]));
          ("result_type", Type.to_fexpr result_type);
          ("body"       , to_fexpr body);
        ]
      in
      FExpr.mk_application ~keyword "Stm:Specialize"
    end
  | Throw { value; typ; exception_type; channel } -> begin
      let keyword =
        [
          ("value"         , Expression.to_fexpr value    );
          ("type"          , Type.to_fexpr typ            );
          ("exception_type", Type.to_fexpr exception_type );
          ("channel"       , Channel.to_fexpr channel     );
        ]
      in
      FExpr.mk_application ~keyword "Stm:Throw"
    end
  | Try { body; result_type; exception_binder; exception_type; handler; caught; channel } -> begin
      let keyword =
        [
          ("body"            , to_fexpr body                                          );
          ("result_type"     , Type.to_fexpr result_type                              );
          ("exception_binder", Identifier.to_fexpr exception_binder                   );
          ("exception_type"  , Type.to_fexpr exception_type                           );
          ("handler"         , to_fexpr handler                                       );
          ("caught"          , FExpr.mk_list @@ List.map ~f:Identifier.to_fexpr caught);
          ("channel"         , Channel.to_fexpr channel                               );
        ]
      in
      FExpr.mk_application ~keyword "Stm:Try"
    end


(*
  Collects all free variables in a given statement.
*)
let rec free_variables (statement : t) : Identifier.Set.t =
  match statement with
  | Match (MatchList { matched; element_type = _; when_cons; when_nil }) -> begin
      let head_identifier, tail_identifier, when_cons_statement = when_cons
      in
      Identifier.Set.diff
        (
          Identifier.Set.unions [
            Identifier.Set.singleton matched;
            free_variables when_cons_statement;
            free_variables when_nil
          ]
        )
        (
          Identifier.Set.of_list [ head_identifier; tail_identifier ]
        )
    end

  | Match (MatchProduct { matched; type_fst = _; type_snd = _; id_fst; id_snd; body }) -> begin
      Identifier.Set.diff
        (
          Identifier.Set.unions [
            Identifier.Set.singleton matched;
            free_variables body
          ]
        )
        (
          Identifier.Set.of_list [ id_fst; id_snd ]
        )
    end

  | Match (MatchSum { matched; left_type = _; right_type = _; when_left; when_right }) -> begin
      let free_variables_of_case ((binder, clause) : Identifier.t * t) : Identifier.Set.t =
        Identifier.Set.remove (free_variables clause) binder
      in
      Identifier.Set.unions [
        Identifier.Set.singleton matched;
        free_variables_of_case when_left;
        free_variables_of_case when_right;
      ]
    end

  | Match (MatchTuple { matched; binders; body }) -> begin
      let binder_free_variables =
        Identifier.Set.of_list @@ List.map ~f:fst binders
      in
      Identifier.Set.diff
        (
          Identifier.Set.unions [
            Identifier.Set.singleton matched;
            binder_free_variables;
            free_variables body;
          ]
        )
        binder_free_variables
    end

  | Match (MatchBool { condition; when_true; when_false }) -> begin
      Identifier.Set.unions [
        Identifier.Set.singleton condition;
        free_variables when_true;
        free_variables when_false;
      ]
    end

  | Match (MatchEnum { matched; matched_type = _; cases }) -> begin
      let free_variables_in_cases =
        Identifier.Set.unions begin
          List.map ~f:free_variables @@ Identifier.Map.data cases
        end
      in
      Identifier.Set.unions [
        Identifier.Set.singleton matched;
        free_variables_in_cases;
      ]
    end

  | Match (MatchVariant { matched; matched_type = _; cases }) -> begin
      let free_variables_in_cases =
        let free_variables_in_case field_binders statement =
          let field_binders =
            Identifier.Set.of_list field_binders
          and statement_free_variables =
            free_variables statement
          in
          Identifier.Set.diff statement_free_variables field_binders
        in
        Identifier.Set.unions begin
          List.map ~f:(Fn.uncurry free_variables_in_case) @@ Identifier.Map.data cases
        end
      in
      Identifier.Set.unions [
        Identifier.Set.singleton matched;
        free_variables_in_cases
      ]
    end

  | Expression expression -> Expression.free_variables expression

  | Call (function_identifier, expressions) -> begin
      Identifier.Set.unions [
        Identifier.Set.singleton function_identifier; (* todo probably should not be included, depends on whether functions are first class citizens *)
        Identifier.Set.unions @@ List.map ~f:Expression.free_variables expressions;
      ]
    end

  | Let { binder; binding_statement_type = _; binding_statement; body_statement } -> begin
      Identifier.Set.unions [
        free_variables binding_statement;
        Identifier.Set.diff
          (free_variables body_statement)
          (Identifier.Set.singleton binder)
      ]
    end

  | DestructureRecord { record_type_identifier = _; field_identifiers = _; binders; destructured_record; body } -> begin
      Identifier.Set.unions [
        free_variables destructured_record;
        Identifier.Set.diff
          (free_variables body)
          (Identifier.Set.of_list binders)
      ]
    end

  | Seq (left, right)                                    -> Identifier.Set.union (free_variables left) (free_variables right)
  | ReadRegister identifier                              -> Identifier.Set.singleton identifier
  | WriteRegister { register_identifier; written_value } -> Identifier.Set.of_list [ register_identifier; written_value ] (* todo check inclusion of register_identifier *)
  | AssignVariable { variable_identifier; assigned_value } -> Identifier.Set.add (free_variables assigned_value) variable_identifier
  | Cast (statement, _)                                  -> free_variables statement
  | Fail _                                               -> Identifier.Set.empty
  | Unconstrained _                                      -> Identifier.Set.empty
  | Located (_, statement)                               -> free_variables statement
  | Specialize { rebinds; body; _ }                      -> Identifier.Set.union (free_variables body) (Identifier.Set.of_list @@ List.map ~f:fst rebinds)
  | Throw { value; _ }                                   -> Expression.free_variables value
  | Try { body; exception_binder; handler; _ }           -> Identifier.Set.union (free_variables body) (Identifier.Set.remove (free_variables handler) exception_binder)


(*
  Collects the variables that a statement assigns to (AssignVariable), by name.
*)
let rec assigned_variables (statement : t) : Identifier.Set.t =
  match statement with
  | Match (MatchList { matched = _; element_type = _; when_cons = (_, _, when_cons); when_nil }) -> Identifier.Set.union (assigned_variables when_cons) (assigned_variables when_nil)
  | Match (MatchProduct { matched = _; type_fst = _; type_snd = _; id_fst = _; id_snd = _; body }) -> assigned_variables body
  | Match (MatchSum { matched = _; left_type = _; right_type = _; when_left = (_, when_left); when_right = (_, when_right) }) -> Identifier.Set.union (assigned_variables when_left) (assigned_variables when_right)
  | Match (MatchTuple { matched = _; binders = _; body }) -> assigned_variables body
  | Match (MatchBool { condition = _; when_true; when_false }) -> Identifier.Set.union (assigned_variables when_true) (assigned_variables when_false)
  | Match (MatchEnum { matched = _; matched_type = _; cases }) -> Identifier.Set.unions @@ List.map ~f:assigned_variables @@ Identifier.Map.data cases
  | Match (MatchVariant { matched = _; matched_type = _; cases }) -> Identifier.Set.unions @@ List.map ~f:(fun (_, clause) -> assigned_variables clause) @@ Identifier.Map.data cases
  | Expression _                                                       -> Identifier.Set.empty
  | Call (_, _)                                                        -> Identifier.Set.empty
  | Let { binder = _; binding_statement_type = _; binding_statement; body_statement } -> Identifier.Set.union (assigned_variables binding_statement) (assigned_variables body_statement)
  | DestructureRecord { record_type_identifier = _; field_identifiers = _; binders = _; destructured_record; body } -> Identifier.Set.union (assigned_variables destructured_record) (assigned_variables body)
  | Seq (left, right)                                                  -> Identifier.Set.union (assigned_variables left) (assigned_variables right)
  | ReadRegister _                                                     -> Identifier.Set.empty
  | WriteRegister _                                                    -> Identifier.Set.empty
  | AssignVariable { variable_identifier; assigned_value }             -> Identifier.Set.add (assigned_variables assigned_value) variable_identifier
  | Cast (statement, _)                                                -> assigned_variables statement
  | Fail _                                                             -> Identifier.Set.empty
  | Unconstrained _                                                    -> Identifier.Set.empty
  | Located (_, statement)                                             -> assigned_variables statement
  | Specialize { body; _ }                                             -> assigned_variables body
  | Throw _                                                            -> Identifier.Set.empty
  | Try { body; handler; _ }                                           -> Identifier.Set.union (assigned_variables body) (assigned_variables handler)


(*
  The equalities and facts of the Specialize nodes in a statement (branches that Sail's flow typing specialises).
*)
let rec specialisations (statement : t) : ((Identifier.t * Z.t) list * Numeric.Constraint.t list) list =
  match statement with
  | Match (MatchList { when_cons = (_, _, when_cons); when_nil; _ })   -> specialisations when_cons @ specialisations when_nil
  | Match (MatchProduct { body; _ })                                   -> specialisations body
  | Match (MatchSum { when_left = (_, when_left); when_right = (_, when_right); _ }) -> specialisations when_left @ specialisations when_right
  | Match (MatchTuple { body; _ })                                     -> specialisations body
  | Match (MatchBool { when_true; when_false; _ })                     -> specialisations when_true @ specialisations when_false
  | Match (MatchEnum { cases; _ })                                     -> List.concat_map ~f:specialisations @@ Identifier.Map.data cases
  | Match (MatchVariant { cases; _ })                                  -> List.concat_map ~f:(fun (_, clause) -> specialisations clause) @@ Identifier.Map.data cases
  | Expression _                                                       -> []
  | Call (_, _)                                                        -> []
  | Let { binding_statement; body_statement; _ }                       -> specialisations binding_statement @ specialisations body_statement
  | DestructureRecord { destructured_record; body; _ }                 -> specialisations destructured_record @ specialisations body
  | Seq (left, right)                                                  -> specialisations left @ specialisations right
  | ReadRegister _                                                     -> []
  | WriteRegister _                                                    -> []
  | AssignVariable { assigned_value; _ }                               -> specialisations assigned_value
  | Cast (statement, _)                                                -> specialisations statement
  | Fail _                                                             -> []
  | Unconstrained _                                                    -> []
  | Specialize { equalities; facts; body; _ }                          -> (equalities, facts) :: specialisations body
  | Located (_, statement)                                             -> specialisations statement
  | Throw _                                                            -> []
  | Try { body; handler; _ }                                           -> specialisations body @ specialisations handler


let contains_specialize (statement : t) : bool =
  not (List.is_empty (specialisations statement))


class virtual ['a] visitor =
  object
    method virtual visit                    : t -> t
    method virtual visit_match              : pattern : match_pattern -> 'a
    method virtual visit_match_list         : matched : Identifier.t -> element_type : Type.t -> when_cons : (Identifier.t * Identifier.t * t) -> when_nil : t -> 'a
    method virtual visit_call               : receiver : Identifier.t -> arguments : Expression.t list -> 'a
    method virtual visit_cast               : statement : t -> cast_to : Type.t -> 'a
    method virtual visit_destructure_record : record_type_identifier : Identifier.t -> field_identifiers : Identifier.t list -> binders : Identifier.t list -> destructured_record : t -> body : t -> 'a
    method virtual visit_expression         : expression : Expression.t -> 'a
    method virtual visit_fail               : typ : Type.t -> message : string -> 'a
    method virtual visit_unconstrained      : typ : Type.t -> 'a
    method virtual visit_let                : binder : Identifier.t -> binding_statement_type : Type.t -> binding_statement : t -> body_statement : t -> 'a
    method virtual visit_match              : pattern : match_pattern -> 'a
    method virtual visit_match_bool         : condition : Identifier.t -> when_true : t -> when_false : t -> 'a
    method virtual visit_match_enum         : matched : Identifier.t -> matched_type : Identifier.t -> cases : t Identifier.Map.t -> 'a
    method virtual visit_match_list         : matched : Identifier.t -> element_type : Type.t -> when_cons : Identifier.t * Identifier.t * t -> when_nil : t -> 'a
    method virtual visit_match_product      : matched : Identifier.t -> type_fst : Type.t -> type_snd : Type.t -> id_fst : Identifier.t -> id_snd : Identifier.t -> body : t -> 'a
    method virtual visit_match_tuple        : matched : Identifier.t -> binders : (Identifier.t * Type.t) list -> body : t -> 'a
    method virtual visit_match_variant      : matched : Identifier.t -> matched_type : Identifier.t -> cases : (Identifier.t list * t) Identifier.Map.t -> 'a
    method virtual visit_match_sum          : matched : Identifier.t -> left_type : Type.t -> right_type : Type.t -> when_left : Identifier.t * t -> when_right : Identifier.t * t -> 'a
    method virtual visit_read_register      : register : Identifier.t -> 'a
    method virtual visit_seq                : left : t -> right : t -> 'a
    method virtual visit_write_register     : register_identifier : Identifier.t -> written_value : Identifier.t -> 'a
    method virtual visit_assign_variable    : variable_identifier : Identifier.t -> assigned_value : t -> 'a
    method virtual visit_specialize         : equalities : (Identifier.t * Z.t) list -> facts : Numeric.Constraint.t list -> rebinds : (Identifier.t * Type.t) list -> result_type : Type.t -> body : t -> 'a
    method virtual visit_throw              : value : Expression.t -> typ : Type.t -> exception_type : Type.t -> channel : Channel.t -> 'a
    method virtual visit_try                : body : t -> result_type : Type.t -> exception_binder : Identifier.t -> exception_type : Type.t -> handler : t -> caught : Identifier.t list -> channel : Channel.t -> 'a
  end


(*
   This visitor does makes a copy of the statement.
   Its purpose is to allow to easily define new rewriters that
   only need to deal with specific cases and therefore only need to
   override the corresponding methods.
*)
class identity_rewriter =
  object(self)
    inherit [t] visitor

    method visit (statement : t) : t =
      match statement with
      | Match pattern                                                                                       -> self#visit_match ~pattern
      | Expression expression                                                                               -> self#visit_expression ~expression
      | Call (receiver, arguments)                                                                          -> self#visit_call ~receiver ~arguments
      | Let { binder; binding_statement_type; binding_statement; body_statement }                           -> self#visit_let ~binder ~binding_statement_type ~binding_statement ~body_statement
      | DestructureRecord { record_type_identifier; field_identifiers; binders; destructured_record; body } -> self#visit_destructure_record ~record_type_identifier ~field_identifiers ~binders ~destructured_record ~body
      | Seq (left, right)                                                                                   -> self#visit_seq ~left ~right
      | ReadRegister register                                                                               -> self#visit_read_register ~register
      | WriteRegister { register_identifier; written_value }                                                -> self#visit_write_register ~register_identifier ~written_value
      | AssignVariable { variable_identifier; assigned_value }                                              -> self#visit_assign_variable ~variable_identifier ~assigned_value
      | Cast (statement, cast_to)                                                                           -> self#visit_cast ~statement ~cast_to
      | Fail (typ, message)                                                                                 -> self#visit_fail ~typ ~message
      | Unconstrained typ                                                                                   -> self#visit_unconstrained ~typ
      | Located (location, statement)                                                                       -> Located (location, self#visit statement)
      | Specialize { equalities; facts; rebinds; result_type; body }                                        -> self#visit_specialize ~equalities ~facts ~rebinds ~result_type ~body
      | Throw { value; typ; exception_type; channel }                                                       -> self#visit_throw ~value ~typ ~exception_type ~channel
      | Try { body; result_type; exception_binder; exception_type; handler; caught; channel }               -> self#visit_try ~body ~result_type ~exception_binder ~exception_type ~handler ~caught ~channel

    method visit_match ~(pattern : match_pattern) : t =
      match pattern with
      | MatchList { matched; element_type; when_cons; when_nil }           -> self#visit_match_list ~matched ~element_type ~when_cons ~when_nil
      | MatchProduct { matched; type_fst; type_snd; id_fst; id_snd; body } -> self#visit_match_product ~matched ~type_fst ~type_snd ~id_fst ~id_snd ~body
      | MatchTuple { matched; binders; body }                              -> self#visit_match_tuple ~matched ~binders ~body
      | MatchBool { condition; when_true; when_false }                     -> self#visit_match_bool ~condition ~when_true ~when_false
      | MatchEnum { matched; matched_type; cases }                         -> self#visit_match_enum ~matched ~matched_type ~cases
      | MatchVariant { matched; matched_type; cases }                      -> self#visit_match_variant ~matched ~matched_type ~cases
      | MatchSum { matched; left_type; right_type; when_left; when_right } -> self#visit_match_sum ~matched ~left_type ~right_type ~when_left ~when_right

    method visit_match_list
        ~(matched      : Identifier.t                   )
        ~(element_type : Type.t                         )
        ~(when_cons    : Identifier.t * Identifier.t * t)
        ~(when_nil     : t                              ) : t
      =
      let (id_head, id_tail, when_cons) = when_cons
      in
      Match begin
        MatchList {
          matched;
          element_type = self#foreign_visit_type element_type;
          when_cons = (id_head, id_tail, self#visit when_cons);
          when_nil = self#visit when_nil
        }
      end

    method visit_match_product
        ~(matched  : Identifier.t)
        ~(type_fst : Type.t      )
        ~(type_snd : Type.t      )
        ~(id_fst   : Identifier.t)
        ~(id_snd   : Identifier.t)
        ~(body     : t           ) : t
      =
      Match begin
        MatchProduct {
          matched;
          type_fst = self#foreign_visit_type type_fst;
          type_snd = self#foreign_visit_type type_snd;
          id_fst;
          id_snd;
          body     = self#visit body;
        }
      end

    method visit_match_tuple
        ~(matched : Identifier.t                )
        ~(binders : (Identifier.t * Type.t) list)
        ~(body    : t                           ) : t
      =
      Match begin
        MatchTuple {
          matched;
          binders = List.map ~f:(fun (id, t) -> (id, self#foreign_visit_type t)) binders;
          body = self#visit body;
        }
      end

    method visit_match_bool
        ~(condition  : Identifier.t)
        ~(when_true  : t           )
        ~(when_false : t           ) : t
      =
      Match begin
        MatchBool {
          condition;
          when_true  = self#visit when_true;
          when_false = self#visit when_false;
        }
      end

    method visit_match_enum
        ~(matched      : Identifier.t      )
        ~(matched_type : Identifier.t      )
        ~(cases        : t Identifier.Map.t) : t
      =
      Match begin
        MatchEnum {
          matched;
          matched_type;
          cases = Identifier.Map.map ~f:self#visit cases
        }
      end

    method visit_match_variant
        ~(matched      : Identifier.t                            )
        ~(matched_type : Identifier.t                            )
        ~(cases        : (Identifier.t list * t) Identifier.Map.t) : t
      =
      Match begin
        MatchVariant {
          matched;
          matched_type;
          cases = Identifier.Map.map_values ~f:(fun (id, stm) -> (id, self#visit stm)) cases
        }
      end

    method visit_match_sum
        ~(matched    : Identifier.t    )
        ~(left_type  : Type.t          )
        ~(right_type : Type.t          )
        ~(when_left  : Identifier.t * t)
        ~(when_right : Identifier.t * t) : t
      =
      let visit_case ((binder, clause) : Identifier.t * t) : Identifier.t * t =
        (binder, self#visit clause)
      in
      Match begin
        MatchSum {
          matched;
          left_type  = self#foreign_visit_type left_type;
          right_type = self#foreign_visit_type right_type;
          when_left  = visit_case when_left;
          when_right = visit_case when_right;
        }
      end

    method visit_expression ~(expression : Expression.t) : t =
      Expression (self#foreign_visit_expression expression)

    method visit_call
        ~(receiver  : Identifier.t     )
        ~(arguments : Expression.t list) : t
      =
      Call (receiver, List.map ~f:self#foreign_visit_expression arguments)

    method visit_destructure_record
        ~(record_type_identifier : Identifier.t     )
        ~(field_identifiers      : Identifier.t list)
        ~(binders                : Identifier.t list)
        ~(destructured_record    : t                )
        ~(body                   : t                ) : t
      =
      DestructureRecord {
        record_type_identifier;
        field_identifiers;
        binders;
        destructured_record = self#visit destructured_record;
        body                = self#visit body;
      }

    method visit_let
        ~(binder                 : Identifier.t)
        ~(binding_statement_type : Type.t      )
        ~(binding_statement      : t           )
        ~(body_statement         : t           ) : t
      =
      Let {
        binder;
        binding_statement_type = self#foreign_visit_type binding_statement_type;
        binding_statement      = self#visit binding_statement;
        body_statement         = self#visit body_statement;
      }

    method visit_seq
        ~(left  : t)
        ~(right : t) : t
      =
      Seq (self#visit left, self#visit right)

    method visit_read_register ~(register : Identifier.t) : t =
      ReadRegister register

    method visit_write_register
        ~(register_identifier : Identifier.t)
        ~(written_value       : Identifier.t) : t
      =
      WriteRegister {
        register_identifier;
        written_value
      }

    method visit_assign_variable
        ~(variable_identifier : Identifier.t)
        ~(assigned_value      : t           ) : t
      =
      AssignVariable {
        variable_identifier;
        assigned_value = self#visit assigned_value
      }

    method visit_cast
        ~(statement : t     )
        ~(cast_to   : Type.t) : t
      =
      Cast (self#visit statement, self#foreign_visit_type cast_to)

    method visit_fail
        ~(typ     : Type.t)
        ~(message : string) : t
      =
      Fail (self#foreign_visit_type typ, message)

    method visit_unconstrained ~(typ : Type.t) : t =
      Unconstrained (self#foreign_visit_type typ)

    method visit_specialize
        ~(equalities  : (Identifier.t * Z.t) list   )
        ~(facts       : Numeric.Constraint.t list    )
        ~(rebinds     : (Identifier.t * Type.t) list)
        ~(result_type : Type.t                      )
        ~(body        : t                           ) : t
      =
      Specialize {
        equalities;
        facts;
        rebinds     = List.map rebinds ~f:(fun (identifier, typ) -> (identifier, self#foreign_visit_type typ));
        result_type = self#foreign_visit_type result_type;
        body        = self#visit body;
      }

    method visit_throw
        ~(value          : Expression.t)
        ~(typ            : Type.t      )
        ~(exception_type : Type.t      )
        ~(channel        : Channel.t   ) : t
      =
      Throw {
        value          = self#foreign_visit_expression value;
        typ            = self#foreign_visit_type typ;
        exception_type = self#foreign_visit_type exception_type;
        channel;
      }

    method visit_try
        ~(body             : t                )
        ~(result_type      : Type.t           )
        ~(exception_binder : Identifier.t     )
        ~(exception_type   : Type.t           )
        ~(handler          : t                )
        ~(caught           : Identifier.t list)
        ~(channel          : Channel.t        ) : t
      =
      Try {
        body             = self#visit body;
        result_type      = self#foreign_visit_type result_type;
        exception_binder;
        exception_type   = self#foreign_visit_type exception_type;
        handler          = self#visit handler;
        caught;
        channel;
      }

    (*
       The method visit_expression operates on Statement values.
       This method operates on Expression values.
    *)
    method foreign_visit_expression (expression : Expression.t) : Expression.t =
      expression

    method foreign_visit_type (typ : Type.t) : Type.t =
      typ
  end


let substitute_numeric_expression_identifier
    (substitution : Identifier.t -> Numeric.Expression.t option)
    (statement    : t                                   ) : t
  =
  let rewriter =
    object
      inherit identity_rewriter

      method! foreign_visit_expression (expression : Expression.t) : Expression.t =
        Expression.substitute_numeric_expression_identifier substitution expression

      method! foreign_visit_type (typ : Type.t) : Type.t =
        Type.substitute_numeric_expression_identifier substitution typ
    end
  in
  rewriter#visit statement


(*
   Simplifies

     let x = statement
     in
     does_not_use_x

   to

     statement; does_not_use_x
*)
let simplify_unused_let_binder (statement : t) : t =
  (*
     A call keeps its let even when the binder is unused: the let's type is what fixes
     the implicit width arguments of a size-polymorphic callee (zero_extend's result width).
  *)
  let rec is_call (statement : t) : bool =
    match statement with
    | Call (_, _)                                   -> true
    | Located (_, statement)                        -> is_call statement
    | Cast (statement, _)                           -> is_call statement
    | Match _ | Expression _ | Let _ | DestructureRecord _ | Seq (_, _) | ReadRegister _
    | WriteRegister _ | AssignVariable _ | Fail (_, _) | Unconstrained _ | Specialize _ | Throw _ | Try _ -> false
  in
  let rewriter =
    object(self)
      inherit identity_rewriter

      method! visit_let ~binder ~binding_statement_type ~binding_statement ~body_statement =
        let binding_statement_type = Type.simplify binding_statement_type
        and binding_statement      = self#visit binding_statement
        and body_statement         = self#visit body_statement
        in
        if
          Identifier.Set.mem (free_variables body_statement) binder || is_call binding_statement
        then
          Let {
            binder;
            binding_statement_type;
            binding_statement;
            body_statement;
          }
        else
          self#visit @@ Seq (binding_statement, body_statement)
    end
  in
  rewriter#visit statement


(*
   Simplifies types that appear in statements.
*)
let simplify_types (statement : t) : t =
  let rewriter =
    object
      inherit identity_rewriter

      method! foreign_visit_type (typ : Type.t) : Type.t =
        Type.simplify typ
    end
  in
  rewriter#visit statement


(*
   Simplifies expressions that appear in statements.
*)
let simplify_expressions (statement : t) : t =
  let rewriter =
    object
      inherit identity_rewriter

      method! foreign_visit_expression (expression : Expression.t) : Expression.t =
        Expression.simplify expression
    end
  in
  rewriter#visit statement


(*
   Simplifies

     (); statement

   to

     statement
*)
let simplify_seq_unit (statement : t) : t =
  let rewriter =
    object(self)
      inherit identity_rewriter

      method! visit_seq ~left ~right =
        let left  = self#visit left
        and right = self#visit right
        in
        match left, right with
        | Expression (Value Unit)             , _ -> right
        | Expression (Variable (_, Type.Unit)), _ -> right
        | _                                       -> Seq (left, right)
    end
  in
  rewriter#visit statement


(*
   Simplifies

     let x = y
     in
     x

   to

     y
*)
let simplify_aliases (statement : t) : t =
  (*
     An alias of a mutable variable, or a mutable variable bound to another variable, must stay:
     in

       let x = y in (x := 5; f(x, y))        and        let x = y in (y := 5; f(x, y))

     x and y have different values after the assignment.
  *)
  let assigned : Identifier.Set.t =
    assigned_variables statement
  in
  let update_substitution substitution x y id =
    if Identifier.equal x id
    then y
    else substitution id
  in
  let forget_substitution substitution id =
    update_substitution substitution id id
  in
  let forget_substitutions substitution ids =
    List.fold ids ~init:substitution ~f:forget_substitution
  in
  let rec rewriter (substitution : Identifier.t -> Identifier.t) =
    object(self)
      inherit identity_rewriter as super

      method! visit_let ~binder ~binding_statement_type ~binding_statement ~body_statement =
        match super#visit binding_statement with
        | Expression (Variable (identifier, _typ)) when not (Identifier.Set.mem assigned binder || Identifier.Set.mem assigned identifier) -> begin
            let updated_substitution (id : Identifier.t) : Identifier.t =
              if Identifier.equal id binder
              then identifier
              else substitution id
            in
            (rewriter updated_substitution)#visit body_statement
          end
        | _ -> super#visit_let ~binder ~binding_statement_type ~binding_statement ~body_statement

      method! visit_match_list ~matched ~element_type ~when_cons ~when_nil =
        let (id_head, id_tail, when_cons) = when_cons
        in
        Match begin
          MatchList {
            matched       = substitution matched;
            element_type;
            when_cons     = (id_head, id_tail, (rewriter @@ forget_substitutions substitution [id_head; id_tail])#visit when_cons);
            when_nil      = self#visit when_nil;
          }
        end

      method! visit_match_bool ~condition ~when_true ~when_false =
        Match begin
          MatchBool {
            condition  = substitution condition;
            when_true  = self#visit when_true;
            when_false = self#visit when_false;
          }
        end

      method! visit_destructure_record ~record_type_identifier ~field_identifiers ~binders ~destructured_record ~body =
        DestructureRecord {
          record_type_identifier;
          field_identifiers;
          binders;
          destructured_record = self#visit destructured_record;
          body = (rewriter @@ forget_substitutions substitution binders)#visit body;
        }

      method! visit_match_product ~matched ~type_fst ~type_snd ~id_fst ~id_snd ~body =
        Match begin
          MatchProduct {
            matched = substitution matched;
            type_fst;
            type_snd;
            id_fst;
            id_snd;
            body = (rewriter @@ forget_substitutions substitution [ id_fst; id_snd ])#visit body;
          }
        end

      method! visit_match_enum ~matched ~matched_type ~cases =
        Match begin
          MatchEnum {
            matched = substitution matched;
            matched_type;
            cases = Identifier.Map.map_values ~f:self#visit cases
          }
        end

      method! visit_match_variant ~matched ~matched_type ~cases =
        let process_case (binders, body) =
          (binders, (rewriter @@ forget_substitutions substitution binders)#visit body)
        in
        Match begin
          MatchVariant {
            matched = substitution matched;
            matched_type;
            cases = Identifier.Map.map_values ~f:process_case cases
          }
        end

      method! visit_match_sum ~matched ~left_type ~right_type ~when_left ~when_right =
        let process_case (binder, body) =
          (binder, (rewriter @@ forget_substitution substitution binder)#visit body)
        in
        Match begin
          MatchSum {
            matched    = substitution matched;
            left_type;
            right_type;
            when_left  = process_case when_left;
            when_right = process_case when_right;
          }
        end

      method! visit_write_register ~register_identifier ~written_value =
        WriteRegister {
          register_identifier;
          written_value = substitution written_value
        }

      method! visit_match_tuple ~matched ~binders ~body =
        Match begin
          MatchTuple {
            matched = substitution matched;
            binders;
            body = (rewriter @@ forget_substitutions substitution @@ List.map ~f:fst binders)#visit body;
          }
        end

      method! visit_try ~body ~result_type ~exception_binder ~exception_type ~handler ~caught ~channel =
        Try {
          body             = self#visit body;
          result_type;
          exception_binder;
          exception_type;
          handler          = (rewriter @@ forget_substitution substitution exception_binder)#visit handler;
          caught;
          channel;
        }

      method! foreign_visit_expression expression =
        Expression.substitute_variable substitution expression
    end
  in
  (rewriter @@ Fn.id)#visit statement


(*
   Performs all simplifications repeatedly until a fixed point is found.
*)
let simplify (statement : t) : t =
  let pass =
    simplify_expressions <. simplify_types <. simplify_unused_let_binder <. simplify_seq_unit <. simplify_aliases
  in
  Fn.fixed_point ~f:pass ~equal:equal statement


(*
   Builds a sequence that runs the given statements in list order:
   [a; b; c] becomes Seq (a, Seq (b, c)).
   Fails on an empty list.
*)
let make_sequence (statements : t list) : t =
  match List.rev statements with
  | []                          -> failwith "Cannot build a sequence of zero statements"
  | last :: preceding_reversed -> List.fold_left preceding_reversed ~init:last ~f:(fun sequence statement -> Seq (statement, sequence))


(* The types that a statement's lets, matches and the like mention (not those inside expressions) *)
let types (statement : t) : Type.t list =
  let collected : Type.t list ref = ref []
  in
  let collector =
    object
      inherit identity_rewriter

      method! foreign_visit_type (typ : Type.t) : Type.t =
        collected := typ :: !collected;
        typ
    end
  in
  ignore (collector#visit statement : t);
  List.rev !collected

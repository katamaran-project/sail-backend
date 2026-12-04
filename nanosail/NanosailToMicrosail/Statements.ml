open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end

module Stm = MuSailIR.Stm


let parenthesize =
  GC.lift ~f:(PP.(surround parens))


(* The tag of a union or record type: Ures_bool, or (Ures_bits _) for a family (see Exp.tag) *)
let pp_tag (reified_name : Ast.Identifier.t -> Ast.Identifier.t) (tag : MuSailIR.Exp.tag) : PP.t =
  Types.Families.tag_argument tag.parameters (Identifier.pp @@ reified_name tag.type_identifier)


(*

   Converts the following Sail code

     match <matched> {
       [||]               => when_nil,
       id_head :: id_tail => when_cons_body
     }

*)
let rec pp_match_list
    ~(matched   : Stm.t           )
    ~(when_nil  : Stm.t           )
    ~(head      : Ast.Identifier.t)
    ~(tail      : Ast.Identifier.t)
    ~(when_cons : Stm.t           ) : PP.t GC.t
  =
  let* pp_matched   = parenthesize @@ pp_stm matched
  and* pp_when_nil  = parenthesize @@ pp_stm when_nil
  and* pp_when_cons = parenthesize @@ pp_stm when_cons
  in
  let pp_id_head = Identifier.pp head
  and pp_id_tail = Identifier.pp tail
  in
  GC.return begin
    PP.annotate [%here] begin
      MuSail.Statement.Match.pp_list
        ~matched_value:pp_matched
        ~when_nil:pp_when_nil
        ~head_identifier:pp_id_head
        ~tail_identifier:pp_id_tail
        ~when_cons:pp_when_cons
    end
  end

and pp_match_product
    ~(matched : Stm.t           )
    ~(first   : Ast.Identifier.t)
    ~(second  : Ast.Identifier.t)
    ~(body    : Stm.t           ) : PP.t GC.t
  =
  let* pp_matched = parenthesize @@ pp_stm matched
  and* pp_body    = parenthesize @@ pp_stm body
  in
  let pp_id_fst = PP.(surround dquotes) (Identifier.pp first)
  and pp_id_snd = PP.(surround dquotes) (Identifier.pp second)
  in
  GC.return begin
      PP.annotate [%here] begin
          MuSail.Statement.Match.pp_product
            ~matched_value:pp_matched
            ~fst_identifier:pp_id_fst
            ~snd_identifier:pp_id_snd
            ~body:pp_body
        end
    end

and pp_match_tuple
    ~(matched : Stm.t                )
    ~(binders : Ast.Identifier.t list)
    ~(body    : Stm.t                ) : PP.t GC.t
  =
  let* pp_matched = parenthesize @@ pp_stm matched
  and* pp_body    = parenthesize @@ pp_stm body
  in
  let pp_binders : PP.t list =
    List.map binders ~f:(fun id -> PP.(surround dquotes) (Identifier.pp id))
  in
  GC.return begin
    PP.annotate [%here] begin
      MuSail.Statement.Match.pp_tuple
        ~matched_value:pp_matched
        ~binders:pp_binders
        ~body:pp_body
    end
  end

and pp_if
    ~(condition  : Stm.t)
    ~(when_true  : Stm.t)
    ~(when_false : Stm.t) : PP.t GC.t
  =
  let* pp_condition  = parenthesize @@ pp_stm condition
  and* pp_when_true  = pp_stm when_true
  and* pp_when_false = pp_stm when_false
  in
  GC.return begin
      PP.annotate [%here] @@ begin
        MuSail.Statement.pp_conditional
          ~condition:pp_condition
          ~when_true:pp_when_true
          ~when_false:pp_when_false
      end
    end


(*
   Translates a match against enums.

   Two translations are supported:
   - pretty printed using the special match notation (see pp_using_match_notation)
   - ugly printed using the raw pp_match_enum
*)
and pp_match_enum
    ~(matched         : Stm.t                          )
    ~(enum_identifier : Ast.Identifier.t               )
    ~(cases           : (Ast.Identifier.t * Stm.t) list) : PP.t GC.t
  =
  (*
     Reified enum type
  *)
  let pp_matched_type : PP.t =
    PP.annotate [%here] @@ Identifier.pp @@ Identifier.reified_enum_name enum_identifier
  in
  (* Statement whose value is being matched, in parentheses *)
  let* pp_matched_statement = parenthesize @@ pp_stm matched
  in
  (*
     Translates match statement using muSail's special notation.
      For example,
        enum MyEnum = { x, y }

       val foo : MyEnum -> int
       function foo(e) = match e {
         x => 1,
         y => 2
       }

     has its match expression converted to

       match: (stm_exp (exp_var "жmatched0")) in Emyenum with
       | x  =>  stm_exp (exp_int 1%Z)
       | y  =>  stm_exp (exp_int 2%Z)
       end

  *)
  let pp_using_match_notation () =
    let* pp_cases : PP.t list =
      (*
         Converts a match case

           Foo => statement

         to

           | Foo => statement
      *)
      let pp_case
          (constructor_identifier : Ast.Identifier.t)
          (clause_statement       : Stm.t           ) : PP.t GC.t
        =
        let pp_pattern =
          Identifier.pp constructor_identifier
        in
        let* pp_clause =
          pp_stm clause_statement
        in
        GC.return begin
            PP.annotate [%here] begin
                PP.(separate_horizontally ~separator:space [
                        string "|";
                        pp_pattern;
                        string " => ";
                        pp_clause
                ])
              end
          end
      in
      GC.map ~f:(Fn.uncurry pp_case) cases
    in
    (*
       Generates final translation of match

         match: <matched> in <type> with
         | c1 -> stm
         | c2 -> stm
         end
    *)
    GC.return begin
        PP.annotate [%here] begin
            PP.vertical begin
                List.build_list begin fun { add; addall; _ } -> begin
                      add @@ PP.annotate [%here] @@ PP.(separate_horizontally ~separator:space
                                   [
                                     string "match:";
                                     pp_matched_statement;
                                     string "in";
                                     pp_matched_type;
                                     string "with"
                                   ]
                             );
                      addall pp_cases;
                      add @@ PP.annotate [%here] @@ PP.string "end"
                    end
                  end
              end
          end
      end

  (*
     Alternative match translation function.
     Uses stm_match_enum.

     For example,

       enum MyEnum = { x, y }

       val foo : MyEnum -> int
       function foo(e) = match e {
         x => 1,
         y => 2
       }

     has its match expression converted to

       stm_match_enum Emyenum
                      (stm_exp (exp_var "жmatched0"))
                      (fun K => match K with
                                | x => stm_exp (exp_int 1%Z)
                                | y => stm_exp (exp_int 2%Z)
                                end)
  *)
  and pp_using_stm_match_enum () =
    (*
       todo: should perhaps be a generated unique id
    *)
    let pp_lambda_parameter : PP.t =
      PP.annotate [%here] @@ PP.string "K"
    in
    let* pp_cases : PP.t =
      (*
         Translates a match into a pair of PP's
      *)
      let pp_case
          (constructor_identifier : Ast.Identifier.t)
          (clause_statement       : Stm.t           ) : (PP.t * PP.t) GC.t
        =
        let pp_constructor =
          PP.annotate [%here] @@ Identifier.pp constructor_identifier
        in
        let* pp_clause =
          pp_stm clause_statement
        in
        GC.return (pp_constructor, pp_clause)
      in
      (*
         Generates the body of the lambda
      *)
      let* pp_lambda_body =
        let* pp_match_cases =
          GC.map ~f:(Fn.uncurry pp_case) cases
        in
        (* Generate Coq match expression *)
        GC.return @@ PP.annotate [%here] @@ Coq.pp_match pp_lambda_parameter pp_match_cases
      in
      (* Wrap everything in a lambda *)
      GC.return @@ PP.annotate [%here] @@ Coq.pp_lambda pp_lambda_parameter pp_lambda_body
    in
    (*
       Puts everything together

         stm_match_enum <type> <matched> <lambda>
    *)
    GC.return begin
        PP.annotate [%here] begin
            Coq.pp_hanging_application
              (PP.string "stm_match_enum")
              [
                pp_matched_type;
                pp_matched_statement;
                PP.(surround parens) pp_cases;
              ]
          end
      end
  in
  (*
     Pick between pretty and ugly printing
     Note that pretty printing is only available for up to 14 cases
     (notations are hardcoded in Katamaran codebase up to 14 cases)
  *)
  if Configuration.(get pretty_print_match_enum) && List.length cases <= 14
  then GC.pp_annotate [%here] @@ pp_using_match_notation ()
  else GC.pp_annotate [%here] @@ pp_using_stm_match_enum ()


(*
   Pretty prints a match where the matched value has a union/variant type.

   stm_match_union_alt_list <reified union type>
                            <statement evaluating to matched value>
                            [ existT <reified union constructor1> (MkAlt <identifiers1> <clause1 statement>);
                              existT <reified union constructor2> (MkAlt <identifiers2> <clause2 statement>);
                              ... ]
                            Logic.I
*)
and pp_match_union
    ~(matched : Stm.t                                                  )
    ~(tag     : MuSailIR.Exp.tag                                       )
    ~(cases   : (Ast.Identifier.t * Ast.Identifier.t list * Stm.t) list) : PP.t GC.t
  =
  let* pp_matched_statement = GC.lift ~f:(PP.annotate [%here]) @@ parenthesize @@ pp_stm matched
  in
  (* Reified union type *)
  let pp_matched_type = PP.annotate [%here] @@ pp_tag Identifier.reified_variant_name tag
  in
  (* List of match cases *)
  let* pp_cases : (PP.t * PP.t list * PP.t) list =
    let pp_case
        ((constructor_id, bindings, body) : Ast.Identifier.t * Ast.Identifier.t list * Stm.t) : (PP.t * PP.t list * PP.t) GC.t
      =
      let pp_constructor =
        PP.annotate [%here] begin
          Identifier.pp @@ Identifier.reified_variant_constructor_name constructor_id
        end
      and pp_bindings =
        List.map ~f:Identifier.pp bindings
      in
      let* pp_body = pp_stm body
      in
      GC.return (pp_constructor, pp_bindings, pp_body)
    in
    GC.map ~f:pp_case cases
  in
  GC.return begin
    PP.annotate [%here] begin
      MuSail.Statement.Match.pp_variant
        ~matched_type:pp_matched_type
        ~matched_value:pp_matched_statement
        ~clauses:pp_cases
    end
  end


and pp_match_sum
    ~(matched      : Stm.t           )
    ~(left_binder  : Ast.Identifier.t)
    ~(when_left    : Stm.t           )
    ~(right_binder : Ast.Identifier.t)
    ~(when_right   : Stm.t           ) : PP.t GC.t
  =
  let* pp_matched_statement = GC.lift ~f:(PP.annotate [%here]) @@ parenthesize @@ pp_stm matched
  in
  let pp_case (binder : Ast.Identifier.t) (clause : Stm.t) : (PP.t * PP.t) GC.t =
    let* pp_clause = parenthesize @@ pp_stm clause
    in
    GC.return (Identifier.pp binder, pp_clause)
  in
  let* pp_left_identifier,  pp_when_left  = pp_case left_binder when_left
  and* pp_right_identifier, pp_when_right = pp_case right_binder when_right
  in
  GC.return begin
    PP.annotate [%here] begin
      MuSail.Statement.Match.pp_sum
        ~matched_value:pp_matched_statement
        ~left_identifier:pp_left_identifier
        ~when_left:pp_when_left
        ~right_identifier:pp_right_identifier
        ~when_right:pp_when_right
    end
  end


(* A call, a foreign call or a builtin, in the context "call to <name>" for failures *)
and pp_call_in_context (name : Ast.Identifier.t) (pp_call : PP.t GC.t) : PP.t GC.t =
  GC.pp_annotate [%here] begin
      GC.with_context (Printf.sprintf "call to %s" @@ Ast.Identifier.to_string name) pp_call
    end


(* stm_assert (<condition>) (exp_string "<message>") *)
and pp_assert
      ~(condition : MuSailIR.Exp.t)
      ~(message   : string        ) : PP.t GC.t
  =
  let* pp_condition = Expressions.pp_exp condition
  in
  GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_assert ~condition:pp_condition ~message:(MuSail.Expression.pp_string @@ Coq.pp_string message)


and pp_let
      ~(binder : Ast.Identifier.t)
      ~(typ    : Ast.Type.t      )
      ~(bound  : Stm.t           )
      ~(body   : Stm.t           ) : PP.t GC.t
  =
  let  pp_binder                 = PP.annotate [%here] @@ Identifier.pp binder
  in
  let* pp_binding_statement      = pp_stm bound
  in
  let* pp_binding_statement_type = Type.pp_type typ
  in
  let* pp_body_statement         = pp_stm body
  in
  if
    Configuration.(get pretty_print_let)
  then
    GC.return begin
        PP.annotate [%here] begin
            MuSail.Statement.pp_let_use_notation
              ~bound_identifier:pp_binder
              ~bound_value_type:pp_binding_statement_type
              ~bound_value:pp_binding_statement
              ~body:pp_body_statement
          end
      end
  else
    GC.return begin
        PP.annotate [%here] begin
            MuSail.Statement.pp_let
              ~bound_identifier:pp_binder
              ~bound_value_type:pp_binding_statement_type
              ~bound_value:pp_binding_statement
              ~body:pp_body_statement
          end
      end


and pp_sequence
      ~(left           : Stm.t            )
      ~(right          : Stm.t            )
      ~(discarded_type : Ast.Type.t option) : PP.t GC.t
  =
  let* pp_left  = parenthesize @@ pp_stm left
  and* pp_right = parenthesize @@ pp_stm right
  in
  match discarded_type with
  | Some discarded_type -> begin
      (* the value is discarded and nothing determines its type: any type will do *)
      let* pp_discarded_type = Type.pp_type discarded_type
      in
      GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_sequence ~left_type:(Some pp_discarded_type) pp_left pp_right
    end
  | None -> GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_sequence pp_left pp_right


and pp_read_register (register_identifier : Ast.Identifier.t) : PP.t GC.t =
  GC.return begin
      PP.annotate [%here] begin
          MuSail.Statement.pp_read_register @@ Identifier.pp register_identifier
        end
    end


and pp_write_register_statement
      ~(register_identifier : Ast.Identifier.t)
      ~(written_value       : Ast.Identifier.t) : PP.t GC.t
  =
  let pp_register_identifier = Identifier.pp register_identifier
  and pp_written_value = Identifier.pp written_value
  in
  GC.return begin
      PP.annotate [%here] begin
          MuSail.Statement.pp_write_register
            ~register_identifier:pp_register_identifier
            ~value_identifier:pp_written_value
        end
  end


(*
   Assignment to a mutable local variable:

     stm_assign "x" (s)
*)
and pp_assign_variable
      ~(variable_identifier : Ast.Identifier.t)
      ~(assigned_value      : Stm.t           ) : PP.t GC.t
  =
  let* pp_assigned_value = pp_stm assigned_value
  in
  GC.return begin
      PP.annotate [%here] begin
          MuSail.Statement.pp_assign
            ~variable_identifier:(Identifier.pp variable_identifier)
            ~assigned_value:pp_assigned_value
        end
  end


and pp_match_record
      ~(record   : Stm.t                                     )
      ~(tag      : MuSailIR.Exp.tag                          )
      ~(bindings : (Ast.Identifier.t * Ast.Identifier.t) list)
      ~(body     : Stm.t                                     ) : PP.t GC.t
  =
  let pp_matched_type =
    pp_tag Identifier.reified_record_name tag
  in
  let* pp_matched_value =
    pp_stm record
  in
  let pp_bindings =
    List.map
      ~f:(fun (field, binder) -> (Identifier.pp field, Identifier.pp binder))
      bindings
  in
  let* pp_body =
    pp_stm body
  in
  GC.return begin
      PP.annotate [%here] begin
          MuSail.Statement.Match.pp_record
            ~matched_type:pp_matched_type
            ~matched_value:pp_matched_value
            ~bindings:pp_bindings
            ~body:pp_body
        end
    end


and pp_fail
    (typ     : Ast.Type.t)
    (message : string    ) : PP.t GC.t
  =
  let pp_message = Coq.pp_string message
  in
  let* pp_typ = Type.pp_type typ
  in
  GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_fail pp_typ pp_message


(*
   An unconstrained value of type σ is a call to the foreign function (unconstrained σ),
   which the generated program declares (see ProgramModule.FunDeclKit and ForeignKit):

     stm_foreign (unconstrained (ty.bvec 32)) env.nil
*)
and pp_unconstrained (typ : Ast.Type.t) : PP.t GC.t =
  let* pp_typ = Type.pp_type typ
  in
  GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_unconstrained pp_typ


(*
   A branch in which Sail's flow typing fixes size variables (see Ast.Statement.Specialize):

     match PeanoNat.Nat.eq_dec kid__p8_times_n 32 with
     | left Heq_kid__p8_times_n  => stm_let "data" (ty.bvec 32)
                                      (stm_exp (sail_cast (fun kid__p8_times_n => ty.bvec kid__p8_times_n) Heq_kid__p8_times_n (exp_var "data")))
                                      body
     | right _                   => stm_fail τ "unreachable: ..."
     end

   Ast.Specialization.of_branch decides what is decided and cast: only the variables that are parameters
   of the function (the type-level identifiers in scope) are decided. The body is already substituted.
*)
and pp_specialize
    ~(equalities  : (Ast.Identifier.t * Z.t) list       )
    ~(facts       : Ast.Numeric.Constraint.t list       )
    ~(rebinds     : (Ast.Identifier.t * Ast.Type.t) list)
    ~(result_type : Ast.Type.t                          )
    ~(body        : Stm.t                               ) : PP.t GC.t
  =
  let* bound = GC.get_bound_type_level_identifiers
  in
  let is_parameter (identifier : Ast.Identifier.t) : bool =
    match bound with
    | None       -> false
    | Some bound -> Ast.Identifier.Set.mem bound identifier
  in
  let specialization : Ast.Specialization.t =
    Ast.Specialization.of_branch ~is_parameter ~equalities ~facts ~rebinds ~result_type
  in
  let proof_name (identifier : Ast.Identifier.t) : PP.t =
    PP.string @@ "Heq_" ^ Ast.Identifier.to_string identifier
  in
  (*
     Casts expression along the cast's steps (backwards: with eq_sym, from the substituted type back):

       sail_cast (fun kid__n => <family>) Heq_kid__n expression
  *)
  let pp_cast ~(backwards : bool) (cast : Ast.Specialization.cast) (expression : PP.t) : PP.t GC.t =
    GC.fold_left cast.steps ~init:expression ~f:(fun expression (step : Ast.Specialization.step) ->
        let* pp_family = Type.pp_type step.family
        in
        let pp_proof =
          if backwards
          then PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ PP.string "eq_sym"; proof_name step.variable ]
          else proof_name step.variable
        in
        GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [
          PP.string "sail_cast";
          PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ PP.string "fun"; Identifier.pp step.variable; PP.string "=>"; pp_family ];
          pp_proof;
          expression;
        ]
      )
  in
  let pp_let_statement ~(binder : PP.t) ~(typ : Ast.Type.t) ~(bound_value : PP.t) ~(body : PP.t) : PP.t GC.t =
    let* pp_typ = Type.pp_type typ
    in
    GC.return @@ MuSail.Statement.pp_let ~bound_identifier:binder ~bound_value_type:pp_typ ~bound_value ~body
  in
  let* pp_body = pp_stm body
  in
  (* the value of the body, cast back to the result type *)
  let* pp_body =
    match specialization.result with
    | Some cast -> begin
        let binder = PP.string "ж_specialized"
        in
        let* pp_cast = pp_cast ~backwards:true cast (PP.(surround parens) @@ MuSail.Expression.pp_variable binder)
        in
        pp_let_statement ~binder ~typ:cast.substituted ~bound_value:pp_body ~body:(MuSail.Statement.pp_expression pp_cast)
      end
    | None -> GC.return pp_body
  in
  (* the variables rebound at their substituted type *)
  let* pp_body =
    GC.fold_left (List.rev specialization.rebinds) ~init:pp_body ~f:(fun pp_body (identifier, cast) ->
        let binder = Identifier.pp identifier
        in
        let* pp_cast = pp_cast ~backwards:false cast (PP.(surround parens) @@ MuSail.Expression.pp_variable binder)
        in
        pp_let_statement ~binder ~typ:cast.substituted ~bound_value:(MuSail.Statement.pp_expression pp_cast) ~body:pp_body
      )
  in
  let* pp_fail =
    let* pp_result_type = Type.pp_type result_type
    in
    GC.return @@ MuSail.Statement.pp_fail pp_result_type (Coq.pp_string specialization.failure_message)
  in
  (* the facts, decided as one conjunction *)
  let pp_body =
    match specialization.facts with
    | []     -> pp_body
    | _ :: _ -> begin
        PP.(surround parens) begin
          Coq.pp_match
            (PP.separate_horizontally ~separator:PP.space [ PP.string "sail_decide"; TypeLevelParameterPrinting.pp_conjunction specialization.facts ])
            [
              (PP.string "left Hfact", pp_body);
              (PP.string "right _", pp_fail);
            ]
        end
      end
  in
  GC.return begin
    PP.annotate [%here] begin
      List.fold_right specialization.equalities ~init:pp_body ~f:(fun (identifier, value) pp_inner ->
          PP.(surround parens) begin
            Coq.pp_match
              (PP.separate_horizontally ~separator:PP.space [ PP.string "PeanoNat.Nat.eq_dec"; Identifier.pp identifier; PP.string (Z.to_string value) ])
              [
                (PP.separate_horizontally ~separator:PP.space [ PP.string "left"; proof_name identifier ], pp_inner);
                (PP.string "right _", pp_fail);
              ]
          end
        )
    end
  end


(* Prints a statement of the muSail IR *)
and pp_stm (statement : Stm.t) : PP.t GC.t =
  GC.pp_annotate [%here] begin
    match statement with
    | Expression expression -> begin
        let* pp_expression = Expressions.pp_exp expression
        in
        GC.return @@ PP.annotate [%here] @@ MuSail.Statement.pp_expression pp_expression
      end
    | Call { callee; arguments }                                             -> pp_call_in_context callee.name @@ FunctionCalls.pp_call callee arguments
    | ForeignCall { foreign_function; arguments }                            -> pp_call_in_context foreign_function @@ FunctionCalls.pp_foreign_call foreign_function arguments
    | CallWithWrongArgumentCount { callee; arguments; expected } -> begin
        pp_call_in_context callee.name @@ FunctionCalls.pp_call_with_wrong_argument_count callee arguments expected
      end
    | Assert { condition; message }                                          -> pp_assert ~condition ~message
    | Let { binder; typ; bound; body }                                       -> pp_let ~binder ~typ ~bound ~body
    | Sequence { left; right; discarded_type }                               -> pp_sequence ~left ~right ~discarded_type
    | ReadRegister register_identifier                                       -> pp_read_register register_identifier
    | WriteRegister { register_identifier; written_value }                   -> pp_write_register_statement ~register_identifier ~written_value
    | Assign { variable_identifier; assigned_value }                         -> pp_assign_variable ~variable_identifier ~assigned_value
    | MatchList { matched; when_nil; head; tail; when_cons }                 -> pp_match_list ~matched ~when_nil ~head ~tail ~when_cons
    | MatchProduct { matched; first; second; body }                          -> pp_match_product ~matched ~first ~second ~body
    | MatchTuple { matched; binders; body }                                  -> pp_match_tuple ~matched ~binders ~body
    | If { condition; when_true; when_false }                                -> pp_if ~condition ~when_true ~when_false
    | MatchEnum { matched; enum_identifier; cases }                          -> pp_match_enum ~matched ~enum_identifier ~cases
    | MatchUnion { matched; tag; cases }                                     -> pp_match_union ~matched ~tag ~cases
    | MatchSum { matched; left_binder; when_left; right_binder; when_right } -> pp_match_sum ~matched ~left_binder ~when_left ~right_binder ~when_right
    | MatchRecord { record; tag; bindings; body }                            -> pp_match_record ~record ~tag ~bindings ~body
    | Fail { typ; message }                                                  -> pp_fail typ message
    | Unconstrained typ                                                      -> pp_unconstrained typ
    | Specialize { equalities; facts; rebinds; result_type; body }           -> pp_specialize ~equalities ~facts ~rebinds ~result_type ~body
    | Located { location; statement }                                        -> GC.with_sail_location location @@ pp_stm statement
    | Hole { message }                                                       -> GC.not_yet_implemented ~message [%here]
    | Failure message                                                        -> GC.fail [%here] message
  end


(* A function body, translated into the muSail IR (see MuSailIR.Translation) and printed *)
let pp_statement (statement : Ast.Statement.t) : PP.t GC.t =
  let* context = Expressions.translation_context
  in
  pp_stm @@ MuSailIR.Translation.of_statement ~context ~scope:Ast.Identifier.Map.empty statement

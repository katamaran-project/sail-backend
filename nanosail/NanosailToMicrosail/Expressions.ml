open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* The width an operator takes: 4, a size as in types (kid__n), or a hole *)
let pp_width (width : MuSailIR.Exp.width) : PP.t GC.t =
  match width with
  | Constant width      -> GC.return @@ PP.string @@ Z.to_string width
  | Size size           -> Numeric.Expression.pp_size_argument size
  | Unknown { message } -> GC.not_yet_implemented ~message [%here]


(* A unary operator: uop.bvnot, (uop.zext (n := 8)), (uop.truncate 8), ... *)
let pp_unary_operator (operator : MuSailIR.Exp.unary_operator) : PP.t GC.t =
  (* (<name> (n := <width>)) *)
  let pp_with_width (name : string) (width : MuSailIR.Exp.width) : PP.t GC.t =
    let* pp_width = pp_width width
    in
    GC.return @@ PP.(surround parens) @@ PP.horizontal [ PP.string name; PP.string " (n := "; pp_width; PP.string ")" ]
  in
  match operator with
  | Not                                             -> GC.return @@ PP.string "uop.not"
  | BitvectorNot                                    -> GC.return @@ PP.string "uop.bvnot"
  | Signed                                          -> GC.return @@ PP.string "uop.signed"
  | Unsigned                                        -> GC.return @@ PP.string "uop.unsigned"
  (* an extension to an unknown width is a hole as a whole, not uop.zext applied to a hole *)
  | Extend { signed = _; width = Unknown { message } } -> GC.not_yet_implemented ~message [%here]
  | Extend { signed; width }                        -> pp_with_width (if signed then "uop.sext" else "uop.zext") width
  | Truncate width                                  -> GC.return @@ PP.(surround parens) @@ Coq.pp_application (PP.string "uop.truncate") [ PP.string (Z.to_string width) ]
  | VectorSubrange { low; length } -> begin
      GC.return @@ PP.(surround parens) @@ Coq.pp_application (PP.string "uop.vector_subrange") [ PP.string (Z.to_string low); PP.string (Z.to_string length) ]
    end
  | GetSliceInt None                                -> GC.return @@ PP.string "uop.get_slice_int"
  | GetSliceInt (Some width)                        -> pp_with_width "uop.get_slice_int" width


(*
   Prints an expression of the muSail IR.
*)
let rec pp_exp (expression : MuSailIR.Exp.t) : PP.t GC.t =
  let pp_parenthesized (expression : MuSailIR.Exp.t) : PP.t GC.t =
    GC.lift ~f:PP.(surround parens) @@ pp_exp expression
  in
  (* exp_val <type> <value> *)
  let pp_with_type (typ : MuSailIR.Ty.t) (pp_value : PP.t GC.t) : PP.t GC.t =
    let* pp_value_type = Type.pp_ty typ
    and* pp_value      = pp_value
    in
    GC.return @@ MuSail.Expression.pp_value ~typ:pp_value_type ~value:pp_value
  in
  let pp_binary_operation
      (operator : MuSailIR.Exp.binary_operator)
      (left     : MuSailIR.Exp.t              )
      (right    : MuSailIR.Exp.t              ) : PP.t GC.t
    =
    (*
       The operands are printed left to right, except for bop.bvapp, whose right operand holds the most
       significant bits: it is printed first, as the left operand of Sail's x @ y. The order only
       matters for the numbering of holes.
    *)
    let* pp_left, pp_right =
      match operator with
      | BitvectorAppend _ -> begin
          let* pp_right = pp_parenthesized right
          and* pp_left  = pp_parenthesized left
          in
          GC.return (pp_left, pp_right)
        end
      | Plus | Minus | Times | And | Or | EqualTo | NotEqualTo | Comparison _ | BitvectorComparison _ | Pair | Cons | Append
      | BitEquality | BitvectorEquality | Equality | Inequality | BitvectorAddition | BitvectorSubtraction
      | BitvectorAnd | BitvectorOr | BitvectorXor | ShiftLeft | ShiftRight | UpdateVectorSubrange _ -> begin
          let* pp_left  = pp_parenthesized left
          and* pp_right = pp_parenthesized right
          in
          GC.return (pp_left, pp_right)
        end
    in
    (* exp_binop <operator> (<left>) (<right>) *)
    let pp_function_notation (pp_operator : PP.t) : PP.t GC.t =
      GC.return @@ Coq.pp_application (PP.string "exp_binop") [ pp_operator; pp_left; pp_right ]
    (* ((<left>)) <operator> ((<right>)) *)
    and pp_infix_notation (pp_operator : PP.t) : PP.t GC.t =
      GC.return @@ PP.horizontal [ PP.(surround parens) pp_left; pp_operator; PP.(surround parens) pp_right ]
    in
    (*
       The operators of Sail's builtins have an infix notation ((<left>) <operator> (<right>)) and/or a function
       notation; with both, pretty-print-binary-operators chooses.
    *)
    let pp_builtin_notation
        ~(infix : PP.t option)
        ~(name  : PP.t option) : PP.t GC.t
      =
      let pp_spaced_infix_notation (pp_operator : PP.t) : PP.t GC.t =
        GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ pp_left; pp_operator; pp_right ]
      in
      match Configuration.(get pretty_print_binary_operators), infix, name with
      | true , Some infix, _         -> pp_spaced_infix_notation infix
      | false, Some infix, None      -> pp_spaced_infix_notation infix
      | _    , _         , Some name -> pp_function_notation name
      | _    , None      , None      -> GC.fail [%here] @@ "no notation for " ^ MuSailIR.Exp.binary_operator_to_string operator
    in
    GC.pp_annotate [%here] begin
      match operator with
      | Pair                                               -> pp_function_notation @@ PP.string "bop.pair"
      | Cons                                               -> pp_function_notation @@ PP.string "bop.cons"
      | Append                                             -> pp_function_notation @@ PP.string "bop.append"
      | BitvectorAppend { low_width; high_width } -> begin
          let* pp_high_width = pp_width high_width
          and* pp_low_width  = pp_width low_width
          in
          pp_function_notation begin
            PP.(surround parens) begin
              Coq.pp_explicit_application
                (PP.string "bop.bvapp")
                [
                  PP.string "_";
                  pp_low_width;
                  pp_high_width;
                ]
            end
          end
        end
      | UpdateVectorSubrange { low; length } -> begin
          let* pp_length = pp_width length
          in
          pp_function_notation begin
            PP.(surround parens) @@ Coq.pp_application (PP.string "bop.update_vector_subrange") [ PP.string (Z.to_string low); pp_length ]
          end
        end
      | Plus                                               -> pp_infix_notation Coq.Operator.addition
      | Minus                                              -> pp_infix_notation Coq.Operator.subtraction
      | Times                                              -> pp_infix_notation Coq.Operator.multiplication
      | And                                                -> pp_infix_notation Coq.Operator.conjunction
      | Or                                                 -> pp_infix_notation Coq.Operator.disjunction
      | EqualTo                                            -> pp_infix_notation Coq.Operator.equality
      | NotEqualTo                                         -> pp_infix_notation Coq.Operator.inequality
      | Comparison LessThan                                -> pp_infix_notation Coq.Operator.less_than
      | Comparison GreaterThan                             -> pp_infix_notation Coq.Operator.greater_than
      | Comparison LessThanOrEqualTo                       -> pp_infix_notation Coq.Operator.less_than_or_equal_to
      | Comparison GreaterThanOrEqualTo                    -> pp_infix_notation Coq.Operator.greater_than_or_equals_to
      | BitvectorComparison (Signed, LessThan)             -> pp_infix_notation MuSail.Operator.Infix.Bitvector.signed_less_than
      | BitvectorComparison (Signed, LessThanOrEqualTo)    -> pp_infix_notation MuSail.Operator.Infix.Bitvector.signed_less_than_or_equal_to
      | BitvectorComparison (Signed, GreaterThan)          -> pp_infix_notation MuSail.Operator.Infix.Bitvector.signed_greater_than
      | BitvectorComparison (Signed, GreaterThanOrEqualTo) -> pp_infix_notation MuSail.Operator.Infix.Bitvector.signed_greater_than_or_equal_to
      | BitvectorComparison (Unsigned, LessThan)           -> pp_infix_notation MuSail.Operator.Infix.Bitvector.unsigned_less_than
      | BitvectorComparison (Unsigned, LessThanOrEqualTo)  -> pp_infix_notation MuSail.Operator.Infix.Bitvector.unsigned_less_than_or_equal_to
      | BitvectorComparison (Unsigned, GreaterThan)        -> pp_infix_notation MuSail.Operator.Infix.Bitvector.unsigned_greater_than
      | BitvectorComparison (Unsigned, GreaterThanOrEqualTo) -> pp_infix_notation MuSail.Operator.Infix.Bitvector.unsigned_greater_than_or_equal_to
      | BitEquality                                        -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.bit_equality)          ~name:None
      | BitvectorEquality                                  -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.Bitvector.equality)    ~name:None
      | Equality                                           -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.bool_equality)         ~name:(Some MuSail.Operator.Name.bool_equality)
      | Inequality                                         -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.bool_equality)         ~name:(Some MuSail.Operator.Name.bool_inequality)
      | BitvectorAddition                                  -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.Bitvector.addition)    ~name:(Some MuSail.Operator.Name.bitvector_addition)
      | BitvectorSubtraction                               -> pp_builtin_notation ~infix:(Some MuSail.Operator.Infix.Bitvector.subtraction) ~name:(Some MuSail.Operator.Name.bitvector_subtraction)
      | BitvectorAnd                                       -> pp_builtin_notation ~infix:None ~name:(Some MuSail.Operator.Name.bitvector_conjunction)
      | BitvectorOr                                        -> pp_builtin_notation ~infix:None ~name:(Some MuSail.Operator.Name.bitvector_disjunction)
      | BitvectorXor                                       -> pp_builtin_notation ~infix:None ~name:(Some MuSail.Operator.Name.bitvector_xor)
      | ShiftLeft                                          -> pp_builtin_notation ~infix:None ~name:(Some (PP.string "bop.shiftl"))
      | ShiftRight                                         -> pp_builtin_notation ~infix:None ~name:(Some (PP.string "bop.shiftr"))
    end
  in
  GC.pp_annotate [%here] begin
    match expression with
    | Variable identifier -> GC.return @@ PP.annotate [%here] @@ MuSail.Expression.pp_variable @@ Identifier.pp identifier
    | Bool true           -> GC.return @@ MuSail.Expression.pp_true ()
    | Bool false          -> GC.return @@ MuSail.Expression.pp_false ()
    | Int value           -> GC.return @@ MuSail.Expression.pp_integer @@ MuSail.Value.pp_integer value
    | String value        -> GC.return @@ MuSail.Expression.pp_string @@ Coq.pp_string value
    | Unit                -> GC.return @@ MuSail.Expression.pp_unit ()
    (* Sail's bit is bitvector(1) *)
    | Bit value           -> GC.return @@ MuSail.Expression.pp_value ~typ:(PP.string "ty.bvec 1") ~value:(MuSail.Value.pp_bit value)
    | Value { typ; value }             -> pp_with_type typ (ValueDefinitions.pp_value value)
    | TopLevelValue { typ; rocq_name } -> GC.lift ~f:(PP.annotate [%here]) @@ pp_with_type typ (GC.return @@ Identifier.pp rocq_name)
    | Enum { type_identifier; constructor_identifier } -> begin
        let enum_type = Coq.pp_application (PP.string "ty.enum") [ Identifier.pp @@ Identifier.reified_enum_name type_identifier ]
        in
        GC.return @@ PP.annotate [%here] @@ MuSail.Expression.pp_value ~typ:enum_type ~value:(Identifier.pp constructor_identifier)
      end
    | BitvectorLiteral { size; value } -> GC.return @@ MuSail.Expression.pp_bitvector ~size ~value
    | Zeros width -> begin
        GC.return begin
          if
            Configuration.(get bitvectors_zeros_ones_as_literal)
          then
            MuSail.Expression.pp_zero_bitvector_using_literal (Z.to_int width)
          else
            MuSail.Expression.pp_zero_bitvector_using_function (Z.to_int width)
        end
      end
    | Ones width -> begin
        GC.return begin
          if
            Configuration.(get bitvectors_zeros_ones_as_literal)
          then
            MuSail.Expression.pp_ones_bitvector_using_literal (Z.to_int width)
          else
            MuSail.Expression.pp_ones_bitvector_using_function (Z.to_int width)
        end
      end
    (* exp_unop <operator> (<operand>); the operand is printed first *)
    | UnaryOperation { operator; operand } -> begin
        let* pp_operand  = pp_parenthesized operand
        in
        let* pp_operator = pp_unary_operator operator
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_unop") [ pp_operator; pp_operand ]
      end
    | Negation operand -> begin
        let* pp_operand = pp_parenthesized operand
        in
        GC.return @@ PP.annotate [%here] @@ PP.(separate_horizontally ~separator:space [ minus; pp_operand ])
      end
    | Not operand -> begin
        let* pp_operand = pp_parenthesized operand
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_not") [ pp_operand ]
      end
    | BinaryOperation { operator; left; right } -> pp_binary_operation operator left right
    | List elements -> begin
        let* pp_elements = GC.map ~f:pp_exp elements
        in
        let pp_list = Coq.pp_list ~use_notation:Configuration.(get pretty_print_lists) pp_elements
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_list") [ pp_list ]
      end
    | Tuple elements -> begin
        let* pp_elements = GC.map ~f:pp_exp elements
        in
        GC.return @@ Coq.pp_application (PP.string "exp_tuple") [ Coq.pp_list pp_elements ]
      end
    | Record { type_identifier; indices; fields } -> begin
        (* Rs, or (Rs w) for a record family at the width w, which Rocq cannot infer from 8 * w *)
        let* pp_record_type =
          let tag = Identifier.pp @@ Identifier.reified_record_name type_identifier
          in
          match indices with
          | []     -> GC.return tag
          | _ :: _ -> begin
              let* pp_indices = GC.map indices ~f:Numeric.Expression.pp_size_argument
              in
              GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space (tag :: pp_indices)
            end
        in
        let pp_record_fields =
          Coq.pp_list_using_notation @@ List.map fields ~f:(fun field -> PP.annotate [%here] @@ MuSail.Expression.pp_variable (Identifier.pp field))
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_record") [ pp_record_type; pp_record_fields ]
      end
    | Union { tag; constructor_identifier; field } -> begin
        let pp_tag =
          Types.Families.tag_argument tag.parameters (Identifier.pp @@ Identifier.reified_variant_name tag.type_identifier)
        and pp_constructor =
          Identifier.pp @@ Identifier.reified_variant_constructor_name constructor_identifier
        in
        let* pp_field = pp_parenthesized field
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_union") [ pp_tag; pp_constructor; pp_field ]
      end
    (*
       exp_unop (uop.inl (σ2 := <right type>)) (<value>), or exp_unop (uop.inr (σ1 := <left type>)) (<value>):
       exp_inl/exp_inr, with the type of the other side, which Rocq cannot always infer
    *)
    | Injection { side; other_type; value } -> begin
        let* pp_value      = pp_parenthesized value
        in
        let* pp_other_type = Type.pp_ty other_type
        in
        let operator, other_parameter =
          match side with
          | Left  -> ("uop.inl", "σ2")
          | Right -> ("uop.inr", "σ1")
        in
        let pp_operator =
          PP.(surround parens) begin
            Coq.pp_application
              (PP.string operator)
              [ PP.(surround parens) @@ PP.horizontal [ PP.string other_parameter; PP.string " := "; pp_other_type ] ]
          end
        in
        GC.return @@ PP.annotate [%here] @@ Coq.pp_application (PP.string "exp_unop") [ pp_operator; pp_value ]
      end
    (* (sail_cast (fun kid__n => <family>) Heq_kid__n (<operand>)), with (eq_sym Heq_kid__n) backwards *)
    | Cast { steps; backwards; operand } -> begin
        let* pp_operand = pp_parenthesized operand
        in
        GC.fold_left steps ~init:pp_operand ~f:(fun pp_expression (step : MuSailIR.Exp.cast_step) ->
            let* pp_family = Type.pp_ty step.family
            in
            let pp_proof =
              let proof = PP.string @@ "Heq_" ^ Ast.Identifier.to_string step.variable
              in
              if backwards
              then PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ PP.string "eq_sym"; proof ]
              else proof
            in
            GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [
              PP.string "sail_cast";
              PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ PP.string "fun"; Identifier.pp step.variable; PP.string "=>"; pp_family ];
              pp_proof;
              pp_expression;
            ]
          )
      end
    | Hole { message = None }         -> GC.not_yet_implemented [%here]
    | Hole { message = Some message } -> GC.not_yet_implemented ~message [%here]
    | Failure message                 -> GC.fail [%here] message
  end


(* The context of the translation into the muSail IR (see MuSailIR.Translation.context) *)
let translation_context : MuSailIR.Translation.context GC.t =
  let* value_names                  = GC.get_value_names
  and* program                      = GC.get_program
  and* signatures                   = GC.get_signatures
  and* top_level_integers           = GC.get_top_level_integers
  and* top_level_strings            = GC.get_top_level_strings
  and* externs                      = GC.get_externs
  and* bound_type_level_identifiers = GC.get_bound_type_level_identifiers
  and* numeric_abbreviations        = GC.get_numeric_abbreviations
  in
  GC.return MuSailIR.Translation.{
      value_names;
      union_parameters         = union_parameters_of_program program;
      record_parameters        = record_parameters_of_program program;
      result_type_is_ambiguous = result_type_is_ambiguous_of_program program signatures;
      top_level_integers;
      top_level_strings;
      externs;
      named_size_arguments     = named_size_arguments_of_program program signatures;
      bound_type_level_identifiers;
      inline_abbreviations     = if Configuration.(get inline_definitions_in_notations) then Some numeric_abbreviations else None;
    }


(* An expression, translated into the muSail IR (see MuSailIR.Translation) and printed *)
let pp_expression (expression : Ast.Expression.t) : PP.t GC.t =
  let* context = translation_context
  in
  pp_exp @@ MuSailIR.Translation.of_expression ~context expression

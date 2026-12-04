open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(*
   The tag of a union in Unions, as an argument of exp_union and of a union match: Ures_bool,
   or (Ures_bits _) for a width family (see SailToNanosail.UnionInstances), whose width Rocq infers
   from the type of the constructed or matched value.
*)
let pp_union_tag (type_identifier : Ast.Identifier.t) : PP.t GC.t =
  let tag = Identifier.pp @@ Identifier.reified_variant_name type_identifier
  in
  let* definition =
    GC.lookup_definition_opt Ast.Definition.Select.(without_sail_definition @@ type_definition @@ of_variant_named type_identifier)
  in
  match definition with
  | None            -> GC.return tag
  | Some definition -> GC.return @@ Types.Families.tag_argument (Types.Variants.parameter_identifiers definition) tag


(*
   The tag of a record in Records, as an argument of a record match: Rs, or (Rs _) for a record family
   (see Types.Records), whose width Rocq infers from the type of the matched value.
*)
let pp_record_tag (type_identifier : Ast.Identifier.t) : PP.t GC.t =
  let tag = Identifier.pp @@ Identifier.reified_record_name type_identifier
  in
  let* definition =
    GC.lookup_definition_opt Ast.Definition.Select.(without_sail_definition @@ type_definition @@ of_record_named type_identifier)
  in
  match definition with
  | None            -> GC.return tag
  | Some definition -> GC.return @@ Types.Families.tag_argument (Types.Records.parameter_identifiers definition) tag


(*
   Prints an expression of the muSail IR.
*)
let rec pp_exp (expression : MuSailIR.Exp.t) : PP.t GC.t =
  let pp_parenthesized (expression : MuSailIR.Exp.t) : PP.t GC.t =
    GC.lift ~f:PP.(surround parens) @@ pp_exp expression
  in
  (* exp_val <type> <value> *)
  let pp_with_type (typ : Ast.Type.t) (pp_value : PP.t GC.t) : PP.t GC.t =
    let* pp_value_type = Type.pp_type typ
    and* pp_value      = pp_value
    in
    GC.return @@ MuSail.Expression.pp_value ~typ:pp_value_type ~value:pp_value
  in
  let pp_binary_operation
      (operator : MuSailIR.Exp.binary_operator)
      (left     : MuSailIR.Exp.t              )
      (right    : MuSailIR.Exp.t              ) : PP.t GC.t
    =
    let* pp_left  = pp_parenthesized left
    and* pp_right = pp_parenthesized right
    in
    (* exp_binop <operator> (<left>) (<right>) *)
    let pp_function_notation (pp_operator : PP.t) : PP.t GC.t =
      GC.return @@ Coq.pp_application (PP.string "exp_binop") [ pp_operator; pp_left; pp_right ]
    (* ((<left>)) <operator> ((<right>)) *)
    and pp_infix_notation (pp_operator : PP.t) : PP.t GC.t =
      GC.return @@ PP.horizontal [ PP.(surround parens) pp_left; pp_operator; PP.(surround parens) pp_right ]
    in
    GC.pp_annotate [%here] begin
      match operator with
      | Pair                                               -> pp_function_notation @@ PP.string "bop.pair"
      | Cons                                               -> pp_function_notation @@ PP.string "bop.cons"
      | Append                                             -> pp_function_notation @@ PP.string "bop.append"
      | BitvectorAppend { low_width; high_width } -> begin
          pp_function_notation begin
            PP.(surround parens) begin
              Coq.pp_explicit_application
                (PP.string "bop.bvapp")
                [
                  PP.string "_";
                  PP.string @@ Int.to_string low_width;
                  PP.string @@ Int.to_string high_width;
                ]
            end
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
    | BitvectorLiteral bits -> GC.return @@ MuSail.Expression.pp_bitvector ~size:(List.length bits) ~value:(Util.convert_bits_to_z bits)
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
              let* pp_indices = GC.map indices ~f:Numeric.Expression.pp_argument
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
        let* pp_other_type = Type.pp_type other_type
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
    | Hole { message = None }         -> GC.not_yet_implemented [%here]
    | Hole { message = Some message } -> GC.not_yet_implemented ~message [%here]
    | Failure message                 -> GC.fail [%here] message
  end


(* The context of the translation into the muSail IR (see MuSailIR.Translation.context) *)
let translation_context : MuSailIR.Translation.context GC.t =
  let* value_names = GC.get_value_names
  and* program     = GC.get_program
  in
  GC.return MuSailIR.Translation.{ value_names; union_parameters = union_parameters_of_program program }


(* An expression, translated into the muSail IR (see MuSailIR.Translation) and printed *)
let pp_expression (expression : Ast.Expression.t) : PP.t GC.t =
  let* context = translation_context
  in
  pp_exp @@ MuSailIR.Translation.of_expression ~context expression

open Monads.Notations.Star(GenerationContext)

module GC = GenerationContext


let pp_type_abbreviation (type_abbreviation : MuSailIR.TypeDef.Abbreviation.t) : PP.t GC.t =
  GC.generation_block [%here] "Type Abbreviation" begin
    let { identifier; abbreviation } : MuSailIR.TypeDef.Abbreviation.t = type_abbreviation
    in
    match abbreviation with
    | NumericExpression (quantifier, size) -> begin
        let  identifier  = Identifier.pp identifier
        in
        let* body        = Numeric.Expression.pp_size size
        and* parameters  = TypeQuantifier.pp_type_quantifier quantifier
        in
        GC.return @@ Coq.pp_definition ~identifier ~parameters body
      end

    | NumericConstraint (quantifier, numconstraint) -> begin
        let  identifier  = Identifier.pp identifier
        in
        let* body        = Numeric.Constraint.pp numconstraint
        and* parameters  = TypeQuantifier.pp_type_quantifier quantifier
        in
        GC.return @@ Coq.pp_definition ~identifier ~parameters body
      end

    | Alias (quantifier, typ) -> begin
        let* pp_alias =
          let  identifier  = Identifier.pp identifier
          in
          let* body        = Type.pp_value_type typ
          and* parameters  = TypeQuantifier.pp_type_quantifier quantifier
          in
          GC.return @@ Coq.pp_definition ~identifier ~parameters body;
        in
        GC.return pp_alias
      end
  end

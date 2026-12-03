(*
   Numeric expressions are used in types to
   specify constraints on the values a type-level variable can take on.

   For example,

     val concatenate : forall 'n 'm, (bitvector('n), bitvector('m)) -> bitvector('n + 'm)

   Here, 'n + 'm is a numeric expression.
*)
module Expression = Recursive.NumericExpression

(*
   Numeric constraints are used in types to
   specify contraints on the values a type-level variable can take on.

   For example,

     val indexate : forall 'n 'k, 0 <= 'k & 'k < 'n, (bitvector('n), int('k)) -> bit

   Here, 0 <= 'k & 'k < 'n is a numeric constraint.
*)
module Constraint = Recursive.NumericConstraint


(*
   A substitution for substitute_numeric_expression_identifier (of types, expressions, statements)
   that replaces each size variable in values by its value: with [ (kid__n, 8) ], bits('n + 'm) becomes
   bits(8 + 'm). Every other identifier is kept as it is.
*)
let size_variable_substitution (values : (Identifier.t * Z.t) list) (identifier : Identifier.t) : Expression.t option =
  Base.Option.map (Base.List.Assoc.find values ~equal:Identifier.equal identifier) ~f:(fun value -> Expression.Constant value)

(*
   nanosail's kinds, type quantifiers, numeric expressions and constraints, sum sides and comparisons
   as the muSail IR's own (see Ast.Kind, Ast.Numeric, ...). They mean the same; the IR keeps its own copy so
   that the printer does not depend on nanosail. A constraint Rocq cannot express, such as a comparison
   of two types, becomes Unsupported.
*)
open ExtBase


let kind (kind : Nanosail.Ast.Kind.t) : Ast.Kind.t =
  match kind with
  | Type -> Type
  | Int  -> Int
  | Bool -> Bool


let parameter ((identifier, parameter_kind) : Identifier.t * Nanosail.Ast.Kind.t) : Identifier.t * Ast.Kind.t =
  (identifier, kind parameter_kind)


let type_quantifier (type_quantifier : Nanosail.Ast.TypeQuantifier.t) : Ast.TypeQuantifier.t =
  let Nanosail.Ast.TypeQuantifier.TypeQuantifier items = type_quantifier
  in
  TypeQuantifier (List.map ~f:parameter items)


let rec numeric_expression (expression : Nanosail.Ast.Numeric.Expression.t) : Ast.Numeric.Expression.t =
  let binop (operator : Nanosail.Ast.Numeric.Expression.binop) : Ast.Numeric.Expression.binop =
    match operator with
    | Add -> Add
    | Sub -> Sub
    | Mul -> Mul
    | Div -> Div
    | Mod -> Mod
  in
  match expression with
  | Constant value                          -> Constant value
  | BinaryOperation (operator, left, right) -> BinaryOperation (binop operator, numeric_expression left, numeric_expression right)
  | Neg operand                             -> Neg (numeric_expression operand)
  | PowerOf2 operand                        -> PowerOf2 (numeric_expression operand)
  | Id identifier                           -> Id identifier
  | Var identifier                          -> Var identifier


let rec numeric_constraint (numeric_constraint' : Nanosail.Ast.Numeric.Constraint.t) : Ast.Numeric.Constraint.t =
  let expression = numeric_expression
  in
  match numeric_constraint' with
  | Equal (NumericExpression left, NumericExpression right)    -> Equal (expression left, expression right)
  | NotEqual (NumericExpression left, NumericExpression right) -> NotEqual (expression left, expression right)
  | Equal ((Type _ | Bool _ | NumericExpression _), _)         -> Unsupported "an equality of types or booleans"
  | NotEqual ((Type _ | Bool _ | NumericExpression _), _)      -> Unsupported "an inequality of types or booleans"
  | GreaterThanOrEqualTo (left, right)                         -> GreaterThanOrEqualTo (expression left, expression right)
  | GreaterThan (left, right)                                  -> GreaterThan (expression left, expression right)
  | LessThanOrEqualTo (left, right)                            -> LessThanOrEqualTo (expression left, expression right)
  | LessThan (left, right)                                     -> LessThan (expression left, expression right)
  | Set (identifier, values)                                   -> Set (identifier, values)
  | Or (left, right)                                           -> Or (numeric_constraint left, numeric_constraint right)
  | And (left, right)                                          -> And (numeric_constraint left, numeric_constraint right)
  | App (identifier, _)                                        -> Unsupported (Printf.sprintf "an application of %s" (Identifier.to_string identifier))
  | Var identifier                                             -> Var identifier
  | True                                                       -> True
  | False                                                      -> False


let sum_side (side : Nanosail.Ast.SumSide.t) : Ast.SumSide.t =
  match side with
  | Left  -> Left
  | Right -> Right


let comparison (comparison : Nanosail.Ast.BinaryOperator.Comparison.t) : Ast.Comparison.t =
  match comparison with
  | LessThanOrEqualTo    -> LessThanOrEqualTo
  | LessThan             -> LessThan
  | GreaterThanOrEqualTo -> GreaterThanOrEqualTo
  | GreaterThan          -> GreaterThan


let signedness (signedness : Nanosail.Ast.BinaryOperator.Signedness.t) : Ast.Signedness.t =
  match signedness with
  | Signed   -> Signed
  | Unsigned -> Unsigned


(* The signature as Rocq gets it: its parameters and hypotheses (which parameters Rocq infers is the translation's concern) *)
let signature (signature : Nanosail.Ast.TypeLevelParameters.signature) : Ast.Fun.signature =
  {
    parameters = List.map ~f:parameter signature.parameters;
    hypotheses = List.map ~f:numeric_constraint signature.hypotheses;
  }

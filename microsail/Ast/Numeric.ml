(*
   Numeric expressions and constraints as muSail gets them: the sizes inside types (bits(8 * 'n)), the
   numeric type abbreviations (type xlen : Int = 32) and the hypotheses of signatures ('n > 0).
   NanosailToMicrosail converts nanosail's into these.
*)
open ExtBase


module Expression = struct
  type t =
    | Constant        of Z.t
    | BinaryOperation of binop * t * t
    | Neg             of t
    | PowerOf2        of t
    | Id              of Identifier.t   (* a constant, such as a numeric type abbreviation *)
    | Var             of Identifier.t   (* a size variable *)

  and binop =
    | Add
    | Sub
    | Mul
    | Div
    | Mod

  let equal_binop (operator : binop) (operator' : binop) : bool =
    match operator, operator' with
    | Add, Add -> true
    | Sub, Sub -> true
    | Mul, Mul -> true
    | Div, Div -> true
    | Mod, Mod -> true
    | Add, (Sub | Mul | Div | Mod)
    | Sub, (Add | Mul | Div | Mod)
    | Mul, (Add | Sub | Div | Mod)
    | Div, (Add | Sub | Mul | Mod)
    | Mod, (Add | Sub | Mul | Div) -> false

  let rec equal (expression : t) (expression' : t) : bool =
    match expression, expression' with
    | Constant value, Constant value'                             -> Z.equal value value'
    | BinaryOperation (operator, left, right), BinaryOperation (operator', left', right') -> begin
        equal_binop operator operator' && equal left left' && equal right right'
      end
    | Neg operand, Neg operand'                                   -> equal operand operand'
    | PowerOf2 operand, PowerOf2 operand'                         -> equal operand operand'
    | Id identifier, Id identifier'                               -> Identifier.equal identifier identifier'
    | Var identifier, Var identifier'                             -> Identifier.equal identifier identifier'
    | Constant _, _        -> false
    | BinaryOperation _, _ -> false
    | Neg _, _             -> false
    | PowerOf2 _, _        -> false
    | Id _, _              -> false
    | Var _, _             -> false

  let rec to_string (expression : t) : string =
    let binop_to_string (operator : binop) : string =
      match operator with
      | Add -> "+"
      | Sub -> "-"
      | Mul -> "*"
      | Div -> "/"
      | Mod -> "%"
    in
    match expression with
    | Constant value                        -> Z.to_string value
    | BinaryOperation (operator, left, right) -> Printf.sprintf "(%s %s %s)" (to_string left) (binop_to_string operator) (to_string right)
    | Neg operand                           -> Printf.sprintf "-%s" (to_string operand)
    | PowerOf2 operand                      -> Printf.sprintf "2^(%s)" (to_string operand)
    | Id identifier                         -> Identifier.to_string identifier
    | Var identifier                        -> Identifier.to_string identifier
end


module Constraint = struct
  type t =
    | Equal                of Expression.t * Expression.t
    | NotEqual             of Expression.t * Expression.t
    | GreaterThanOrEqualTo of Expression.t * Expression.t
    | GreaterThan          of Expression.t * Expression.t
    | LessThanOrEqualTo    of Expression.t * Expression.t
    | LessThan             of Expression.t * Expression.t
    | Set                  of Identifier.t * Z.t list       (* 'n in {8, 16} *)
    | Or                   of t * t
    | And                  of t * t
    | Var                  of Identifier.t                  (* a boolean type variable *)
    | True
    | False
    | Unsupported          of string                        (* one Rocq cannot express, described: a comparison of types, an application of a constraint *)

  let rec equal (numeric_constraint : t) (numeric_constraint' : t) : bool =
    let equal_pair ((left, right) : Expression.t * Expression.t) ((left', right') : Expression.t * Expression.t) : bool =
      Expression.equal left left' && Expression.equal right right'
    in
    match numeric_constraint, numeric_constraint' with
    | Equal (left, right), Equal (left', right')                               -> equal_pair (left, right) (left', right')
    | NotEqual (left, right), NotEqual (left', right')                         -> equal_pair (left, right) (left', right')
    | GreaterThanOrEqualTo (left, right), GreaterThanOrEqualTo (left', right') -> equal_pair (left, right) (left', right')
    | GreaterThan (left, right), GreaterThan (left', right')                   -> equal_pair (left, right) (left', right')
    | LessThanOrEqualTo (left, right), LessThanOrEqualTo (left', right')       -> equal_pair (left, right) (left', right')
    | LessThan (left, right), LessThan (left', right')                         -> equal_pair (left, right) (left', right')
    | Set (identifier, values), Set (identifier', values')                     -> Identifier.equal identifier identifier' && List.equal Z.equal values values'
    | Or (left, right), Or (left', right')                                     -> equal left left' && equal right right'
    | And (left, right), And (left', right')                                   -> equal left left' && equal right right'
    | Var identifier, Var identifier'                                          -> Identifier.equal identifier identifier'
    | True, True                                                               -> true
    | False, False                                                             -> true
    | Unsupported description, Unsupported description'                        -> String.equal description description'
    | Equal _, _                -> false
    | NotEqual _, _             -> false
    | GreaterThanOrEqualTo _, _ -> false
    | GreaterThan _, _          -> false
    | LessThanOrEqualTo _, _    -> false
    | LessThan _, _             -> false
    | Set _, _                  -> false
    | Or _, _                   -> false
    | And _, _                  -> false
    | Var _, _                  -> false
    | True, _                   -> false
    | False, _                  -> false
    | Unsupported _, _          -> false

  let rec to_string (numeric_constraint : t) : string =
    let binary (left : Expression.t) (operator : string) (right : Expression.t) : string =
      Printf.sprintf "(%s %s %s)" (Expression.to_string left) operator (Expression.to_string right)
    in
    match numeric_constraint with
    | Equal (left, right)                -> binary left "==" right
    | NotEqual (left, right)             -> binary left "!=" right
    | GreaterThanOrEqualTo (left, right) -> binary left ">=" right
    | GreaterThan (left, right)          -> binary left ">"  right
    | LessThanOrEqualTo (left, right)    -> binary left "<=" right
    | LessThan (left, right)             -> binary left "<"  right
    | Set (identifier, values)           -> Printf.sprintf "(%s in {%s})" (Identifier.to_string identifier) (String.concat ~sep:", " @@ List.map ~f:Z.to_string values)
    | Or (left, right)                   -> Printf.sprintf "(%s || %s)" (to_string left) (to_string right)
    | And (left, right)                  -> Printf.sprintf "(%s && %s)" (to_string left) (to_string right)
    | Var identifier                     -> Identifier.to_string identifier
    | True                               -> "NC_true"
    | False                              -> "NC_false"
    | Unsupported description            -> Printf.sprintf "?(%s)" description
end

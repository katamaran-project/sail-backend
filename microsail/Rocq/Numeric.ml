open ExtBase
open Monads.Notations.Star(GenerationContext)


module GC = GenerationContext


module rec Expression : sig
  val to_pp            : level:int -> Nanosail.Ast.Numeric.Expression.t -> PP.t
  val pp_size          : Ast.Ty.size -> PP.t GC.t
  val pp_size_argument : Ast.Ty.size -> PP.t GC.t
end = struct
  (*
     Precedence levels: 0 for + and -, 1 for *, / and mod, 2 for negation, 3 for 2^.
     An expression printed at level n is parenthesised if its operator has a lower level.
  *)
  let top_level      : int = 0
  let argument_level : int = 4

  (* Prints the expression as it is, at the given level: 8 * (n / 8) at level 0, (8 * n) at level 4 *)
  let to_pp ~(level : int) (numeric_expression : Nanosail.Ast.Numeric.Expression.t) : PP.t =
    let rec pp level (numexp : Nanosail.Ast.Numeric.Expression.t) : PP.t =
      let parens_if lvl doc =
        if level <= lvl
        then doc
        else PP.(surround parens) doc
      in
      match numexp with
      | Constant z -> begin
          if Z.lt z Z.zero
          then parens_if 2 @@ PP.string (Z.to_string z)
          else PP.string (Z.to_string z)
        end
      | BinaryOperation (op, x, y) -> begin
          match op with
          | Add    -> parens_if 0 @@ PP.binary_operation Coq.Operator.addition       [pp 0 x; pp 0 y]
          | Sub    -> parens_if 0 @@ PP.binary_operation Coq.Operator.subtraction    [pp 0 x; pp 1 y]
          (*
             A right operand at the same level is parenthesised: 8 * (n / 8) is not (8 * n) / 8.
             Only a product to the right of a product needs none (multiplication is associative).
          *)
          | Mul    -> begin
              let right_level =
                match y with
                | BinaryOperation (Mul, _, _)                   -> 1
                | BinaryOperation ((Add | Sub | Div | Mod), _, _) -> 2
                | Constant _ | Neg _ | PowerOf2 _ | Id _ | Var _ -> 2
              in
              parens_if 1 @@ PP.binary_operation Coq.Operator.multiplication [pp 1 x; pp right_level y]
            end
          | Div    -> parens_if 1 @@ PP.binary_operation Coq.Operator.division       [pp 1 x; pp 2 y]
          | Mod    -> parens_if 1 @@ PP.binary_operation Coq.Operator.modulo         [pp 1 x; pp 2 y]
        end
      | Neg x      -> parens_if 2 @@ PP.(horizontal [ minus; pp 3 x])
      | PowerOf2 x -> parens_if 3 @@ PP.(horizontal [ PP.string "2^"; pp 4 x]) (* todo this notation probably needs fixing *)
      | Id id      -> Identifier.pp id
      | Var id     -> Identifier.pp id
    in
    pp level numeric_expression

  (* Prints a size as the translation decided it (see Ast.Ty.size), at the given level *)
  let pp_size_at_level
      (initial_level : int             )
      (size          : Ast.Ty.size) : PP.t GC.t
    =
    match size with
    | Size numeric_expression -> GC.return @@ PP.annotate [%here] @@ to_pp ~level:initial_level numeric_expression
    | Hole { message }        -> GC.not_yet_implemented ~message [%here]
    | Failure message         -> GC.fail [%here] message

  let pp_size (size : Ast.Ty.size) : PP.t GC.t =
    pp_size_at_level top_level size

  (* Prints the size as the argument of a Rocq application, e.g., the width in bv (8 * 8): parenthesised unless it is atomic *)
  let pp_size_argument (size : Ast.Ty.size) : PP.t GC.t =
    pp_size_at_level argument_level size
end

and Constraint : sig
  val pp : Nanosail.Ast.Numeric.Constraint.t -> PP.t GC.t
end = struct
 let pp (numeric_constraint : Nanosail.Ast.Numeric.Constraint.t) =
   match numeric_constraint with
   | True                          -> GC.return @@ PP.annotate [%here] @@ PP.string "true"
   | False                         -> GC.return @@ PP.annotate [%here] @@ PP.string "false"
   | Equal (_x, _y)                -> GC.not_yet_implemented [%here]
   | NotEqual (_x, _y)             -> GC.not_yet_implemented [%here]
   | GreaterThanOrEqualTo (_x, _y) -> GC.not_yet_implemented [%here]
   | GreaterThan (_x, _y)          -> GC.not_yet_implemented [%here]
   | LessThanOrEqualTo (_x, _y)    -> GC.not_yet_implemented [%here]
   | LessThan (_x, _y)             -> GC.not_yet_implemented [%here]
   | Set (_x, _y)                  -> GC.not_yet_implemented [%here]
   | Or (_x, _y)                   -> GC.not_yet_implemented [%here]
   | And (_x, _y)                  -> GC.not_yet_implemented [%here]
   | App (_x, _y)                  -> GC.not_yet_implemented [%here]
   | Var _                         -> GC.not_yet_implemented [%here]
end

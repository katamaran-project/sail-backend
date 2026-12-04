(*
   The size variables a call passes by name, with their sizes.
   This module decides them; Translation decides their sizes (see Ast.Stm.named_size_argument)
   and Rocq.FunctionCalls.pp_callee prints them.

   A size variable that is a parameter of the callee only because its constraints relate it to the types
   (see TypeLevelParameters.of_signature) cannot be inferred by Rocq; it is passed by name, from the
   argument whose Sail type is int('n):

     (store_bytes (kid__n := 4))

   A size variable that only the callee's result type mentions is passed by name too, at a constant size:
   Rocq would infer it from the type the context expects, but not every context fixes one. With

     val read : forall 'n 'p, 'n in {1, 2, 4} & 'p == 8 * 'n. int('n) -> option(bits('p))

   the result of read(2) may be matched (stm_match_sum) and its value passed to a function that is
   polymorphic in the width of its argument, neither of which fixes 'p. The call becomes

     (read (kid__p := 16) (kid__n := 2))

   with the size of 'p computed from the equation 'p == 8 * 'n.

   A size variable whose size is not known this way (or mentions a size variable that is not
   in scope) is left to Rocq, which reports it.
*)
open ExtBase

module Definition          = Nanosail.Ast.Definition
module Expression          = Nanosail.Ast.Expression
module Numeric             = Nanosail.Ast.Numeric
module Type                = Nanosail.Ast.Type
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters


(*
   One size variable passed by name: (kid__n := 2) is { parameter = kid__n; size = 2; divided_by = None }.
   A size derived from an equation 'p == c * 'n is the size of 'p divided by c, (kid__n := (kid__p / 8)):
   the division is kept apart from the size, since the printer prints a division of a size variable as a hole.
*)
type t =
  {
    parameter  : Identifier.t;
    size       : Numeric.Expression.t;
    divided_by : Z.t option;
  }


let equal (x : t) (y : t) : bool =
  Identifier.equal x.parameter y.parameter
  && Numeric.Expression.equal x.size y.size
  && Option.equal Z.equal x.divided_by y.divided_by


let to_string (named_size_argument : t) : string =
  let size = Numeric.Expression.to_string named_size_argument.size
  in
  let size =
    match named_size_argument.divided_by with
    | None         -> size
    | Some divisor -> Printf.sprintf "(%s / %s)" size (Z.to_string divisor)
  in
  Printf.sprintf "(%s := %s)" (Identifier.to_string named_size_argument.parameter) size


(*
   How a parameter type shows a size variable to the caller: int('n), bits('n), or a family F('n)
   (see TypeFamily), whose argument then shows the size 'n.
*)
type shown_as =
  | Integer
  | Width
  | Index


let size_variable_shown_by (parameter_type : Type.t) : (Identifier.t * shown_as) option =
  match Type.strip_aliases parameter_type with
  | Int (Some (Var identifier))                                -> Some (identifier, Integer)
  | Bitvector (Var identifier)                                 -> Some (identifier, Width)
  | Application (_, [ NumericExpression (Var identifier) ])    -> Some (identifier, Index)
  | Int (Some (Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _))
  | Bitvector (Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _)
  | Int None | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _) | Variant _ | Record _
  | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> None


(* The value of an integer literal argument: 2 in read(2) *)
let integer_literal (argument : Expression.t) : Z.t option =
  match argument with
  | Value (Int value) -> Some value
  | Value (Unit | Bool _ | String _ | Prod (_, _) | Bit _ | Bitvector _ | Record _ | Enum _ | Union _ | Sum _)
  | Variable (_, _) | TopLevelValue (_, _) | List _ | UnaryOperation (_, _) | BinaryOperation (_, _, _)
  | Record _ | Enum _ | Variant _ | Tuple _ | Bitvector _ | Injection _ -> None


(* The size an argument type shows for a size variable shown as shown_as: 32 for bits(32) and Width *)
let size_shown_by_type (shown_as : shown_as) (argument_type : Type.t) : Numeric.Expression.t option =
  match shown_as, argument_type with
  | Integer, Int (Some size)                             -> Some size
  | Width  , Bitvector size                              -> Some size
  | Index  , Application (_, [ NumericExpression size ]) -> Some size
  | (Integer | Width | Index),
    (Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Variant _ | Record _
    | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _) -> None


(* The size the argument shows for a size variable shown as shown_as: an integer literal, or from the argument's type *)
let shown_size (shown_as : shown_as) (argument : Expression.t) : Numeric.Expression.t option =
  match shown_as, integer_literal argument with
  | Integer, Some value                          -> Some (Numeric.Expression.Constant value)
  | Integer, None | (Width | Index), (Some _ | None) -> begin
      let argument_type : Type.t option =
        try Some (Type.strip_aliases (Expression.infer_type argument))
        with Expression.UnimplementedTypeInference -> None
      in
      Option.map ~f:Numeric.Expression.simplify @@ Option.bind argument_type ~f:(size_shown_by_type shown_as)
    end


(*
   The sizes of the callee's size variables that its parameter types show, from the arguments:
   'n is 2 for read(2), and 32 for a call of f : bits('n) -> unit whose argument has type bits(32).
*)
let shown_sizes
    (function_definition : Definition.Function.t)
    (arguments           : Expression.t list    ) : (Identifier.t * Numeric.Expression.t) list
  =
  match List.zip function_definition.function_type.parameters arguments with
  | Unequal_lengths -> []
  | Ok pairs        -> begin
      List.filter_map pairs ~f:(fun ((_, parameter_type), argument) ->
          Option.bind (size_variable_shown_by parameter_type) ~f:(fun (identifier, shown_as) ->
              Option.map (shown_size shown_as argument) ~f:(fun size -> (identifier, size))
            )
        )
    end


(* c and 'n of the product c * 'n or 'n * c, with c positive *)
let positive_multiple (expression : Numeric.Expression.t) : (Z.t * Identifier.t) option =
  match expression with
  | BinaryOperation (Mul, Constant factor, Var identifier)
  | BinaryOperation (Mul, Var identifier, Constant factor) when Z.gt factor Z.zero -> Some (factor, identifier)
  | Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _ | Var _      -> None


(*
   X if the size is c * X or X * c (factor is c): 'p shown as 8 * X gives 'n == X for 'p == 8 * 'n.
   A product whose left operand is a constant is only tried as c * X.
*)
let quotient (factor : Z.t) (size : Numeric.Expression.t) : Numeric.Expression.t option =
  match size with
  | BinaryOperation (Mul, Constant factor', quotient) -> if Z.equal factor factor' then Some quotient else None
  | BinaryOperation (Mul, quotient, Constant factor') -> if Z.equal factor factor' then Some quotient else None
  | Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _ | Var _ -> None


(* The equations left == right of the numeric expressions among the hypotheses *)
let equations (hypotheses : Numeric.Constraint.t list) : (Numeric.Expression.t * Numeric.Expression.t) list =
  List.filter_map hypotheses ~f:(fun hypothesis ->
      match hypothesis with
      | Equal (NumericExpression left, NumericExpression right) -> Some (left, right)
      | Equal ((Type _ | Bool _ | NumericExpression _), _)
      | True | False | NotEqual (_, _) | GreaterThanOrEqualTo (_, _) | GreaterThan (_, _) | LessThanOrEqualTo (_, _)
      | LessThan (_, _) | Set (_, _) | Or (_, _) | And (_, _) | App (_, _) | Var _ -> None
    )


(* The first result of f on an equation left == right, trying it as right == left too *)
let find_in_equation
    (equations : (Numeric.Expression.t * Numeric.Expression.t) list                     )
    ~(f        : Numeric.Expression.t -> Numeric.Expression.t -> 'a option              ) : 'a option
  =
  List.find_map equations ~f:(fun (left, right) ->
      match f left right with
      | Some result -> Some result
      | None        -> f right left
    )


(*
   The size of a size variable passed by name, with the divisor it is printed with:
   shown by an argument; derived from an equation 'p == c * 'n and a shown 'p, as p / c
   (or as X if 'p is shown as c * X); or computed from an equation 'n == e whose size
   variables are all shown, as e with their sizes.
*)
let size_of
    ~(shown     : (Identifier.t * Numeric.Expression.t) list               )
    ~(equations : (Numeric.Expression.t * Numeric.Expression.t) list       )
    (identifier : Identifier.t                                             ) : (Numeric.Expression.t * Z.t option) option
  =
  let shown_size (identifier : Identifier.t) : Numeric.Expression.t option =
    List.Assoc.find shown ~equal:Identifier.equal identifier
  in
  let derive (product_side : Numeric.Expression.t) (other_side : Numeric.Expression.t) : (Numeric.Expression.t * Z.t option) option =
    match positive_multiple product_side, other_side with
    | Some (factor, identifier'), Var multiple when Identifier.equal identifier identifier' -> begin
        match shown_size multiple with
        | Some size -> begin
            match quotient factor size with
            | Some quotient -> Some (quotient, None)
            | None          -> Some (size, Some factor)
          end
        | None -> None
      end
    | Some _, (Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _ | Var _)
    | None  , (Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _ | Var _) -> None
  in
  let compute (variable_side : Numeric.Expression.t) (expression_side : Numeric.Expression.t) : Numeric.Expression.t option =
    match variable_side with
    | Var identifier' when Identifier.equal identifier identifier' -> begin
        let sizes = List.map (TypeLevelParameters.numeric_variables expression_side) ~f:(fun variable -> (variable, shown_size variable))
        in
        if
          List.for_all sizes ~f:(fun (_, size) -> Option.is_some size)
        then
          Some (Numeric.Expression.simplify @@ Numeric.Expression.substitute (fun variable ->
              match List.Assoc.find sizes ~equal:Identifier.equal variable with
              | Some (Some size)  -> Some size
              | Some None | None  -> None
            ) expression_side)
        else
          None
      end
    | Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Var _ | Id _ -> None
  in
  match shown_size identifier with
  | Some size -> Some (size, None)
  | None      -> begin
      (* derive takes the product side first, so an equation is tried as right == left first *)
      match find_in_equation (List.map equations ~f:(fun (left, right) -> (right, left))) ~f:derive with
      | Some derived -> Some derived
      | None         -> Option.map (find_in_equation equations ~f:compute) ~f:(fun size -> (size, None))
    end


(*
   The size variables of a call of function_definition (whose signature is signature) to the arguments that
   it passes by name, in the order of the signature. bound holds the size variables in scope at the call
   (None: none); a size over other size variables is left to Rocq.

   A size variable that only the result type mentions is passed only at a constant size.
   Rocq checks the size against the type the context expects, and a size over the caller's
   own size variables need not be the same term. In

     val read_bytes : forall 'n 'p, 'n in {1, 2, 4} & 'p == 8 * 'n. int('n) -> option(bits('p))
     function read_bytes(width) = read(width)

   the context expects ty.bvec kid__p, the caller's result type, while read's size would be
   (kid__p := 8 * kid__n): equal only by the caller's hypothesis, not by computation.
   Rocq infers such a size from the context.
*)
let of_call
    (function_definition : Definition.Function.t          )
    (signature           : TypeLevelParameters.signature  )
    (arguments           : Expression.t list              )
    ~(bound              : Identifier.Set.t option        ) : t list
  =
  let shown       = shown_sizes function_definition arguments
  and equations   = equations signature.hypotheses
  and result_only = TypeLevelParameters.result_only_parameters function_definition signature
  in
  let in_scope (size : Numeric.Expression.t) : bool =
    List.for_all (TypeLevelParameters.numeric_variables size) ~f:(fun identifier ->
        match bound with
        | Some bound -> Identifier.Set.mem bound identifier
        | None       -> false
      )
  and is_constant (size : Numeric.Expression.t) : bool =
    List.is_empty (TypeLevelParameters.numeric_variables size)
  and is_result_only (identifier : Identifier.t) : bool =
    List.exists result_only ~f:(fun (identifier', _) -> Identifier.equal identifier identifier')
  in
  List.filter_map (TypeLevelParameters.uninferable_parameters function_definition signature) ~f:(fun (identifier, _) ->
      match size_of ~shown ~equations identifier with
      | Some (size, divided_by) when in_scope size && (is_constant size || not (is_result_only identifier)) ->
        Some { parameter = identifier; size; divided_by }
      | Some _ | None -> None
    )

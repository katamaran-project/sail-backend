(*
   muSail expressions (Katamaran's Exp), as the translation decides them. NanosailToMicrosail.Expressions.pp_exp
   prints them.

     x + 1          becomes   BinaryOperation { operator = Plus; left = Variable x; right = Int 1 }
                    printed   ((exp_var "x")) + ((exp_int 1%Z))

   Types are muSail's (see Ty); values inside an expression are still nanosail's (Ast.Value.t).
*)
open ExtBase

module BinaryOperator = Ast.BinaryOperator
module Identifier     = Ast.Identifier
module Numeric        = Ast.Numeric
module SumSide        = Ast.SumSide


(*
   The width of a bitvector that an operator takes explicitly: 4, a size such as 'n (kid__n), decided as
   a size inside a type (see Ty.size), or not known, which is a hole with the message.
*)
type width =
  | Constant of Z.t
  | Size     of Ty.size
  | Unknown  of { message : string }

let equal_width (width : width) (width' : width) : bool =
  match width, width' with
  | Constant width, Constant width' -> Z.equal width width'
  | Size size     , Size size'      -> Ty.equal_size size size'
  | Unknown { message }, Unknown { message = message' } -> String.equal message message'
  | Constant _, _ -> false
  | Size _    , _ -> false
  | Unknown _ , _ -> false

let width_to_string (width : width) : string =
  match width with
  | Constant width      -> Z.to_string width
  | Size size           -> Ty.size_to_string size
  | Unknown { message } -> Printf.sprintf "?(%s)" message


(* muSail's unary operators (uop) *)
type unary_operator =
  | Not                                                      (* uop.not, of a bool *)
  | BitvectorNot                                             (* uop.bvnot *)
  | Signed                                                   (* uop.signed: the bitvector as a signed integer *)
  | Unsigned                                                 (* uop.unsigned *)
  | Extend         of { signed : bool; width : width }       (* uop.sext or uop.zext, to the width *)
  | Truncate       of Z.t                                    (* uop.truncate 8: the 8 least significant bits *)
  | VectorSubrange of { low : Z.t; length : Z.t }            (* uop.vector_subrange low length *)
  (* uop.get_slice_int: an integer as a bitvector of the width, modulo 2^width; None if Rocq infers the width *)
  | GetSliceInt    of width option

let equal_unary_operator (operator : unary_operator) (operator' : unary_operator) : bool =
  match operator, operator' with
  | Not, Not                   -> true
  | BitvectorNot, BitvectorNot -> true
  | Signed, Signed             -> true
  | Unsigned, Unsigned         -> true
  | Extend { signed; width }, Extend { signed = signed'; width = width' } -> Bool.equal signed signed' && equal_width width width'
  | Truncate width, Truncate width' -> Z.equal width width'
  | VectorSubrange { low; length }, VectorSubrange { low = low'; length = length' } -> Z.equal low low' && Z.equal length length'
  | GetSliceInt width, GetSliceInt width' -> Option.equal equal_width width width'
  | Not, _            -> false
  | BitvectorNot, _   -> false
  | Signed, _         -> false
  | Unsigned, _       -> false
  | Extend _, _       -> false
  | Truncate _, _     -> false
  | VectorSubrange _, _ -> false
  | GetSliceInt _, _  -> false

let unary_operator_to_string (operator : unary_operator) : string =
  match operator with
  | Not                          -> "not"
  | BitvectorNot                 -> "bvnot"
  | Signed                       -> "signed"
  | Unsigned                     -> "unsigned"
  | Extend { signed; width }     -> Printf.sprintf "%s %s" (if signed then "sext" else "zext") (width_to_string width)
  | Truncate width               -> Printf.sprintf "truncate %s" (Z.to_string width)
  | VectorSubrange { low; length } -> Printf.sprintf "vector_subrange %s %s" (Z.to_string low) (Z.to_string length)
  | GetSliceInt None             -> "get_slice_int"
  | GetSliceInt (Some width)     -> Printf.sprintf "get_slice_int %s" (width_to_string width)


(* muSail's binary operators on expressions *)
type binary_operator =
  | Plus
  | Minus
  | Times
  | And
  | Or
  | EqualTo
  | NotEqualTo
  | Comparison          of BinaryOperator.Comparison.t                               (* on integers *)
  | BitvectorComparison of BinaryOperator.Signedness.t * BinaryOperator.Comparison.t
  | Pair                                                                             (* bop.pair *)
  | Cons                                                                             (* bop.cons *)
  | Append                                                                           (* bop.append, of lists *)
  (*
     bop.bvapp, whose left operand holds the least significant bits: Sail's x @ y with x : bits(2) and
     y : bits(1) is BitvectorAppend { low_width = 1; high_width = 2 } applied to y and x.
  *)
  | BitvectorAppend     of { low_width : width; high_width : width }
  (* the operators of Sail's builtins (see Ast.BuiltinCalls), which are printed in their own notations *)
  | BitEquality                                                                      (* of two bits *)
  | BitvectorEquality                                                                (* of two bitvectors *)
  | Equality                                                                         (* bop.relop bop.eq, of any two values of the same type *)
  | Inequality                                                                       (* bop.relop bop.neq *)
  | BitvectorAddition                                                                (* bop.bvadd *)
  | BitvectorSubtraction                                                             (* bop.bvsub *)
  | BitvectorAnd                                                                     (* bop.bvand *)
  | BitvectorOr                                                                      (* bop.bvor *)
  | BitvectorXor                                                                     (* bop.bvxor *)
  | ShiftLeft                                                                        (* bop.shiftl: a bitvector shifted by a bitvector *)
  | ShiftRight                                                                       (* bop.shiftr *)
  (* bop.update_vector_subrange low length: the left operand with the length bits from low replaced by the right one *)
  | UpdateVectorSubrange of { low : Z.t; length : width }

let equal_binary_operator (operator : binary_operator) (operator' : binary_operator) : bool =
  match operator, operator' with
  | Plus, Plus             -> true
  | Minus, Minus           -> true
  | Times, Times           -> true
  | And, And               -> true
  | Or, Or                 -> true
  | EqualTo, EqualTo       -> true
  | NotEqualTo, NotEqualTo -> true
  | Comparison comparison, Comparison comparison' -> BinaryOperator.Comparison.equal comparison comparison'
  | BitvectorComparison (signedness, comparison), BitvectorComparison (signedness', comparison') -> begin
      BinaryOperator.Signedness.equal signedness signedness' && BinaryOperator.Comparison.equal comparison comparison'
    end
  | Pair, Pair             -> true
  | Cons, Cons             -> true
  | Append, Append         -> true
  | BitvectorAppend { low_width; high_width }, BitvectorAppend { low_width = low_width'; high_width = high_width' } -> begin
      equal_width low_width low_width' && equal_width high_width high_width'
    end
  | BitEquality, BitEquality                   -> true
  | BitvectorEquality, BitvectorEquality       -> true
  | Equality, Equality                         -> true
  | Inequality, Inequality                     -> true
  | BitvectorAddition, BitvectorAddition       -> true
  | BitvectorSubtraction, BitvectorSubtraction -> true
  | BitvectorAnd, BitvectorAnd                 -> true
  | BitvectorOr, BitvectorOr                   -> true
  | BitvectorXor, BitvectorXor                 -> true
  | ShiftLeft, ShiftLeft                       -> true
  | ShiftRight, ShiftRight                     -> true
  | UpdateVectorSubrange { low; length }, UpdateVectorSubrange { low = low'; length = length' } -> Z.equal low low' && equal_width length length'
  | Plus, _                -> false
  | Minus, _               -> false
  | Times, _               -> false
  | And, _                 -> false
  | Or, _                  -> false
  | EqualTo, _             -> false
  | NotEqualTo, _          -> false
  | Comparison _, _        -> false
  | BitvectorComparison _, _ -> false
  | Pair, _                -> false
  | Cons, _                -> false
  | Append, _              -> false
  | BitvectorAppend _, _   -> false
  | BitEquality, _         -> false
  | BitvectorEquality, _   -> false
  | Equality, _            -> false
  | Inequality, _          -> false
  | BitvectorAddition, _   -> false
  | BitvectorSubtraction, _ -> false
  | BitvectorAnd, _        -> false
  | BitvectorOr, _         -> false
  | BitvectorXor, _        -> false
  | ShiftLeft, _           -> false
  | ShiftRight, _          -> false
  | UpdateVectorSubrange _, _ -> false

let binary_operator_to_string (operator : binary_operator) : string =
  let comparison_to_string (comparison : BinaryOperator.Comparison.t) : string =
    match comparison with
    | LessThanOrEqualTo    -> "<="
    | LessThan             -> "<"
    | GreaterThanOrEqualTo -> ">="
    | GreaterThan          -> ">"
  in
  match operator with
  | Plus                                    -> "+"
  | Minus                                   -> "-"
  | Times                                   -> "*"
  | And                                     -> "&&"
  | Or                                      -> "||"
  | EqualTo                                 -> "=="
  | NotEqualTo                              -> "!="
  | Comparison comparison                   -> comparison_to_string comparison
  | BitvectorComparison (Signed, comparison)   -> "signed " ^ comparison_to_string comparison
  | BitvectorComparison (Unsigned, comparison) -> "unsigned " ^ comparison_to_string comparison
  | Pair                                    -> "pair"
  | Cons                                    -> "cons"
  | Append                                  -> "append"
  | BitvectorAppend { low_width; high_width } -> Printf.sprintf "bvapp %s %s" (width_to_string low_width) (width_to_string high_width)
  | BitEquality                             -> "eq_bit"
  | BitvectorEquality                       -> "eq_bits"
  | Equality                                -> "eq"
  | Inequality                              -> "neq"
  | BitvectorAddition                       -> "bvadd"
  | BitvectorSubtraction                    -> "bvsub"
  | BitvectorAnd                            -> "bvand"
  | BitvectorOr                             -> "bvor"
  | BitvectorXor                            -> "bvxor"
  | ShiftLeft                               -> "shiftl"
  | ShiftRight                              -> "shiftr"
  | UpdateVectorSubrange { low; length }    -> Printf.sprintf "update_vector_subrange %s %s" (Z.to_string low) (width_to_string length)


(*
   The tag of a union or record type, as in exp_union or a match: its parameters are those of a family
   (see Ast.TypeFamily), whose size Rocq infers from the type of the constructed or matched value; [] for
   any other type.
*)
type tag = {
  type_identifier : Identifier.t     ;
  parameters      : Identifier.t list;
}

let equal_tag (tag : tag) (tag' : tag) : bool =
  Identifier.equal tag.type_identifier tag'.type_identifier && List.equal Identifier.equal tag.parameters tag'.parameters


(*
   One step of a cast along a decided equality kid__n = 8 (see Ast.Specialization): the type as a function
   of the variable, (fun kid__n => ty.bvec kid__n), and the proof Heq_kid__n that the branch's match on
   PeanoNat.Nat.eq_dec named after the variable.
*)
type cast_step = {
  variable : Identifier.t;
  family   : Ty.t        ;
}

let equal_cast_step (step : cast_step) (step' : cast_step) : bool =
  Identifier.equal step.variable step'.variable && Ty.equal step.family step'.family


type t =
  | Variable         of Identifier.t                                 (* exp_var "x" *)
  | Bool             of bool                                         (* exp_true, exp_false *)
  | Int              of Z.t                                          (* exp_int 4%Z *)
  | String           of string                                       (* exp_string "..." *)
  | Unit                                                             (* exp_val ty.unit tt *)
  | Bit              of bool                                         (* exp_val (ty.bvec 1) [bv 1]: a bit is a bitvector(1) *)
  | Value            of { typ : Ty.t; value : Ast.Value.t }    (* exp_val τ v: a record, enum, union, sum or pair value *)
  | TopLevelValue    of { typ : Ty.t; rocq_name : Identifier.t }  (* exp_val τ width_value: the Rocq definition of a Sail let *)
  | Enum             of { type_identifier : Identifier.t; constructor_identifier : Identifier.t }
  | BitvectorLiteral of { size : int; value : Z.t }                 (* exp_val (ty.bvec 8) [bv 5] *)
  | Zeros            of Z.t                                          (* a bitvector of that many zeros *)
  | Ones             of Z.t                                          (* a bitvector of that many ones *)
  | Negation         of t                                            (* - e *)
  (* exp_not e, Sail's not; the builtin not_bool is the operator Not, printed exp_unop uop.not e *)
  | Not              of t
  | UnaryOperation   of { operator : unary_operator; operand : t }   (* exp_unop *)
  | BinaryOperation  of { operator : binary_operator; left : t; right : t }
  | List             of t list                                       (* exp_list *)
  | Tuple            of t list                                       (* exp_tuple *)
  (* exp_record, with the indices of a record family (see Ast.TypeFamily) and the fields as variables *)
  | Record           of { type_identifier : Identifier.t; indices : Ty.size list; fields : Identifier.t list }
  (* exp_union, with the constructor's fields as one value (see Ast.ConstructorFields) *)
  | Union            of { tag : tag; constructor_identifier : Identifier.t; field : t }
  (* exp_unop uop.inl or uop.inr, with the type of the other side, which Rocq cannot always infer *)
  | Injection        of { side : SumSide.t; other_type : Ty.t; value : t }
  (*
     sail_cast (fun kid__n => <family>) Heq_kid__n e for each step, the first step innermost; backwards uses
     (eq_sym Heq_kid__n), to cast from the substituted type back
  *)
  | Cast             of { steps : cast_step list; backwards : bool; operand : t }
  (* a hole: what the translation cannot express yet *)
  | Hole             of { message : string option }
  (* an expression the translation rejects: the translation fails with the message *)
  | Failure          of string


let rec equal (expression : t) (expression' : t) : bool =
  match expression, expression' with
  | Variable identifier, Variable identifier' -> Identifier.equal identifier identifier'
  | Bool value, Bool value'                   -> Bool.equal value value'
  | Int value, Int value'                     -> Z.equal value value'
  | String value, String value'               -> String.equal value value'
  | Unit, Unit                                -> true
  | Bit value, Bit value'                     -> Bool.equal value value'
  | Value { typ; value }, Value { typ = typ'; value = value' } -> Ty.equal typ typ' && Ast.Value.equal value value'
  | TopLevelValue { typ; rocq_name }, TopLevelValue { typ = typ'; rocq_name = rocq_name' } -> begin
      Ty.equal typ typ' && Identifier.equal rocq_name rocq_name'
    end
  | Enum { type_identifier; constructor_identifier }, Enum { type_identifier = type_identifier'; constructor_identifier = constructor_identifier' } -> begin
      Identifier.equal type_identifier type_identifier' && Identifier.equal constructor_identifier constructor_identifier'
    end
  | BitvectorLiteral { size; value }, BitvectorLiteral { size = size'; value = value' } -> Int.equal size size' && Z.equal value value'
  | Zeros width, Zeros width'                     -> Z.equal width width'
  | Ones width, Ones width'                       -> Z.equal width width'
  | UnaryOperation { operator; operand }, UnaryOperation { operator = operator'; operand = operand' } -> begin
      equal_unary_operator operator operator' && equal operand operand'
    end
  | Negation operand, Negation operand'           -> equal operand operand'
  | Not operand, Not operand'                     -> equal operand operand'
  | BinaryOperation { operator; left; right }, BinaryOperation { operator = operator'; left = left'; right = right' } -> begin
      equal_binary_operator operator operator' && equal left left' && equal right right'
    end
  | List elements, List elements'   -> List.equal equal elements elements'
  | Tuple elements, Tuple elements' -> List.equal equal elements elements'
  | Record { type_identifier; indices; fields }, Record { type_identifier = type_identifier'; indices = indices'; fields = fields' } -> begin
      Identifier.equal type_identifier type_identifier'
      && List.equal Ty.equal_size indices indices'
      && List.equal Identifier.equal fields fields'
    end
  | Union { tag; constructor_identifier; field }, Union { tag = tag'; constructor_identifier = constructor_identifier'; field = field' } -> begin
      equal_tag tag tag' && Identifier.equal constructor_identifier constructor_identifier' && equal field field'
    end
  | Injection { side; other_type; value }, Injection { side = side'; other_type = other_type'; value = value' } -> begin
      SumSide.equal side side' && Ty.equal other_type other_type' && equal value value'
    end
  | Cast { steps; backwards; operand }, Cast { steps = steps'; backwards = backwards'; operand = operand' } -> begin
      List.equal equal_cast_step steps steps' && Bool.equal backwards backwards' && equal operand operand'
    end
  | Hole { message }, Hole { message = message' } -> Option.equal String.equal message message'
  | Failure message, Failure message'             -> String.equal message message'
  | Variable _, _         -> false
  | Bool _, _             -> false
  | Int _, _              -> false
  | String _, _           -> false
  | Unit, _               -> false
  | Bit _, _              -> false
  | Value _, _            -> false
  | TopLevelValue _, _    -> false
  | Enum _, _             -> false
  | BitvectorLiteral _, _ -> false
  | Zeros _, _            -> false
  | Ones _, _             -> false
  | UnaryOperation _, _   -> false
  | Negation _, _         -> false
  | Not _, _              -> false
  | BinaryOperation _, _  -> false
  | List _, _             -> false
  | Tuple _, _            -> false
  | Record _, _           -> false
  | Union _, _            -> false
  | Injection _, _        -> false
  | Cast _, _             -> false
  | Hole _, _             -> false
  | Failure _, _          -> false


(* A readable form, for tests: (x + 1), Union U.C(tt) *)
let rec to_string (expression : t) : string =
  let identifier = Identifier.to_string
  in
  let list (elements : t list) : string =
    String.concat ~sep:", " @@ List.map elements ~f:to_string
  in
  match expression with
  | Variable name                                   -> identifier name
  | Bool value                                      -> Bool.to_string value
  | Int value                                       -> Z.to_string value
  | String value                                    -> Printf.sprintf "%S" value
  | Unit                                            -> "tt"
  | Bit value                                       -> if value then "bit 1" else "bit 0"
  | Value { typ; value }                            -> Printf.sprintf "Value (%s : %s)" (FExpr.to_string @@ Ast.Value.to_fexpr value) (Ty.to_string typ)
  | TopLevelValue { typ; rocq_name }                -> Printf.sprintf "TopLevelValue (%s : %s)" (identifier rocq_name) (Ty.to_string typ)
  | Enum { type_identifier; constructor_identifier } -> Printf.sprintf "%s.%s" (identifier type_identifier) (identifier constructor_identifier)
  | BitvectorLiteral { size; value }                 -> Printf.sprintf "[bv %d %s]" size (Z.to_string value)
  | Zeros width                                     -> Printf.sprintf "zeros %s" (Z.to_string width)
  | Ones width                                      -> Printf.sprintf "ones %s" (Z.to_string width)
  | UnaryOperation { operator; operand }            -> Printf.sprintf "%s(%s)" (unary_operator_to_string operator) (to_string operand)
  | Negation operand                                -> Printf.sprintf "-(%s)" (to_string operand)
  | Not operand                                     -> Printf.sprintf "not(%s)" (to_string operand)
  | BinaryOperation { operator; left; right }       -> Printf.sprintf "(%s %s %s)" (to_string left) (binary_operator_to_string operator) (to_string right)
  | List elements                                   -> Printf.sprintf "[%s]" (list elements)
  | Tuple elements                                  -> Printf.sprintf "(%s)" (list elements)
  | Record { type_identifier; indices; fields } -> begin
      Printf.sprintf "Record %s [%s] {%s}"
        (identifier type_identifier)
        (String.concat ~sep:", " @@ List.map indices ~f:Ty.size_to_string)
        (String.concat ~sep:", " @@ List.map fields ~f:identifier)
    end
  | Union { tag; constructor_identifier; field } -> begin
      Printf.sprintf "Union %s[%s].%s(%s)"
        (identifier tag.type_identifier)
        (String.concat ~sep:", " @@ List.map tag.parameters ~f:identifier)
        (identifier constructor_identifier)
        (to_string field)
    end
  | Injection { side; other_type; value } -> begin
      let side = match side with Left -> "inl" | Right -> "inr"
      in
      Printf.sprintf "%s(%s, other side %s)" side (to_string value) (Ty.to_string other_type)
    end
  | Cast { steps; backwards; operand } -> begin
      let step_to_string (step : cast_step) : string =
        Printf.sprintf "%s => %s" (identifier step.variable) (Ty.to_string step.family)
      in
      Printf.sprintf "cast%s [%s] (%s)" (if backwards then " back" else "") (String.concat ~sep:"; " @@ List.map steps ~f:step_to_string) (to_string operand)
    end
  | Hole { message }                                -> Printf.sprintf "Hole(%s)" (Option.value message ~default:"")
  | Failure message                                 -> Printf.sprintf "Failure(%s)" message

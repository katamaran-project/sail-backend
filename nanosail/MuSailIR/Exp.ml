(*
   muSail expressions (Katamaran's Exp), as the translation decides them. NanosailToMicrosail.Expressions.pp_exp
   prints them.

     x + 1          becomes   BinaryOperation { operator = Plus; left = Variable x; right = Int 1 }
                    printed   ((exp_var "x")) + ((exp_int 1%Z))

   Types and values inside an expression are still nanosail's (Ast.Type.t, Ast.Value.t): the IR starts at
   expressions and grows towards statements and types.
*)
open ExtBase

module BinaryOperator = Ast.BinaryOperator
module Identifier     = Ast.Identifier
module Numeric        = Ast.Numeric
module SumSide        = Ast.SumSide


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
  | BitvectorAppend     of { low_width : int; high_width : int }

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
      Int.equal low_width low_width' && Int.equal high_width high_width'
    end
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
  | BitvectorAppend { low_width; high_width } -> Printf.sprintf "bvapp %d %d" low_width high_width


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


type t =
  | Variable         of Identifier.t                                 (* exp_var "x" *)
  | Bool             of bool                                         (* exp_true, exp_false *)
  | Int              of Z.t                                          (* exp_int 4%Z *)
  | String           of string                                       (* exp_string "..." *)
  | Unit                                                             (* exp_val ty.unit tt *)
  | Bit              of bool                                         (* exp_val (ty.bvec 1) [bv 1]: a bit is a bitvector(1) *)
  | Value            of { typ : Ast.Type.t; value : Ast.Value.t }    (* exp_val τ v: a record, enum, union, sum or pair value *)
  | TopLevelValue    of { typ : Ast.Type.t; rocq_name : Identifier.t }  (* exp_val τ width_value: the Rocq definition of a Sail let *)
  | Enum             of { type_identifier : Identifier.t; constructor_identifier : Identifier.t }
  | BitvectorLiteral of bool list                                    (* most significant bit first *)
  | Negation         of t                                            (* - e *)
  | Not              of t                                            (* exp_not e *)
  | BinaryOperation  of { operator : binary_operator; left : t; right : t }
  | List             of t list                                       (* exp_list *)
  | Tuple            of t list                                       (* exp_tuple *)
  (* exp_record, with the indices of a record family (see Ast.TypeFamily) and the fields as variables *)
  | Record           of { type_identifier : Identifier.t; indices : Numeric.Expression.t list; fields : Identifier.t list }
  (* exp_union, with the constructor's fields as one value (see Ast.ConstructorFields) *)
  | Union            of { tag : tag; constructor_identifier : Identifier.t; field : t }
  (* exp_unop uop.inl or uop.inr, with the type of the other side, which Rocq cannot always infer *)
  | Injection        of { side : SumSide.t; other_type : Ast.Type.t; value : t }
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
  | Value { typ; value }, Value { typ = typ'; value = value' } -> Ast.Type.equal typ typ' && Ast.Value.equal value value'
  | TopLevelValue { typ; rocq_name }, TopLevelValue { typ = typ'; rocq_name = rocq_name' } -> begin
      Ast.Type.equal typ typ' && Identifier.equal rocq_name rocq_name'
    end
  | Enum { type_identifier; constructor_identifier }, Enum { type_identifier = type_identifier'; constructor_identifier = constructor_identifier' } -> begin
      Identifier.equal type_identifier type_identifier' && Identifier.equal constructor_identifier constructor_identifier'
    end
  | BitvectorLiteral bits, BitvectorLiteral bits' -> List.equal Bool.equal bits bits'
  | Negation operand, Negation operand'           -> equal operand operand'
  | Not operand, Not operand'                     -> equal operand operand'
  | BinaryOperation { operator; left; right }, BinaryOperation { operator = operator'; left = left'; right = right' } -> begin
      equal_binary_operator operator operator' && equal left left' && equal right right'
    end
  | List elements, List elements'   -> List.equal equal elements elements'
  | Tuple elements, Tuple elements' -> List.equal equal elements elements'
  | Record { type_identifier; indices; fields }, Record { type_identifier = type_identifier'; indices = indices'; fields = fields' } -> begin
      Identifier.equal type_identifier type_identifier'
      && List.equal Numeric.Expression.equal indices indices'
      && List.equal Identifier.equal fields fields'
    end
  | Union { tag; constructor_identifier; field }, Union { tag = tag'; constructor_identifier = constructor_identifier'; field = field' } -> begin
      equal_tag tag tag' && Identifier.equal constructor_identifier constructor_identifier' && equal field field'
    end
  | Injection { side; other_type; value }, Injection { side = side'; other_type = other_type'; value = value' } -> begin
      SumSide.equal side side' && Ast.Type.equal other_type other_type' && equal value value'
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
  | Negation _, _         -> false
  | Not _, _              -> false
  | BinaryOperation _, _  -> false
  | List _, _             -> false
  | Tuple _, _            -> false
  | Record _, _           -> false
  | Union _, _            -> false
  | Injection _, _        -> false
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
  | Value { typ; value }                            -> Printf.sprintf "Value (%s : %s)" (FExpr.to_string @@ Ast.Value.to_fexpr value) (Ast.Type.to_string typ)
  | TopLevelValue { typ; rocq_name }                -> Printf.sprintf "TopLevelValue (%s : %s)" (identifier rocq_name) (Ast.Type.to_string typ)
  | Enum { type_identifier; constructor_identifier } -> Printf.sprintf "%s.%s" (identifier type_identifier) (identifier constructor_identifier)
  | BitvectorLiteral bits                           -> "0b" ^ String.concat (List.map bits ~f:(fun bit -> if bit then "1" else "0"))
  | Negation operand                                -> Printf.sprintf "-(%s)" (to_string operand)
  | Not operand                                     -> Printf.sprintf "not(%s)" (to_string operand)
  | BinaryOperation { operator; left; right }       -> Printf.sprintf "(%s %s %s)" (to_string left) (binary_operator_to_string operator) (to_string right)
  | List elements                                   -> Printf.sprintf "[%s]" (list elements)
  | Tuple elements                                  -> Printf.sprintf "(%s)" (list elements)
  | Record { type_identifier; indices; fields } -> begin
      Printf.sprintf "Record %s [%s] {%s}"
        (identifier type_identifier)
        (String.concat ~sep:", " @@ List.map indices ~f:Numeric.Expression.to_string)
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
      Printf.sprintf "%s(%s, other side %s)" side (to_string value) (Ast.Type.to_string other_type)
    end
  | Hole { message }                                -> Printf.sprintf "Hole(%s)" (Option.value message ~default:"")
  | Failure message                                 -> Printf.sprintf "Failure(%s)" message

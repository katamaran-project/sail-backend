(*
   The translation of nanosail into the muSail IR. For now: expressions (see Exp).

   It decides what muSail construct each expression becomes; NanosailToMicrosail.Expressions prints the
   result. What it needs to know about the program is passed in (see context).
*)
open ExtBase

module Identifier = Ast.Identifier


(* What the translation needs to know about the program *)
type context = {
  (* the Rocq names of the top-level values (see Ast.ValueNames) *)
  value_names      : Ast.ValueNames.t;
  (*
     The parameters of a union that is a width family (see Ast.TypeFamily), [] for any other union.
     Error if the program defines the union more than once.
  *)
  union_parameters : Identifier.t -> (Identifier.t list, string) Result.t;
}


(* The union_parameters of a program: those of its one definition of the union *)
let union_parameters_of_program (program : Ast.Program.t) (identifier : Identifier.t) : (Identifier.t list, string) Result.t =
  match Ast.Definition.Select.(select (without_sail_definition @@ type_definition @@ of_variant_named identifier) program.definitions) with
  | [ definition ]   -> Ok (Ast.TypeFamily.parameters definition.type_quantifier)
  | []               -> Ok []
  | _ :: _ :: _      -> Error "expected exactly one matching definition"


let binary_operator (operator : Ast.BinaryOperator.t) : Exp.binary_operator =
  match operator with
  | Plus                                  -> Plus
  | Minus                                 -> Minus
  | Times                                 -> Times
  | And                                   -> And
  | Or                                    -> Or
  | EqualTo                               -> EqualTo
  | NotEqualTo                            -> NotEqualTo
  | StandardComparison comparison         -> Comparison comparison
  | BitvectorComparison (signedness, comparison) -> BitvectorComparison (signedness, comparison)
  | Pair                                  -> Pair
  | Cons                                  -> Cons
  | Append                                -> Append


(*
   A value: the literals of muSail (exp_true, exp_int 4%Z, ...), or exp_val with the value's type for the
   others. A bitvector value cannot occur (a bitvector literal is an Expression.Bitvector): a hole.
*)
let of_value (value : Ast.Value.t) : Exp.t =
  let with_type (value : Ast.Value.t) : Exp.t =
    Value { typ = Ast.Value.type_of_value value; value }
  in
  match value with
  | Bool value   -> Bool value
  | Int value    -> Int value
  | String value -> String value
  | Unit         -> Unit
  | Bit value    -> Bit value
  | Bitvector _  -> Hole { message = None }
  | Prod _
  | Record _
  | Enum _
  | Union _
  | Sum _        -> with_type value


let rec of_expression ~(context : context) (expression : Ast.Expression.t) : Exp.t =
  let translate (expression : Ast.Expression.t) : Exp.t =
    of_expression ~context expression
  in
  match expression with
  | Variable (identifier, _typ) -> Variable identifier
  | TopLevelValue (identifier, typ) -> begin
      match Ast.ValueNames.rocq_name context.value_names identifier with
      | Ok rocq_name            -> TopLevelValue { typ; rocq_name }
      | Error (AmbiguousName _) -> Failure "expected exactly one matching definition"
    end
  | Value value                      -> of_value value
  | UnaryOperation (Neg, operand)    -> Negation (translate operand)
  | UnaryOperation (Not, operand)    -> Not (translate operand)
  | BinaryOperation (operator, left, right) -> BinaryOperation { operator = binary_operator operator; left = translate left; right = translate right }
  | List elements                    -> List (List.map elements ~f:translate)
  | Tuple elements                   -> Tuple (List.map elements ~f:translate)
  (* a record family's indices are simplified: (Rs 8), not (Rs (2 * 4)) *)
  | Record { type_identifier; indices; fields } -> Record { type_identifier; indices = List.map indices ~f:Ast.Numeric.Expression.simplify; fields }
  | Enum { type_identifier; constructor_identifier } -> Enum { type_identifier; constructor_identifier }
  | Variant { type_identifier; constructor_identifier; fields } -> begin
      match context.union_parameters type_identifier with
      | Error message   -> Failure message
      | Ok parameters   -> begin
          (* the fields as one value (see Ast.ConstructorFields): tt, x, the pair of x and y, or the tuple of x, y, ... *)
          let field : Exp.t =
            match Ast.ConstructorFields.of_fields fields with
            | NoField     -> Unit
            | OneField x  -> translate x
            | Pair (x, y) -> BinaryOperation { operator = Pair; left = translate x; right = translate y }
            | Tuple xs    -> Tuple (List.map xs ~f:translate)
          in
          Union { tag = { type_identifier; parameters }; constructor_identifier; field }
        end
    end
  | Injection { side; left_type; right_type; value } -> begin
      let other_type =
        match side with
        | Left  -> right_type
        | Right -> left_type
      in
      Injection { side; other_type; value = translate value }
    end
  | Bitvector elements -> of_bitvector ~context elements


(*
   A bitvector built from single bits, most significant bit first (Sail's [e1, ..., en]).

   If all bits are known at compile time, it is a bitvector literal. Otherwise, each element that is not
   known is a bitvector of length 1 (in Sail, bit is bitvector(1)), and the whole is the concatenation of
   the elements, where runs of known bits form one literal:

     [b, 0b1, 0b0, c]   becomes   (b @ 0b10) @ c

   Concatenation is bop.bvapp, whose first operand holds the least significant bits (see
   Exp.BitvectorAppend), so the chunks are appended from the least significant one.
*)
and of_bitvector ~(context : context) (elements : Ast.Expression.t list) : Exp.t =
  match Ast.Bitvector.of_elements elements with
  | Literal bits         -> BitvectorLiteral bits
  | Concatenation chunks -> begin
      (* the chunks, most significant first, with their width *)
      let chunks : (Exp.t * int) list =
        List.map chunks ~f:(fun (chunk : Ast.Bitvector.chunk) ->
            match chunk with
            | Known bits      -> (Exp.BitvectorLiteral bits, List.length bits)
            | Element element -> (of_expression ~context element, 1)
          )
      in
      let append ((low, low_width) : Exp.t * int) ((high, high_width) : Exp.t * int) : Exp.t * int =
        (BinaryOperation { operator = BitvectorAppend { low_width; high_width }; left = low; right = high }, low_width + high_width)
      in
      match List.rev chunks with
      | []            -> Failure "empty bitvector"
      | least :: more -> fst @@ List.fold more ~init:least ~f:append
    end

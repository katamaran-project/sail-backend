(*
   How a bitvector expression (Expression.Bitvector) is built from its elements in Microsail.Rocq.
   This module decides; NanosailToMicrosail.of_bitvector appends the chunks (Exp.BitvectorAppend).

   Bit literals (bitone, 0b1) are themselves bitvectors of one bit (see Function.expression_of_literal),
   so [0b1, [0b0, b], 0b1] is first flattened to the bits 1, 0, b, 1. Bits known at compile time are
   gathered into runs, which become literals; the others stay expressions of one bit:

     [0b1, 0b0, b, 0b1]   becomes   Concatenation [ Known [true; false]; Element b; Known [true] ]
     [0b1, 0b0]           becomes   Literal [true; false]
*)
open ExtBase

module Expression = Ast.Expression


type chunk =
  | Known   of bool list     (* a run of bits known at compile time, most significant first *)
  | Element of Expression.t  (* an element of one bit whose value is known only at run time *)

let equal_chunk (chunk : chunk) (chunk' : chunk) : bool =
  match chunk, chunk' with
  | Known bits         , Known bits'         -> List.equal Bool.equal bits bits'
  | Known _            , Element _           -> false
  | Element expression , Element expression' -> Expression.equal expression expression'
  | Element _          , Known _             -> false


let chunk_to_string (chunk : chunk) : string =
  match chunk with
  | Known bits         -> Printf.sprintf "Known %s" (String.of_char_list @@ List.map bits ~f:(fun bit -> if bit then '1' else '0'))
  | Element expression -> Printf.sprintf "Element %s" (FExpr.to_string @@ Expression.to_fexpr expression)


type t =
  | Literal       of bool list   (* every bit is known: one literal, of size 0 for an empty bitvector *)
  | Concatenation of chunk list  (* most significant first; holds at least one Element *)

let equal (bitvector : t) (bitvector' : t) : bool =
  match bitvector, bitvector' with
  | Literal bits          , Literal bits'           -> List.equal Bool.equal bits bits'
  | Literal _             , Concatenation _         -> false
  | Concatenation chunks  , Concatenation chunks'   -> List.equal equal_chunk chunks chunks'
  | Concatenation _       , Literal _               -> false

let to_string (bitvector : t) : string =
  match bitvector with
  | Literal bits         -> chunk_to_string (Known bits)
  | Concatenation chunks -> Printf.sprintf "Concatenation [%s]" (String.concat ~sep:"; " @@ List.map chunks ~f:chunk_to_string)


(* The elements with nested bitvectors spliced in: [0b1, [0b0, b]] becomes [0b1, 0b0, b] *)
let rec flatten (elements : Expression.t list) : Expression.t list =
  let flatten_one (expression : Expression.t) : Expression.t list =
    match expression with
    | Bitvector inner_elements -> flatten inner_elements
    | Variable _
    | TopLevelValue _
    | Value _
    | List _
    | UnaryOperation _
    | BinaryOperation _
    | Record _
    | Enum _
    | Variant _
    | Injection _
    | Tuple _                  -> [ expression ]
  in
  List.concat_map elements ~f:flatten_one


(* The bit, if the element is a bit known at compile time; a literal of more than one bit counts as unknown *)
let known_bit (expression : Expression.t) : bool option =
  match expression with
  | Value (Bit bit)         -> Some bit
  | Value (Bitvector [bit]) -> Some bit
  | Value (Bitvector _)     -> None
  | Value (Unit)            -> None
  | Value (Bool _)          -> None
  | Value (Int _)           -> None
  | Value (String _)        -> None
  | Value (Prod _)          -> None
  | Value (Record _)        -> None
  | Value (Enum _)          -> None
  | Value (Union _)         -> None
  | Value (Sum _)           -> None
  | Variable _
  | TopLevelValue _
  | List _
  | UnaryOperation _
  | BinaryOperation _
  | Record _
  | Enum _
  | Variant _
  | Injection _
  | Tuple _
  | Bitvector _             -> None


let of_elements (elements : Expression.t list) : t =
  let elements = flatten elements
  in
  match Option.all @@ List.map elements ~f:known_bit with
  | Some bits -> Literal bits
  | None      -> begin
      (* known_bits: the run of known bits seen so far, in reverse *)
      let rec chunks (known_bits : bool list) (elements : Expression.t list) : chunk list =
        let flush (rest : chunk list) : chunk list =
          match known_bits with
          | []     -> rest
          | _ :: _ -> Known (List.rev known_bits) :: rest
        in
        match elements with
        | []              -> flush []
        | element :: rest -> begin
            match known_bit element with
            | Some bit -> chunks (bit :: known_bits) rest
            | None     -> flush (Element element :: chunks [] rest)
          end
      in
      Concatenation (chunks [] elements)
    end

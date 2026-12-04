(*
   muSail values (Katamaran's Val σ), as the translation decides them from nanosail's values (Nanosail.Ast.Value).
   Rocq.ValueDefinitions prints them as Rocq terms: in exp_val, in the definitions of
   top-level values (Sail lets) and in the comment with the initial values of the registers.

     struct S = { a : bool, b : int }   { a = true, b = 4 }   becomes   Record (S, [ a = Bool true; b = Int 4 ])
                                                              printed   {| S_a := (true); S_b := (4%Z) |}
*)
open ExtBase

module Identifier = Nanosail.Ast.Identifier
module SumSide    = Nanosail.Ast.SumSide


type t =
  | Unit
  | Bool      of bool
  | Int       of Z.t
  | String    of string
  | Bit       of bool
  | Bitvector of { size : int; value : Z.t }
  | Record    of { type_identifier : Identifier.t; fields : (Identifier.t * t) list }   (* fields in the order of the record's definition *)
  | Enum      of { constructor : Identifier.t }
  | Union     of { constructor : Identifier.t; fields : t list }                       (* fields as in the union's definition (see Nanosail.Ast.Value.Union) *)
  | Injection of { side : SumSide.t; value : t }                                         (* a value of a union translated as a sum: inl or inr *)
  | Hole                                                                                 (* a pair: no value is created for one (see Nanosail.Ast.Value.Prod) *)


let rec equal (value : t) (value' : t) : bool =
  let equal_field ((identifier, value) : Identifier.t * t) ((identifier', value') : Identifier.t * t) : bool =
    Identifier.equal identifier identifier' && equal value value'
  in
  match value, value' with
  | Unit, Unit                     -> true
  | Bool value, Bool value'        -> Bool.equal value value'
  | Int value, Int value'          -> Z.equal value value'
  | String value, String value'    -> String.equal value value'
  | Bit value, Bit value'          -> Bool.equal value value'
  | Bitvector { size; value }, Bitvector { size = size'; value = value' } -> Int.equal size size' && Z.equal value value'
  | Record { type_identifier; fields }, Record { type_identifier = type_identifier'; fields = fields' } -> begin
      Identifier.equal type_identifier type_identifier' && List.equal equal_field fields fields'
    end
  | Enum { constructor }, Enum { constructor = constructor' } -> Identifier.equal constructor constructor'
  | Union { constructor; fields }, Union { constructor = constructor'; fields = fields' } -> begin
      Identifier.equal constructor constructor' && List.equal equal fields fields'
    end
  | Injection { side; value }, Injection { side = side'; value = value' } -> SumSide.equal side side' && equal value value'
  | Hole, Hole                     -> true
  | Unit, _                        -> false
  | Bool _, _                      -> false
  | Int _, _                       -> false
  | String _, _                    -> false
  | Bit _, _                       -> false
  | Bitvector _, _                 -> false
  | Record _, _                    -> false
  | Enum _, _                      -> false
  | Union _, _                     -> false
  | Injection _, _                 -> false
  | Hole, _                        -> false


let rec to_string (value : t) : string =
  match value with
  | Unit                              -> "()"
  | Bool value                        -> Bool.to_string value
  | Int value                         -> Z.to_string value
  | String value                      -> Printf.sprintf "%S" value
  | Bit value                         -> if value then "bit 1" else "bit 0"
  | Bitvector { size; value }         -> Printf.sprintf "[bv %d %s]" size (Z.to_string value)
  | Record { type_identifier; fields } -> begin
      Printf.sprintf "%s { %s }"
        (Identifier.to_string type_identifier)
        (String.concat ~sep:"; " @@ List.map fields ~f:(fun (field, value) -> Printf.sprintf "%s = %s" (Identifier.to_string field) (to_string value)))
    end
  | Enum { constructor }              -> Identifier.to_string constructor
  | Union { constructor; fields }     -> Printf.sprintf "%s(%s)" (Identifier.to_string constructor) (String.concat ~sep:", " @@ List.map ~f:to_string fields)
  | Injection { side; value }         -> Printf.sprintf "%s(%s)" (match side with Left -> "inl" | Right -> "inr") (to_string value)
  | Hole                              -> "Hole"


(*
   The Rocq definition of a top-level value (a Sail let), Definition width_value : Z := 8%Z.
   identifier is its Rocq name (see Translation.ValueNames); typ is the muSail type whose values (Val typ) it has.
*)
type definition =
  {
    identifier : Identifier.t;
    typ        : Ty.t;
    value      : t;
  }


let equal_definition (definition : definition) (definition' : definition) : bool =
  Identifier.equal definition.identifier definition'.identifier
  && Ty.equal definition.typ definition'.typ
  && equal definition.value definition'.value


let definition_to_string (definition : definition) : string =
  Printf.sprintf "%s : %s := %s" (Identifier.to_string definition.identifier) (Ty.to_string definition.typ) (to_string definition.value)

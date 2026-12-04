(*
   The registers of a muSail program (Katamaran's Reg), as the translation decides them.
   NanosailToMicrosail.Registers prints them: the Reg inductive type of RegDeclKit, the RegName enum,
   and a comment with their initial values.

     register PC : bits(32) = 0x00000000   becomes   { identifier = PC; typ = Bitvector (Size 32); initial_value = Specified [bv 32 0] }
*)
open ExtBase

module Identifier = Ast.Identifier


type initial_value =
  | NoneSpecified
  | Specified     of Val.t
  | RawSpecified  of string    (* a value the translation from Sail could not translate, as Sail prints it *)


type t =
  {
    identifier    : Identifier.t;
    typ           : Ty.t;
    initial_value : initial_value;
  }


let equal_initial_value (initial_value : initial_value) (initial_value' : initial_value) : bool =
  match initial_value, initial_value' with
  | NoneSpecified, NoneSpecified             -> true
  | Specified value, Specified value'        -> Val.equal value value'
  | RawSpecified raw, RawSpecified raw'      -> String.equal raw raw'
  | NoneSpecified, (Specified _ | RawSpecified _)
  | Specified _, (NoneSpecified | RawSpecified _)
  | RawSpecified _, (NoneSpecified | Specified _) -> false


let equal (register : t) (register' : t) : bool =
  Identifier.equal register.identifier register'.identifier
  && Ty.equal register.typ register'.typ
  && equal_initial_value register.initial_value register'.initial_value


let to_string (register : t) : string =
  let initial_value =
    match register.initial_value with
    | NoneSpecified    -> ""
    | Specified value  -> " = " ^ Val.to_string value
    | RawSpecified raw -> " = <raw> " ^ raw
  in
  Printf.sprintf "%s : %s%s" (Identifier.to_string register.identifier) (Ty.to_string register.typ) initial_value

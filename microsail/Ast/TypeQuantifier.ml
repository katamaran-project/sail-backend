(*
   The parameters of a type definition, each with its kind: 'n : Int for union U('n) = { ... }.
*)
open ExtBase


type t = TypeQuantifier of (Identifier.t * Kind.t) list


let equal (type_quantifier : t) (type_quantifier' : t) : bool =
  let TypeQuantifier items  = type_quantifier
  and TypeQuantifier items' = type_quantifier'
  in
  let equal_item ((identifier, kind) : Identifier.t * Kind.t) ((identifier', kind') : Identifier.t * Kind.t) : bool =
    Identifier.equal identifier identifier' && Kind.equal kind kind'
  in
  List.equal equal_item items items'

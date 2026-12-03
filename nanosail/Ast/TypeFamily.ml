(*
   Width families: a union or record indexed by one size, which Rocq declares with a nat parameter.

     struct S('m) = { value : bits(8 * 'm) }                     becomes   Record S (kid__m : nat)
     MemoryOpResult(bits('n)) (see SailToNanosail.UnionInstances)  becomes   Inductive MemoryOpResult_bits (kid__n : nat)

   Their tags in Records and Unions take the size too (Rs (kid__m : nat)), and so do the patterns and types that
   mention them. Only one parameter, of kind Int: the EqDec instances of Records and Unions inject into
   N * nat (see NanosailToMicrosail.EqDec.pp_indexed_tag_instance), and Katamaran's unions and records
   cannot be indexed by a Ty. A union with a type parameter is specialised before translation
   (SailToNanosail.UnionInstances), so no union or record reaches the translation with other parameters.
*)
open ExtBase


(* The size of a family: 'm for S('m); None for a type without parameters or with others than one size *)
let parameter (type_quantifier : TypeQuantifier.t) : Identifier.t option =
  let TypeQuantifier.TypeQuantifier items = type_quantifier
  in
  match items with
  | [ (identifier, Int) ]               -> Some identifier
  | [ (_, Type) ] | [ (_, Bool) ]       -> None
  | []                                  -> None
  | _ :: _ :: _                         -> None


(* The parameters of a family, as a list: [ 'm ] for S('m), [] for a type that is no family *)
let parameters (type_quantifier : TypeQuantifier.t) : Identifier.t list =
  Option.to_list (parameter type_quantifier)


let is_family (type_quantifier : TypeQuantifier.t) : bool =
  Option.is_some (parameter type_quantifier)

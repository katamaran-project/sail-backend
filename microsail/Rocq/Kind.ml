open Monads.Notations.Star(GenerationContext)

module GC = GenerationContext


(*
   The kind of a parameter of a type definition (a type abbreviation or a union): (kid__n : nat).
   A parameter of kind Type or Bool is a hole: in

     type pair('a : Type) = ('a, 'a)

   the Rocq type of the values of pair would need Val kid__a, which the translation does not produce.
   Function signatures print every kind (see TypeLevelParameterPrinting.pp_kind).
*)
let pp_kind (kind : Nanosail.Ast.Kind.t) : PP.t GC.t =
  match kind with
  | Int         -> GC.return @@ PP.annotate [%here] @@ TypeLevelParameterPrinting.pp_kind kind
  | Type | Bool -> GC.not_yet_implemented ~message:"a type definition with a parameter of kind Type or Bool" [%here]

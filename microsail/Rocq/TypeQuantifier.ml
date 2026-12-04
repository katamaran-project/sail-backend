open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


let pp_type_quantifier (quantifier : Nanosail.Ast.TypeQuantifier.t) : (PP.t * PP.t option) list GC.t =
  let pp_type_quantifier_item
        (identifier : Nanosail.Ast.Identifier.t)
        (kind       : Nanosail.Ast.Kind.t      ) : (PP.t * PP.t option) GC.t
    =
    let identifier' =
      PP.annotate [%here] @@ Identifier.pp identifier
    in
    let* kind' =
      GC.pp_annotate [%here] @@ Kind.pp_kind kind
    in
    GC.return (identifier', Some kind')
  in
  let Nanosail.Ast.TypeQuantifier.TypeQuantifier items =  quantifier
  in
  GC.map ~f:(Fn.uncurry pp_type_quantifier_item) items

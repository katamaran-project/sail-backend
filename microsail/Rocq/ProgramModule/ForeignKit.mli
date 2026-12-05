(* The semantics of the foreign functions the bodies use (see NanosailToMicrosail.foreign_functions) *)
val pp_foreign_kit : foreign_functions:Ast.Foreign.t list -> PP.t GenerationContext.t

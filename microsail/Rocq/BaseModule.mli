val generate_base_prelude : unit -> PP.t GenerationContext.t
val pp_base_module        : registers:Ast.Reg.t list -> (Sail.sail_definition * Ast.TypeDef.t) list -> PP.t GenerationContext.t

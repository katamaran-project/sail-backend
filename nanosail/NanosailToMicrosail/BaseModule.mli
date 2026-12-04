val generate_base_prelude : unit -> PP.t GenerationContext.t
val pp_base_module        : registers:MuSailIR.Reg.t list -> (Sail.sail_definition * MuSailIR.TypeDef.t) list -> PP.t GenerationContext.t

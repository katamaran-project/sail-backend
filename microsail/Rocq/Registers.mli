val pp_regdeclkit                     : (Sail.sail_definition * Ast.Reg.t) list -> PP.t GenerationContext.t
val pp_regname_inductive_type         : Ast.Reg.t list -> PP.t GenerationContext.t
val translate_regname                 : Identifier.t -> Identifier.t
val regname_tag                       : Identifier.t
val regname_inductive_type_identifier : Identifier.t
val pp_register_finiteness            : Ast.Reg.t list -> PP.t GenerationContext.t

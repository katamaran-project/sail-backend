val pp_regdeclkit                     : Ast.Reg.t list -> PP.t GenerationContext.t
val pp_regname_inductive_type         : Ast.Reg.t list -> PP.t GenerationContext.t
val translate_regname                 : Nanosail.Ast.Identifier.t -> Nanosail.Ast.Identifier.t
val regname_tag                       : Nanosail.Ast.Identifier.t
val regname_inductive_type_identifier : Nanosail.Ast.Identifier.t
val pp_register_finiteness            : Ast.Reg.t list -> PP.t GenerationContext.t

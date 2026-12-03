val generate : foreign_functions:ForeignFunctions.t list -> Ast.Definition.Function.t list -> PP.t GenerationContext.t
val signature : Ast.Definition.Function.t -> Ast.TypeLevelParameters.signature GenerationContext.t
val type_level_parameters : Ast.Definition.Function.t -> (Ast.Identifier.t * Ast.Kind.t) list GenerationContext.t

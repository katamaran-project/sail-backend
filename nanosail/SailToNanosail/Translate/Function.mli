val translate_function_definition : Sail.sail_definition -> Sail.definition_annotation -> Sail.type_annotation Libsail.Ast.fundef -> Ast.Definition.t TranslationContext.t
val rewrite_bitvector_comparisons : Ast.Statement.t -> Ast.Statement.t
val specialise_polymorphic_calls : UnionInstances.t -> Sail.type_annotation Libsail.Ast.exp -> Sail.type_annotation Libsail.Ast.exp * string list

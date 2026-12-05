(* The function declarations (Fun) and the foreign functions (FunX), with the support for hypotheses if needed *)
val generate : foreign_functions:Ast.Foreign.t list -> needs_hypothesis_support:bool -> Ast.Fun.declaration list -> PP.t GenerationContext.t

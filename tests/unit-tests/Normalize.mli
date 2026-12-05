open Nanosail

val normalize_statement    : Ast.Statement.t -> Ast.Statement.t
val normalize_expression   : Ast.Expression.t -> Ast.Expression.t
val normalize_pattern_tree : SailToNanosail.Translate.Match.PatternTree.t -> SailToNanosail.Translate.Match.PatternTree.t

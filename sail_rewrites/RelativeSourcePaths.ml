(*
   A Sail-to-Sail rewrite that writes the paths of the model's Sail files in string literals
   relative to the model (see SourcePaths), as in

     assert(false, "/home/user/model/src/insts.sail:12.2-12.8")   becomes
     assert(false, "src/insts.sail:12.2-12.8")

   Sail's front end and rewrites put these paths in the AST as they got them: __FILE__, __LOC__,
   the message of an assert without one, and "Pattern match failure at ..." for a match that is
   not exhaustive. The rewrite changes only string literals, so no recheck is needed.
*)
module S = Libsail.Ast
module Rewriter = Libsail.Rewriter


let rewrite_literal
    (paths   : SourcePaths.t)
    (literal : S.lit        ) : S.lit
  =
  let S.L_aux (unwrapped, location) = literal
  in
  match unwrapped with
  | L_string text -> S.L_aux (L_string (SourcePaths.rewrite_text paths text), location)
  | L_unit        -> literal
  | L_true        -> literal
  | L_false       -> literal
  | L_num _       -> literal
  | L_hex _       -> literal
  | L_bin _       -> literal
  | L_real _      -> literal


let rewrite
    (context     : Libsail.Initial_check.ctx           )
    (effect_info : Libsail.Effects.side_effect_info    )
    (env         : Libsail.Type_check.Env.t            )
    (ast         : Libsail.Type_check.typed_ast        ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  let paths = SourcePaths.of_ast ast
  in
  let expression_algebra =
    { Rewriter.id_exp_alg with e_lit = (fun literal -> S.E_lit (rewrite_literal paths literal)) }
  in
  let rewriters =
    { Rewriter.rewriters_base with rewrite_exp = (fun _ expression -> Rewriter.fold_exp expression_algebra expression) }
  in
  (context, Rewriter.rewrite_ast_base rewriters ast, effect_info, env)

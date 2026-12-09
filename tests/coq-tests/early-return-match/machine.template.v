(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The functions translate: base.v proves False if a definition has no translation *)
Check (fun_first    : Stm _ (ty.bvec 8)).
Check (fun_either   : Stm _ (ty.bvec 8)).
Check (fun_shadowed : Stm _ (ty.bvec 8)).
Check (fun_level    : Stm _ ty.int).
Check (fun_unreachable_rest : Stm _ ty.int).
Check (fun_bound    : Stm _ (ty.bvec 8)).

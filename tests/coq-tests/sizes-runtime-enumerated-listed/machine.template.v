Require Export base.

(*<
  program-translation
>*)

(* The listed functions have no implicit size argument *)
Check (fun_execute_LOAD : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_execute_STORE : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_transform : Stm [ "address" ∷ ty.bvec 64; "pmlen" ∷ ty.int ] (ty.bvec 64)).

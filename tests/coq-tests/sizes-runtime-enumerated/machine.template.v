Require Export base.

(*<
  program-translation
>*)

(* No implicit size argument: the width is enumerated (1, 2, 4, 8 and 0, 7, 16) *)
Check (fun_execute_LOAD : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_execute_STORE : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_transform : Stm [ "address" ∷ ty.bvec 64; "pmlen" ∷ ty.int ] (ty.bvec 64)).

(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* No implicit size argument: the width is enumerated (1, 2, 4, 8 and 0, 7, 16) *)
Check (fun_execute_LOAD : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_execute_STORE : Stm [ "imm" ∷ ty.bvec 12; "width" ∷ ty.int ] ty.bool).
Check (fun_transform : Stm [ "address" ∷ ty.bvec 64; "pmlen" ∷ ty.int ] (ty.bvec 64)).

(* One helper per value, without the parameter, at the value's width *)
Check (fun_execute_LOAD_width_1 : Stm [ "imm" ∷ ty.bvec 12 ] ty.bool).
Check (fun_execute_LOAD_width_8 : Stm [ "imm" ∷ ty.bvec 12 ] ty.bool).
Check (fun_execute_STORE_width_4 : Stm [ "imm" ∷ ty.bvec 12 ] ty.bool).
Check (fun_transform_pmlen_0 : Stm [ "address" ∷ ty.bvec 64 ] (ty.bvec 64)).
Check (fun_transform_pmlen_16 : Stm [ "address" ∷ ty.bvec 64 ] (ty.bvec 64)).

(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The dispatchers keep their signatures *)
Check (fun_load_repeatedly : Stm [ "n" ∷ ty.int; "width" ∷ ty.int ] ty.unit).
Check (fun_load_pair : Stm [ "a" ∷ ty.int; "b" ∷ ty.int ] ty.unit).

(* A recursive function's helpers, which call the dispatcher *)
Check (fun_load_repeatedly_width_1 : Stm [ "n" ∷ ty.int ] ty.unit).
Check (fun_load_repeatedly_width_8 : Stm [ "n" ∷ ty.int ] ty.unit).

(* The helpers of a helper *)
Check (fun_load_pair_a_1 : Stm [ "b" ∷ ty.int ] ty.unit).
Check fun_load_pair_a_1_b_2.
Check fun_load_pair_a_2_b_1.

(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

Check (fun_tuple_wild : Stm [ "c" ∷ ty.enum Ecolor; "x" ∷ ty.int ] ty.int).
Check (fun_tuple_var : Stm [ "c" ∷ ty.enum Ecolor; "x" ∷ ty.int ] ty.int).
Check (fun_pair_red : Stm [ "merge#var#1" ∷ ty.enum Ecolor; "merge#var#2" ∷ ty.int ] ty.int).

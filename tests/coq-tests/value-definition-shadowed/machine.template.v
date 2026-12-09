(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* Each function type checks only if every x refers to the right one: the top-level x is an int, the local ones bitvectors *)
Check (fun_in_match : Stm _ ty.int).
Check (fun_in_block : Stm _ ty.int).
Check (fun_in_loop : Stm _ ty.int).

(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* Each loop's helper returns ty.sum: inl when the loop finishes, inr with the value of a return. *)
Check fun_first_index_of_loop.
Check fun_first_index_of.
Check fun_last_index_of_loop.
Check fun_last_index_of.

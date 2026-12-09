(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The call passes kid__p, computed from 'p == 8 * 'n, which the match does not fix *)
Check fun_load_half.

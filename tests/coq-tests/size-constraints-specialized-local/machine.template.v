(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The branch width == 8 rebinds data at its declared type, ty.bvec kid__p8_times_n *)
Check @fun_set_top_byte.
Check fun_set_top_byte_of_word.

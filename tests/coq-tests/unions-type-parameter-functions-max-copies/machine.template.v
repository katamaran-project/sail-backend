(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* is_load has one copy per type, named after it, rather than inlined calls. *)
Check fun_is_load_payload.
Check fun_is_load_bool.
Check fun_is_load_int.

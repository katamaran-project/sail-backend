(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The calls of is_load and is_store are inlined in the three callers, which are all translated. *)
Check fun_check_payload.
Check fun_check_bool.
Check fun_check_int.

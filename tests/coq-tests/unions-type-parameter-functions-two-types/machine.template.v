(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* is_load has one copy per type, named after it; check_payload and check_bool call these. *)
Check fun_is_load_payload.
Check fun_is_load_bool.

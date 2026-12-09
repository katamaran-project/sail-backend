(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* Each function has one copy at Access(payload), which keeps its name. *)
Check fun_is_load_store.
Check fun_is_prefetch.
Check fun_is_store.

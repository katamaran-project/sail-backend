(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* is_load_store has one copy, at Access(payload), which keeps its name. *)
Check fun_is_load_store.

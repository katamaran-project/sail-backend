(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* One helper per width, without implicit size arguments: inside each, the size that the let names is enumerated *)
Check (fun_write_pieces_width_1 : Stm [ "addr" ∷ ty.bvec 64; "data" ∷ ty.bvec 8 ] ty.bool).
Check (fun_write_pieces_width_8 : Stm [ "addr" ∷ ty.bvec 64; "data" ∷ ty.bvec 64 ] ty.bool).

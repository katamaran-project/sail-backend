(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* The dispatcher keeps its signature; each helper has the width of its value *)
Check (@fun_read_split 16 2 _ : Stm [ "addr" ∷ ty.bvec 64; "width" ∷ ty.int ] (ty.bvec 16)).
Check (fun_read_split_width_1 : Stm [ "addr" ∷ ty.bvec 64 ] (ty.bvec 8)).
Check (fun_read_split_width_2 : Stm [ "addr" ∷ ty.bvec 64 ] (ty.bvec 16)).
Check (fun_read_split_width_4 : Stm [ "addr" ∷ ty.bvec 64 ] (ty.bvec 32)).
Check (fun_read_split_width_8 : Stm [ "addr" ∷ ty.bvec 64 ] (ty.bvec 64)).

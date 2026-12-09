(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* Only the width is a parameter; the bound on the value is no hypothesis *)
Check (@int_to_bits 5 _ : Fun [ "l" ∷ ty.int; "n" ∷ ty.int ] (ty.bvec 5)).
Check (@fun_int_to_bits : forall {l : nat} {H : IsTrue (0 <=? Z.of_nat l)%Z}, Stm [ "l" ∷ ty.int; "n" ∷ ty.int ] (ty.bvec l)).

(* The callers compile: Rocq infers the width from the result type *)
Check fun_index_bits.
Check fun_width_bits.

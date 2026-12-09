(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* option is translated as a sum: Some is inl, None is inr tt *)
Example nothing_value   : nothing = inr tt := eq_refl.
Example something_value : something = inl (bv.of_N 42) := eq_refl.

Check (fun_get : Stm _ (ty.sum (ty.bvec 8) ty.unit)).

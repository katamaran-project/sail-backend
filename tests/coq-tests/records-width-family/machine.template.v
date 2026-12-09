(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* One family indexed by the width; its closed uses are the family at that width *)
Check (@MkS 4 bv.zero true : S 4).
Check (last : Reg (ty.record (RS 2))).
Check (@wrap : forall (n : nat) {H : IsTrue _}, Fun [ "b" ∷ ty.bvec n ] (ty.record (RW n))).

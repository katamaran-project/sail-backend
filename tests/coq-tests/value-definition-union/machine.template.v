(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* Each constant is its constructor applied to the fields; a constructor of unit takes no arguments *)
Example success_value : SUCCESS = Success := eq_refl.
Example code_value    : CODE = Code (bv.of_N 42) := eq_refl.
Example both_value    : BOTH = Both (bv.of_N 3) true := eq_refl.
Example zreg_value    : zreg = Regidx (bv.of_N 0) := eq_refl.
Example sp_value      : sp = Regidx (bv.of_N 2) := eq_refl.

(* Functions refer to the constants with exp_val *)
Check (fun_succeed : Stm _ (ty.union UResult)).
Check (fun_stack_pointer : Stm _ (ty.union Uregidx)).

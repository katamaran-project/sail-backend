(*<
  program-requires
>*)

Require Export base.

(*<
  program-translation
>*)

(* x != y is bop.relop bop.neq, whichever notation prints it *)
Goal fun_foo = stm_exp (exp_binop (bop.relop bop.neq) (exp_var "x") (exp_var "y")).
Proof. reflexivity. Qed.

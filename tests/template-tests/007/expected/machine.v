Require Export base.

From Stdlib Require Import Classes.EquivDec
                           Strings.String
                           ZArith.BinInt.

From Katamaran Require Import Semantics.Registers
                              Bitvector
                              Program.

From stdpp Require Import finite.

From Equations Require Import Equations.

Import ctx.notations
       ctx.resolution
       env.notations
       bv.notations.

Local Open Scope string_scope.
Local Open Scope list_scope.

Import UntitledBase.

Module Import ModelProgram <: Program UntitledBase.
  Class Unconstrained (σ : Ty) : Set := unconstrained_inhabitant : Val σ.
  
  Ltac construct_inhabitant :=
    first [ exact bv.zero | hnf; constructor; construct_inhabitant ].
  
  #[export] Hint Extern 1 (Unconstrained _) => unfold Unconstrained; construct_inhabitant : typeclass_instances.
  
  Ltac sail_constraint :=
    repeat match goal with H : IsTrue _ |- _ => apply IsTrue.from, Is_true_eq_true in H end;
    constructor; apply Is_true_eq_left;
    (* unification can leave widths unfolded (8 * n as a chain of fix add): refold them for lia *)
    change (fix add (n m : nat) {struct n} : nat := match n with | Datatypes.O => m | Datatypes.S p => Datatypes.S (add p m) end) with Nat.add in *;
    try change (fix mul (n m : nat) {struct n} : nat := match n with | Datatypes.O => Datatypes.O | Datatypes.S p => Nat.add m (mul p m) end) with Nat.mul in *;
    rewrite ?Nat2Z.inj_div, ?Nat2Z.inj_mod in *;
    repeat rewrite ?Bool.andb_true_iff, ?Bool.orb_true_iff, ?Bool.negb_true_iff, ?Z.leb_le, ?Z.ltb_lt, ?Z.eqb_eq, ?Z.eqb_neq,
                   ?Nat.leb_le, ?Nat.ltb_lt, ?Nat.eqb_eq, ?Nat.eqb_neq in *;
    Z.div_mod_to_equations; lia.
  
  #[export] Hint Extern 20 (IsTrue _) => sail_constraint : typeclass_instances.
  
  Definition sail_cast {Γ : LCtx} (F : nat -> Ty) {m n : nat} (H : m = n) (e : Exp Γ (F m)) : Exp Γ (F n) :=
    match H with eq_refl => e end.
  
  Definition sail_decide (b : bool) : {IsTrue b} + {~ IsTrue b} :=
    match b return {IsTrue b} + {~ IsTrue b} with
    | true  => left (@IsTrue.mk true I)
    | false => right (fun H => IsTrue.from H)
    end.
  
  Section FunDeclKit.
    Inductive Fun : PCtx -> Ty -> Set :=
      | location  : Fun[
                         "ж_0"  ∷  ty.unit
                       ](ty.string)
      | check     : Fun[
                         "condition"  ∷  ty.bool
                       ](ty.unit)
      | first     : Fun[
                         "n"  ∷  ty.int
                       ](ty.int)
      | describe  : Fun[
                         "l__0"  ∷  ty.int
                       ](ty.string)
      | file_name : Fun[
                         "ж_4"  ∷  ty.unit
                       ](ty.string).
    Inductive FunX : PCtx -> Ty -> Set :=
      | unconstrained (σ : Ty) {inhabitant : Unconstrained σ} : FunX ctx.nil σ.
    Definition 𝑭  : PCtx -> Ty -> Set := Fun.
    Definition 𝑭𝑿 : PCtx -> Ty -> Set := FunX.
    Definition 𝑳  : PCtx -> Set := fun _ => Empty_set.
  End FunDeclKit.
  
  Include FunDeclMixin UntitledBase.
  
  (*FunDefKit*)
  
  Definition fun_location : Stm [
                                  "ж_0"  ∷  ty.unit
                                ]
                                (ty.string) :=
    stm_exp (exp_string "src/checks.sail:2.22-2.29").
  
  Definition fun_check : Stm [
                               "condition"  ∷  ty.bool
                             ]
                             (ty.unit) :=
    stm_assert (exp_var "condition") (exp_string "src/checks.sail:5.44-5.45").
  
  Definition fun_first : Stm [
                               "n"  ∷  ty.int
                             ]
                             (ty.int) :=
    stm_let "l__0"
            (ty.int)
            (stm_exp (exp_var "n"))
            (stm_if ((stm_exp (((exp_var "l__0"))=((exp_int 0%Z)))))
                    (stm_exp (exp_int 1%Z))
                    (stm_if ((stm_exp (((exp_var "l__0"))=((exp_int 1%Z)))))
                            (stm_exp (exp_int 2%Z))
                            (stm_seq (stm_assert (exp_false) (exp_string "Pattern match failure at src/checks.sail:8.20-11.1"))
                                     (stm_fail (ty.int) "failure")))).
  
  Definition fun_describe : Stm [
                                  "l__0"  ∷  ty.int
                                ]
                                (ty.string) :=
    stm_if ((stm_exp (((exp_var "l__0"))=((exp_int 0%Z)))))
           (stm_exp (exp_string "src/clauses.sail"))
           (stm_exp (exp_string "other")).
  
  Definition fun_file_name : Stm [
                                   "ж_4"  ∷  ty.unit
                                 ]
                                 (ty.string) :=
    stm_exp (exp_string "model.sail").
  
  Definition FunDef {Δ}
                    {τ}
                    (f : Fun Δ τ) : Stm Δ τ :=
    match f in Fun Δ τ return Stm Δ τ with
    | location  => fun_location
    | check     => fun_check
    | first     => fun_first
    | describe  => fun_describe
    | file_name => fun_file_name
    end.
  
  Include DefaultRegStoreKit UntitledBase.
  
  Section ForeignKit.
    (* (unconstrained σ) returns any value of σ, never fails, and changes nothing; for the externs, see ForeignFunctions in the translator *)
    
    Definition bv_width {n} (x : bv n) : nat := n.
    
    Definition ForeignCall {σs σ} (f : 𝑭𝑿 σs σ) (args : NamedEnv Val σs)
      (res : string + Val σ) (γ γ' : RegStore) (μ μ' : Memory) : Prop :=
      match f in FunX σs σ return NamedEnv Val σs -> string + Val σ -> Prop with
      | @unconstrained _ _ => fun _ res => γ' = γ /\ μ' = μ /\ exists v, res = inr v
      end args res.
    
    Lemma ForeignProgress {σs σ} (f : 𝑭𝑿 σs σ) (args : NamedEnv Val σs) γ μ :
      exists γ' μ' res, ForeignCall f args res γ γ' μ μ'.
    Proof.
      destruct f as [σ' inhabitant].
      - exists γ, μ, (inr inhabitant). cbn. eauto.
    Qed.
  End ForeignKit.
  
  Include ProgramMixin UntitledBase.
  
  Import callgraph.
  
    Lemma fundef_bindfree (Δ : PCtx) (τ : Ty) (f : Fun Δ τ) :
      stm_bindfree (FunDef f).
    Proof. destruct f; now vm_compute. Qed.
  
    Definition 𝑭_call_graph := generic_call_graph.
    Lemma 𝑭_call_graph_wellformed : CallGraphWellFormed 𝑭_call_graph.
    Proof. apply generic_call_graph_wellformed, fundef_bindfree. Qed.
  
    Definition 𝑭_accessible {Δ τ} (f : 𝑭 Δ τ) : option (Accessible 𝑭_call_graph f) :=
      None.
End ModelProgram.

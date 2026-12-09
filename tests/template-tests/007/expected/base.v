From Stdlib Require Import Lists.List
                           Classes.EquivDec
                           Strings.String
                           ZArith.

From stdpp Require finite.

From Equations Require Import Equations.

From Katamaran Require Import Base
                              Bitvector.

(*
  Registers' initial values
  
  
*)
Inductive RegName : Set :=.

Definition bit :=
  bv 1.

Inductive Enums : Set :=
  | regname.

Inductive Unions : Set :=.

Inductive Records : Set :=.


(* Generic parts of the EqDec instances below (see EqDec.ml in nanosail) *)
Lemma nanosail_eqdec_via_N_injective {A : Type}
  (to_N : A -> BinNums.N) (of_N : BinNums.N -> A) (H : forall x, of_N (to_N x) = x)
  (x y : A) (e : to_N x = to_N y) : x = y.
Proof. rewrite <- (H x), <- (H y), e. reflexivity. Defined.

Definition nanosail_eqdec_via_N {A : Type}
  (to_N : A -> BinNums.N) (of_N : BinNums.N -> A) (H : forall x, of_N (to_N x) = x) : EqDec A :=
  fun x y =>
    match BinNat.N.eq_dec (to_N x) (to_N y) with
    | left e  => left (nanosail_eqdec_via_N_injective to_N of_N H x y e)
    | right n => right (fun e => n (f_equal to_N e))
    end.

Lemma nanosail_eqdec_via_tag_equal {A K : Type} {F : K -> Type}
  (tag : A -> K) (fields : forall x, F (tag x)) (build : forall k, F k -> A)
  (H : forall x, build (tag x) (fields x) = x)
  (x y : A) (e : tag x = tag y) (e' : eq_rect _ F (fields x) _ e = fields y) : x = y.
Proof.
  refine (eq_trans (eq_sym (H x)) (eq_trans _ (eq_trans (f_equal (build (tag y)) e') (H y)))).
  clear e'. destruct e. reflexivity.
Defined.

Lemma nanosail_eqdec_via_tag_different {A K : Type} {F : K -> Type} {eqK : EqDec K}
  (tag : A -> K) (fields : forall x, F (tag x))
  (x y : A) (e : tag x = tag y) (n : eq_rect _ F (fields x) _ e <> fields y) : x <> y.
Proof.
  intros ->. apply n. rewrite (Eqdep_dec.UIP_dec eq_dec e eq_refl). reflexivity.
Qed.

Definition nanosail_eqdec_via_tag {A K : Type} {F : K -> Type} {eqK : EqDec K} (eqF : forall k, EqDec (F k))
  (tag : A -> K) (fields : forall x, F (tag x)) (build : forall k, F k -> A)
  (H : forall x, build (tag x) (fields x) = x) : EqDec A :=
  fun x y =>
    match eq_dec (tag x) (tag y) with
    | left e =>
        match eq_dec (eq_rect _ F (fields x) _ e) (fields y) with
        | left e' => left (nanosail_eqdec_via_tag_equal tag fields build H x y e e')
        | right n => right (nanosail_eqdec_via_tag_different tag fields x y e n)
        end
    | right n => right (fun e => n (f_equal tag e))
    end.

Definition Enums_eqdec_to_N (x : Enums) : BinNums.N :=
  match x with
  | regname => 0%N
  end.

Definition Enums_eqdec_of_N (n : BinNums.N) : Enums :=
  List.nth (BinNat.N.to_nat n)
    (regname ::
     nil)%list 
    regname.

#[export] Instance Enums_EqDec : EqDec Enums :=
  nanosail_eqdec_via_N Enums_eqdec_to_N Enums_eqdec_of_N
    (fun x => match x return Enums_eqdec_of_N (Enums_eqdec_to_N x) = x with
              | regname => eq_refl
              end).

#[export] Instance Unions_EqDec : EqDec Unions :=
  fun x => match x with end.

#[export] Instance Records_EqDec : EqDec Records :=
  fun x => match x with end.

#[export] Instance RegName_EqDec : EqDec RegName :=
  fun x => match x with end.

Section Finite.
  Import List.ListNotations.
  
  Local Obligation Tactic :=
    finite_from_eqdec.
  
  #[export,program] Instance RegName_finite : finite.Finite RegName :=
    {|finite.enum:=[
                     
                   ]|}.
End Finite.

Module Export UntitledBase <: Base.
  Import ctx.notations.
  Import ctx.resolution.
  Import env.notations.
  Import List.ListNotations.
  
  Local Open Scope string_scope.
  
  Notation "'ty.bit'" := (ty.bvec (1)).
  
  #[export] Instance typedeclkit : TypeDeclKit :=
    {|
       enumi   := Enums;
       unioni  := Unions;
       recordi := Records;
    |}.
  
  Definition enum_denote (e : Enums) : Set :=
    match e with
    | regname => RegName
    end.
  
  Definition union_denote (u : Unions) : Set :=
    match u with
    end.
  
  Definition record_denote (r : Records) : Set :=
    match r with
    end.
  
  #[export] Instance typedenotekit : TypeDenoteKit typedeclkit :=
    {|
       enumt := enum_denote;
       uniont := union_denote;
       recordt := record_denote;
    |}.
  
  Definition union_constructor (u : Unions) : Set :=
    match u with
    end.
  
  Definition union_constructor_type (u : Unions) : union_constructor u -> Ty :=
    match u with
    end.
  
  #[export] Instance eqdec_enum_denote E : EqDec (enum_denote E) :=
    ltac:(destruct E; auto with typeclass_instances).
  #[export] Instance finite_enum_denote E : finite.Finite (enum_denote E) :=
    ltac:(destruct E; auto with typeclass_instances).
  #[export] Instance eqdec_union_denote U : EqDec (union_denote U) :=
    ltac:(destruct U; cbn; auto with typeclass_instances).
  #[export] Instance eqdec_union_constructor U : EqDec (union_constructor U) :=
    ltac:(destruct U; cbn; auto with typeclass_instances).
  #[export] Instance finite_union_constructor U : finite.Finite (union_constructor U) :=
    ltac:(destruct U; cbn; auto with typeclass_instances).
  #[export] Instance eqdec_record_denote R : EqDec (record_denote R) :=
    ltac:(destruct R; cbn; auto with typeclass_instances).
  
  Definition union_fold (U : unioni) : { K & Val (union_constructor_type U K) } -> uniont U :=
    match U with
    end.
  
  Definition union_unfold (U : unioni) : uniont U -> { K & Val (union_constructor_type U K) } :=
    match U with
    end.
  
  Definition record_field_type (R : recordi) : NCtx string Ty :=
    match R with
    end.
  
  Definition record_fold (R : recordi) : NamedEnv Val (record_field_type R) -> recordt R :=
    match R with
    end%exp.
  
  Definition record_unfold (R : recordi) : recordt R -> NamedEnv Val (record_field_type R) :=
    match R with
    end%env.
  
  #[export,refine] Instance typedefkit : TypeDefKit typedenotekit :=
    {| unionk           := union_constructor;
       unionk_ty        := union_constructor_type;
       recordf          := string;
       recordf_ty       := record_field_type;
       unionv_fold      := union_fold;
       unionv_unfold    := union_unfold;
       recordv_fold     := record_fold;
       recordv_unfold   := record_unfold;
    |}.
  Proof.
    - abstract (now intros [] []).
    - abstract (intros [] [[] x];
                repeat
                  match goal with
                  | x: unit     |- _ => destruct x
                  | x: prod _ _ |- _ => destruct x
                  | x: _        |- _ => progress hnf in x
                  end; auto).
    - abstract (now intros [] []).
    - abstract (intros []; now apply env.Forall_forall).
  Defined.
  
  Canonical typedeclkit.
  Canonical typedenotekit.
  Canonical typedefkit.
  
  #[export] Instance varkit : VarKit := DefaultVarKit.
  
  Section RegDeclKit.
    Inductive Reg : Ty -> Set :=.
    
    Definition 𝑹𝑬𝑮 : Ty -> Set := Reg.
    
    #[export] Instance 𝑹𝑬𝑮_eq_dec : EqDec (sigT Reg) :=
      fun x => match projT2 x with end.
    
    Local Obligation Tactic :=
      finite_from_eqdec.
    
    Program Instance 𝑹𝑬𝑮_finite : finite.Finite (sigT Reg) :=
      {|
        finite.enum := []
      |}.
  End RegDeclKit.
  
  Section MemoryModel.
    (*TODO*)
    Definition Memory :=
      Z -> Z.
  End MemoryModel.
  
  Include BaseMixin.
End UntitledBase.



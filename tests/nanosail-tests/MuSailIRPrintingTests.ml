open Nanosail.ExtBase
open OUnit2


module PP          = Nanosail.PP
module Ast         = Nanosail.Ast
module Exp         = Nanosail.MuSailIR.Exp
module Stm         = Nanosail.MuSailIR.Stm
module Ty          = Nanosail.MuSailIR.Ty
module Expressions = Nanosail.NanosailToMicrosail.Expressions
module Statements  = Nanosail.NanosailToMicrosail.Statements


(*
   NanosailToMicrosail prints the muSail IR: here, the nodes of a branch that Sail's flow typing specialises
   (Exp.Cast, Stm.DecideEquality and Stm.DecideFacts), printed for an empty program.
*)

let id = Ast.Identifier.mk

let kid_n = id "kid__n"

let render (document : PP.t Nanosail.NanosailToMicrosail.GenerationContext.t) : string =
  PP.to_string @@ Nanosail.NanosailToMicrosail.GenerationContext.generate Ast.Program.empty document

let lines (strings : string list) : string =
  String.concat ~sep:"\n" strings

let test_expression (description : string) (expression : Exp.t) (expected : string) =
  description >:: fun _ -> begin
      assert_equal ~printer:Fn.id expected (render @@ Expressions.pp_exp expression)
    end

let test_statement (description : string) (statement : Stm.t) (expected : string) =
  description >:: fun _ -> begin
      assert_equal ~printer:Fn.id expected (render @@ Statements.pp_stm statement)
    end

(* ty.bvec kid__n and ty.bvec kid__m, as functions of kid__n and kid__m *)
let step (variable : string) : Exp.cast_step =
  { variable = id variable; family = Bitvector (Size (Var (id variable))) }


let test_cast =
  "casts" >::: [
    test_expression "one step: sail_cast with the proof Heq_kid__n"
      (Cast { steps = [ step "kid__n" ]; backwards = false; operand = Variable (id "v") })
      "(sail_cast (fun kid__n => ty.bvec (kid__n)) Heq_kid__n (exp_var \"v\"))";

    test_expression "backwards: the proof is (eq_sym Heq_kid__n)"
      (Cast { steps = [ step "kid__n" ]; backwards = true; operand = Variable (id "v") })
      "(sail_cast (fun kid__n => ty.bvec (kid__n)) (eq_sym Heq_kid__n) (exp_var \"v\"))";

    test_expression "two steps: the first step is innermost"
      (Cast { steps = [ step "kid__n"; step "kid__m" ]; backwards = false; operand = Variable (id "v") })
      "(sail_cast (fun kid__m => ty.bvec (kid__m)) Heq_kid__m (sail_cast (fun kid__n => ty.bvec (kid__n)) Heq_kid__n (exp_var \"v\")))";
  ]


let test_decisions =
  let unit : Stm.t = Expression Unit
  and fails : Stm.t = Fail { typ = Unit; message = "unreachable" }
  in
  "decisions" >::: [
    test_statement "an equality: a match on PeanoNat.Nat.eq_dec, whose left case names the proof"
      (DecideEquality { variable = kid_n; value = Z.of_int 8; when_equal = unit; otherwise = fails })
      (lines [
          "(match PeanoNat.Nat.eq_dec kid__n 8 with";
          " | left Heq_kid__n => stm_exp (exp_val (ty.unit) (tt))";
          " | right _         => stm_fail (ty.unit) \"unreachable\"";
          " end)";
        ]);

    test_statement "facts: a match on sail_decide of their conjunction"
      (DecideFacts { facts = [ GreaterThan (Var kid_n, Constant (Z.of_int 4)) ]; when_true = unit; otherwise = fails })
      (lines [
          "(match sail_decide (4 <? Z.of_nat kid__n)%Z with";
          " | left Hfact => stm_exp (exp_val (ty.unit) (tt))";
          " | right _    => stm_fail (ty.unit) \"unreachable\"";
          " end)";
        ]);
  ]


let test_suite =
  "MuSailIR printing" >::: [
    test_cast;
    test_decisions;
  ]

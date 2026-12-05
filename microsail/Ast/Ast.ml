(*
   The muSail IR: what the translation from nanosail decides, before it is printed as Rocq.

     nanosail ──NanosailToMicrosail──▶ muSail IR ──Rocq──▶ .v files

   It holds Katamaran's constructs: types (Ty), values (Val), expressions (Exp) and statements (Stm), and
   the module layer: functions (Fun), foreign functions (Foreign), registers (Reg), type definitions
   (TypeDef, with their EqDec instances in EqDecPlan), all in one Program. NanosailToMicrosail.of_program makes it;
   the printer decides nothing about the program. See docs/logic-vs-printing.md, "Target architecture".
*)

module Kind              = Kind
module TypeQuantifier    = TypeQuantifier
module Numeric           = Numeric
module SumSide           = SumSide
module Comparison        = Comparison
module Signedness        = Signedness
module ConstructorFields = ConstructorFields
module Untranslated      = Untranslated
module Ty                = Ty
module Val               = Val
module Exp               = Exp
module Stm               = Stm
module Fun               = Fun
module Foreign           = Foreign
module Reg               = Reg
module TypeDef           = TypeDef
module EqDecPlan         = EqDecPlan
module Program           = Program

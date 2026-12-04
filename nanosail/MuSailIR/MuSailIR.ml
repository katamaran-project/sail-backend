(*
   The muSail IR: what the translation from nanosail decides, before it is printed as Rocq.

     nanosail ──Translation──▶ muSail IR ──NanosailToMicrosail──▶ .v files

   It holds Katamaran's constructs: types (Ty), expressions (Exp) and statements (Stm). The module layer
   is still printed straight from nanosail. See docs/logic-vs-printing.md, "Target architecture".
*)

module Ty          = Ty
module Exp         = Exp
module Stm         = Stm
module Translation = Translation

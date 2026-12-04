(*
   The muSail IR: what the translation from nanosail decides, before it is printed as Rocq.

     nanosail ──Translation──▶ muSail IR ──NanosailToMicrosail──▶ .v files

   It holds Katamaran's constructs. It starts at expressions (Exp) and statements (Stm), where calls are
   not translated yet; types and the module layer are still printed straight from nanosail. See
   docs/logic-vs-printing.md, "Target architecture".
*)

module Exp         = Exp
module Stm         = Stm
module Translation = Translation

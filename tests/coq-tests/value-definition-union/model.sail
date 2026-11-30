default Order dec

$include <prelude.sail>

union Result = {
  Success : unit,
  Code    : bits(8),
  Both    : (bits(4), bool),
}

newtype regidx = Regidx : bits(5)

let SUCCESS : Result = Success()
let CODE    : Result = Code(0x2a)
let BOTH    : Result = Both(0x3, true)
let zreg    : regidx = Regidx(0b00000)
let sp      : regidx = Regidx(0b00010)

val succeed : unit -> Result
function succeed() = SUCCESS

val stack_pointer : unit -> regidx
function stack_pointer() = sp

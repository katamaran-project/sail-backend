default Order dec

$include <prelude.sail>

let nothing   : option(bits(8)) = None()
let something : option(bits(8)) = Some(0x2a)

val get : unit -> option(bits(8))
function get() = something

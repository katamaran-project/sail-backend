default Order dec

$include <prelude.sail>


// Sail names that libraries imported by the generated Rocq also define:
// stdpp has size, Half and Empty, Stdlib's lists have In

enum size = { Byte, Word }

union amount = {
  Half  : bits(8),
  Empty : unit,
}

enum direction = { In, Out }

val bytes : size -> int
function bytes(s) = match s {
  Byte => 1,
  Word => 4,
}

val halve : bits(8) -> amount
function halve(b) = Half(b)

val is_empty : amount -> bool
function is_empty(a) = match a {
  Half(_)  => false,
  Empty()  => true,
}

val incoming : unit -> direction
function incoming() = In

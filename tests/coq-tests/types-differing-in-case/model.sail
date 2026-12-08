default Order dec

$include <prelude.sail>


// Enums, structs and unions whose names differ only in case

enum mode = { Low, High }
enum MODE = { Off, On }

struct pair = { first : bits(8), second : bits(8) }
struct PAIR = { left : bits(16), right : bits(16) }

union value = { Small : bits(8), Large : bits(32) }
union VALUE = { Nothing : unit, Full : bits(64) }

val is_high : (mode, MODE) -> bool
function is_high(m, n) = match (m, n) {
  (High, On) => true,
  _          => false,
}

val first_of : (pair, PAIR) -> bits(8)
function first_of(p, q) = p.first

val is_small : (value, VALUE) -> bool
function is_small(v, w) = match v {
  Small(_) => true,
  Large(_) => false,
}

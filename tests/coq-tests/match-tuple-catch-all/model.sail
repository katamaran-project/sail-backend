default Order dec

$include <prelude.sail>

enum color = { red, green, blue }

// a bare wildcard covers the whole tuple
val tuple_wild : (color, int) -> int
function tuple_wild(c, x) = match (c, x) { (red, y) => y, _ => 0 }

// a variable binds the whole tuple
val tuple_var : (color, int) -> int
function tuple_var(c, x) = match (c, x) { (red, y) => y, t => match t { (_, n) => n + 1 } }

// Sail turns a parameter pattern that can fail into a match on a tuple with a catch-all
val pair_red : (color, int) -> int
function pair_red(red, x) = x

default Order dec

$include <prelude.sail>

// Sail writes source locations into strings (__FILE__, __LOC__, the message of an assert
// without one, the assert of a match that is not exhaustive); the translation writes their
// paths relative to the model's root (here, this directory): model.sail, src/checks.sail, src/clauses.sail

$include "src/checks.sail"

val describe : int -> string
scattered function describe

$include "src/clauses.sail"

end describe

val file_name : unit -> string
function file_name() = __FILE__

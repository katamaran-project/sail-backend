val location : unit -> string
function location() = __LOC__

val check : bool -> unit
function check(condition) = assert(condition)

val first : int -> int
function first(n) = match n {
  0 => 1,
  1 => 2,
}

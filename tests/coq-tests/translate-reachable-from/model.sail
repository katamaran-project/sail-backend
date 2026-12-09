default Order dec

$include <prelude.sail>


enum Leone = {
  Good,
  Bad,
  Ugly
}

/* Not translated: matching against several fixed-length list patterns */
val classify : list(Leone) -> bool
function classify lst = {
  match lst {
    [| x, y |]    => true,
    [| x, y, z |] => true,
    _             => false,
  }
}

/* Calls only dead code, so it is dead too */
val classify_all : list(Leone) -> bool
function classify_all lst = classify(lst)

/* Excluded as a no-op, so what it calls is not reached through it */
val trace : list(Leone) -> unit
function trace lst = {
  let _ = classify(lst);
  ()
}

let threshold : int = 3

/* Read by nothing that is reached */
let unused_threshold : int = 5

val initial_count : unit -> int
function initial_count() = 0

/* The register's initial value keeps initial_count */
register count : int = initial_count()

val bump : int -> int
function bump(x) = x + threshold

val step : unit -> unit
function step() = {
  trace([| Good |]);
  count = bump(count)
}

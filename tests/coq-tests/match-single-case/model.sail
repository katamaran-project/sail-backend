default Order dec

$include <prelude.sail>

/*
  Matches whose first case is a variable or a wildcard, on types of every kind: that case always
  applies, so the match is a let or just the case's body, and the cases after it are never reached.
*/

union wrapper = { Wrap : bits(8) }

val wrap : bits(8) -> wrapper
function wrap(b) = match b { s => Wrap(s) }

val always_false : bits(8) -> bool
function always_false(b) = match b { _ => false }

val successor : int -> int
function successor(n) = match n { m => m + 1 }

val ignore_name : string -> int
function ignore_name(name) = match name { _ => 0 }

enum colour = { Red, Green, Blue }

val name_length : colour -> int
function name_length(c) = match c { other => 5, Red => 3 }

union shape = { Circle : int, Square : int }

val area_or_zero : shape -> int
function area_or_zero(s) = match s { _ => 0 }

val first_of : (int, bool) -> int
function first_of(pair) = match pair { p => 1 }

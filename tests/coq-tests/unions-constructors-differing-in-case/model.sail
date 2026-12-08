default Order dec

$include <prelude.sail>


// Constructors of different unions whose names differ only in case
union access = {
  Load  : bits(32),
  Store : bits(32),
}

union instruction = {
  LOAD  : bits(5),
  STORE : bits(5),
}

val is_load : access -> bool
function is_load(a) = match a {
  Load(_)  => true,
  Store(_) => false,
}

val is_store : instruction -> bool
function is_store(i) = match i {
  LOAD(_)  => false,
  STORE(_) => true,
}

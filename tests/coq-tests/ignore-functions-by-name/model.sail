default Order dec

$include <prelude.sail>

/*
   (ignore (functions low_bits)) ignores low_bits by name, on top of the
   names that ../shared-configuration.sexp ignores: the two forms add up.
   low_bits slices a bitvector with a width known only at run time,
   which generates NYI holes (see ../expected-failing/assert-flow-typing-runtime-width), so this
   test passes only if low_bits is ignored. The option translate-reachable-from
   ignores the definitions its roots do not reach in the same way.
*/

register vlenb : bits(8)

val low_bits : bits(64) -> unit
function low_bits(v) = {
  let n = unsigned(vlenb);
  assert(0 < n & n <= 64);
  let w = v[n - 1 .. 0];
  ()
}

val kept : bits(8) -> bits(8)
function kept(v) = v

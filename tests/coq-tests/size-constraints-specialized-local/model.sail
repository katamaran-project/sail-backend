default Order dec

$include <prelude.sail>

/*
   A branch in which Sail's flow typing fixes a size variable (width == 8) rebinds the variables
   in scope whose type mentions it, with a cast. A local such as data below has the Sail type
   bits(8 * 'n), but Sail's toplevel_nexps names the width of the signature 'p8_times_n, and the
   translation declares data with that name (ty.bvec kid__p8_times_n). The rebinding must use the
   declared type too: with ty.bvec (8 * kid__n), Rocq does not find data in the context.
*/

val set_top_byte : forall 'n, 'n in {1, 2, 4, 8}. (int('n), bits(8 * 'n)) -> bits(8 * 'n)
function set_top_byte(width, x) = {
  var data = sail_zeros(8 * width);
  data = x;
  if width == 8 then data[63 .. 56] = 0xff;
  data
}

val set_top_byte_of_word : bits(32) -> bits(32)
function set_top_byte_of_word(w) = set_top_byte(4, w)

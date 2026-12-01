default Order dec

$include <prelude.sail>

/*
   A boolean type bool(c) is ty.bool, whatever its constraint c: the comparison
   access_width == width has a type whose constraint compares a size that contains
   an if (access_width has type int(if 'b then 'p else 'n)). muSail booleans carry
   no constraint, and such a size has no translation.
*/

val choose_width : forall 'n 'p ('b : Bool), 'n in {1, 2, 4} & 0 < 'p <= 'n. (int('n), int('p), bool('b)) -> bool
function choose_width(width, part, split) = {
  let access_width = if split then part else width;
  let same_width = access_width == width;
  same_width
}

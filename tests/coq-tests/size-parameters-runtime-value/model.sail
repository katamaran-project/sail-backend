default Order dec

$include <prelude.sail>

/*
   A constraint that bounds a value known only at run time, 0 <= 'x < 2 ^ 'l below,
   does not make 'x a parameter of the function: Rocq has no number to pass for it,
   as a caller's argument (r, width) is a value, not a size. Only 'l, the width that
   the result type mentions, is a parameter, with the constraints over it as hypothesis:

     | int_to_bits {kid__l : nat} {H : IsTrue (0 <=? Z.of_nat kid__l)%Z} : Fun [...] (ty.bvec kid__l)

   A size that an equality relates to a parameter is one ('p == 8 * 'n, see the test
   size-constraints-hypotheses).
*/

val int_to_bits : forall 'l 'x, 'l >= 0 & 0 <= 'x < 2 ^ 'l. (implicit('l), int('x)) -> bits('l)
function int_to_bits(l, n) = get_slice_int(l, n, 0)

/* an index in a range */
val index_bits : range(0, 31) -> bits(5)
function index_bits(r) = int_to_bits(r)

/* a size of the caller that is no parameter of its own */
val width_bits : forall 'n, 0 < 'n <= 8. int('n) -> bits(32)
function width_bits(width) = int_to_bits(width)

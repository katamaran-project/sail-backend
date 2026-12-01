default Order dec

$include <prelude.sail>

/*
   A size variable that only the result type of a function mentions ('p of read below) is passed
   by name at each call:

     (read (kid__p := 16) (kid__n := 2))

   Rocq would infer it from the type the context expects, but a match on the result
   (stm_match_sum) fixes none, and neither does extend_to_64, polymorphic in the width
   of its argument. The size of 'p is computed from the equation 'p == 8 * 'n of the
   callee's constraints and the size of 'n, shown by the argument 2.
*/

val read : forall 'n 'p, 'n in {1, 2, 4} & 'p == 8 * 'n. int('n) -> option(bits('p))
function read(width) = Some(sail_zeros(8 * width))

val extend_to_64 : forall 'n, 'n <= 64. bits('n) -> bits(64)
function extend_to_64(value) = sail_zero_extend(value, 64)

register x1 : bits(64)

val load_half : unit -> unit
function load_half() = match read(2) {
  Some(value) => x1 = extend_to_64(value),
  None()      => ()
}

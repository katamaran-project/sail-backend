default Order dec

$include <prelude.sail>

/*
   Splitting into helpers (see sizes-runtime-helpers) with (enumerate-runtime-sizes load_repeatedly load_pair):
   * load_repeatedly is recursive: its helpers load_repeatedly_width_1, ... call the dispatcher load_repeatedly,
     which calls them;
   * load_pair has two parameters with sizes known only at run time: it is split on a into load_pair_a_1 and
     load_pair_a_2, and each of those is split again on b, into load_pair_a_1_b_1, load_pair_a_1_b_2, ...
*/

type word_width = {1, 2, 4, 8}
type small_width = {1, 2}

register memory : bits(64)
register x1 : bits(64)

val read_bytes : forall 'n, 0 < 'n <= 8. int('n) -> bits(8 * 'n)
function read_bytes(n) = memory[8 * n - 1 .. 0]

val load_repeatedly : (int, word_width) -> unit
function load_repeatedly(n, width) =
  if n <= 0 then ()
  else {
    x1 = sail_zero_extend(read_bytes(width), 64);
    load_repeatedly(n - 1, width)
  }

val load_pair : (small_width, small_width) -> unit
function load_pair(a, b) = x1 = sail_zero_extend(read_bytes(a) @ read_bytes(b), 64)

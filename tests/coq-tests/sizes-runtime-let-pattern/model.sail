default Order dec
$include <prelude.sail>

/*
   A let can name the size variables of the value it binds: in

     let ('n, 'bytes) = split(width);

   'bytes is a size of the let, not of the function, and is known only at run time, as an existential
   ('ex#) is. With (enumerate-runtime-sizes), the statements that depend on it are copied once per value,
   here inside each helper write_pieces_width_1, write_pieces_width_2, ..., where 'bytes divides the width.
*/

register x1 : bits(64)

val write_mem : forall 'n, 'n in {1, 2, 4, 8}. (bits(64), int('n), bits(8 * 'n)) -> bool
function write_mem(addr, width, data) = true

// an access split into 'n pieces of 'bytes bytes each
val split : forall 'width, 'width in {1, 2, 4, 8}.
  int('width) -> {'n 'bytes, 'width == 'n * 'bytes & 'bytes > 0. (int('n), int('bytes))}
function split(width) = (1, width)

val write_pieces : forall 'width, 'width in {1, 2, 4, 8}. (bits(64), int('width), bits(8 * 'width)) -> bool
function write_pieces(addr, width, data) = {
  let ('n, 'bytes) = split(width);
  var finished : bool = false;
  var ok : bool = true;
  repeat {
    ok = write_mem(addr, bytes, data[8 * bytes - 1 .. 0]);
    finished = true
  } until finished;
  ok
}

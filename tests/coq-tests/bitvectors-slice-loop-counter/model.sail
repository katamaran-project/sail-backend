default Order dec
$include <prelude.sail>

/*
   A loop that takes piece number offset, of split_width bytes, from data.
   offset is the loop counter, so its size is one that Sail creates in the loop and that the loop's function
   does not bind; the width of the slice, ((8 * (offset + 1) * split_width) - 1) - 8 * offset * split_width + 1,
   is 8 * split_width once the products of offset and split_width cancel.
   In xor_pieces, the signature names 8 * split_width ('p8_times_split_width), and the slice gets that width;
   in sum_pieces, nothing names it, and the slice's width is 8 * split_width.
*/
val xor_pieces : forall 'n 'split_width, 'n > 0 & 'split_width > 0.
  (bits(8 * 'n * 'split_width), int('n), int('split_width)) -> bits(8 * 'split_width)
function xor_pieces(data, n, split_width) = {
  var result : bits(8 * 'split_width) = sail_zeros(8 * split_width);
  var i : range(0, 'n - 1) = 0;
  var finished : bool = false;
  repeat {
    let offset = i;
    let piece = data[(8 * (offset + 1) * split_width) - 1 .. 8 * offset * split_width];
    result = xor_vec(result, piece);
    if offset == n - 1 then finished = true else i = offset + 1
  } until finished;
  result
}
termination_measure xor_pieces repeat n

val sum_pieces : forall 'n 'split_width, 'n > 0 & 'split_width > 0.
  (bits(8 * 'n * 'split_width), int('n), int('split_width)) -> int
function sum_pieces(data, n, split_width) = {
  var result : int = 0;
  var i : range(0, 'n - 1) = 0;
  var finished : bool = false;
  repeat {
    let offset = i;
    let piece = data[(8 * (offset + 1) * split_width) - 1 .. 8 * offset * split_width];
    result = result + unsigned(piece);
    if offset == n - 1 then finished = true else i = offset + 1
  } until finished;
  result
}
termination_measure sum_pieces repeat n

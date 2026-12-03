default Order dec

$include <prelude.sail>

/*
   As sail-riscv's vmem_read_addr: an access of width bytes that may cross a boundary is split into
   in_page_bytes before it and next_page_bytes after it, sizes known only at run time whose values
   depend on width (0 < 'p <= 'width). With (enumerate-runtime-sizes read_split):
   * read_split is split into helpers read_split_width_1, ..., read_split_width_8, one per value of 'width,
     at that width (read_split_width_2 returns bits(16)), and becomes a dispatcher that calls them;
   * inside each helper, in_page_bytes is enumerated, then next_page_bytes and access_width (an int(if ...))
     inside each of its copies, where Sail knows their values from in_page_bytes.
   No width with an if, and no size Rocq cannot name, is left.
*/

register split_enabled : bool

register memory : bits(64)

val read_bytes : forall 'n, 0 < 'n <= 8. (bits(64), int('n)) -> bits(8 * 'n)
function read_bytes(addr, n) = memory[8 * n - 1 .. 0]

val split_on_boundary : forall 'width, 'width in {1, 2, 4, 8}.
  (bits(64), int('width)) -> {'p 'q, 0 < 'p <= 'width & 'width == 'p + 'q. (int('p), int('q))}
function split_on_boundary(addr, width) = {
  let offset = unsigned(addr[2 .. 0]);
  if offset + width <= 8 then (width, 0)
  else {
    let in_page = 8 - offset;
    assert(0 < in_page & in_page < width);
    (in_page, width - in_page)
  }
}

val read_split : forall 'width, 'width in {1, 2, 4, 8}. (bits(64), int('width)) -> bits(8 * 'width)
function read_split(addr, width) = {
  let (in_page_bytes, next_page_bytes) = split_on_boundary(addr, width);
  var data = sail_zeros(8 * width);
  let do_split = split_enabled & next_page_bytes > 0;
  if do_split then data[8 * width - 1 .. 8 * in_page_bytes] = read_bytes(addr + in_page_bytes, next_page_bytes);
  let access_width = if do_split then in_page_bytes else width;
  data[8 * access_width - 1 .. 0] = read_bytes(addr, access_width);
  data
}

val read_word : bits(64) -> bits(32)
function read_word(addr) = read_split(addr, 4)

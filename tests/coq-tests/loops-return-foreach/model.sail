default Order dec
$include <prelude.sail>

// a return inside a foreach, counting up: the loop stops at the first bit equal to b
val first_index_of : (bits(8), bits(1)) -> option(int)
function first_index_of(x, b) = {
  foreach (i from 0 to 7) {
    if x[i] == b then return Some(i);
  };
  None()
}

// the same, counting down
val last_index_of : (bits(8), bits(1)) -> option(int)
function last_index_of(x, b) = {
  foreach (i from 7 downto 0) {
    if x[i] == b then return Some(i);
  };
  None()
}

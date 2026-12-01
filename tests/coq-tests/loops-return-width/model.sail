default Order dec
$include <prelude.sail>

// sail-riscv's lowest_index_of and highest_index_of: size-polymorphic, the result's type mentions the width
val lowest_index_of : forall 'n, 'n >= 0. (bits('n), bits(1)) -> option(range(0, 'n - 1))
function lowest_index_of(x, b) = {
  foreach (i from 0 to ('n - 1)) {
    if x[i] == b then return Some(i);
  };
  None()
}

val highest_index_of : forall 'n, 'n >= 0. (bits('n), bits(1)) -> option(range(0, 'n - 1))
function highest_index_of(x, b) = {
  foreach (i from ('n - 1) downto 0) {
    if x[i] == b then return Some(i);
  };
  None()
}


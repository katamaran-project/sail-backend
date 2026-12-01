default Order dec
$include <prelude.sail>

// a return inside an inner loop: the outer loop's helper calls the inner one's and stops when it returns
val find_pair : (int, int) -> int
function find_pair(n, target) = {
  foreach (i from 1 to n)
    foreach (j from 1 to i)
      if i * j == target then return i * 100 + j;
  -1
}

// a return in both loops, and code after the inner loop
val find_pair_or_row : (int, int) -> int
function find_pair_or_row(n, target) = {
  count : int = 0;
  foreach (i from 1 to n) {
    if i == target then return 0 - i;
    foreach (j from 1 to i) {
      if i * j == target then return i * 100 + j;
      count = count + 1
    };
    count = count + 1
  };
  count
}

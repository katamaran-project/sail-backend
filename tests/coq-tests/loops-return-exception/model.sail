default Order dec
$include <prelude.sail>

union exception = {
  Error_negative : int
}

// a loop that both returns and throws: its helper returns ty.sum (ty.sum unit int) exception,
// the return is resolved when search is translated, the exception once the program is
val search : (int, int) -> int
function search(n, target) = {
  foreach (i from 0 to n) {
    if i - target < -10 then throw(Error_negative(i));
    if i == target then return i * 2;
  };
  -1
}

val top : (int, int) -> int
function top(n, target) = {
  try search(n, target) catch {
    Error_negative(i) => 0 - i
  }
}

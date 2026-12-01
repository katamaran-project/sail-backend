default Order dec
$include <prelude.sail>

// a return inside a while loop: the loop stops at the first n that is a multiple of 7
val first_multiple_of_7 : int -> int
function first_multiple_of_7(x) = {
  n : int = x;
  while n < 1000 do {
    if tmod_int(n, 7) == 0 then return n;
    n = n + 1
  };
  -1
}

// a return inside a repeat loop, as in sail-riscv's mem_write_ea: the variables the loop assigns
// are still assigned back when the loop finishes without returning
val countdown_to : (int, int) -> int
function countdown_to(x, stop) = {
  n : int = x;
  steps : int = 0;
  repeat {
    if n == stop then return steps;
    n = n - 1;
    steps = steps + 1
  } until n <= 0;
  steps + 100
}

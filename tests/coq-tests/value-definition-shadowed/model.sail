default Order dec

$include <prelude.sail>

/*
  Local variables named x shadow the top-level x where they are in scope.
  The top-level x and the local ones have different types,
  so a reference translated to the wrong one does not type check in Rocq.
*/
let x : int = 5

union Choice = {
  Given : bits(8),
  Default : unit,
}

/* in the first arm, x is the constructor's field; in the second, the top-level x */
val in_match : Choice -> int
function in_match(c) =
  match c {
    Given(x)  => unsigned(x),
    Default() => x,
  }

/* x is the top-level x before the let, and the local x after it */
val in_block : unit -> int
function in_block() = {
  let y : int = x + 1;
  let x : bits(8) = 0x02;
  unsigned(x) + y
}

/* the loop reads the top-level x, the match binds a local x */
val in_loop : Choice -> int
function in_loop(c) = {
  var total : int = 0;
  foreach (i from 1 to 3) {
    total = total + x
  };
  match c {
    Given(x)  => total + unsigned(x),
    Default() => total,
  }
}

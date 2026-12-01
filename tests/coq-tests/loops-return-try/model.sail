default Order dec
$include <prelude.sail>

union exception = {
  Error_stop : unit
}

val step : int -> int
function step(x) = {
  if x > 100 then throw(Error_stop());
  x + 1
}

// a return inside a loop inside a try: the try's body and handler are lifted for the return,
// and the try is then handled as a Sail exception
val run : int -> int
function run(n) = {
  try {
    acc : int = 0;
    foreach (i from 0 to n) {
      acc = step(acc + i);
      if acc > 50 then return acc;
    };
    acc
  } catch {
    Error_stop() => -1
  }
}

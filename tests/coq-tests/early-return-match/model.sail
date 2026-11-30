default Order dec

$include <prelude.sail>

/*
  Early returns that Sail's early_return rewrite leaves as calls to early_return,
  which the plugin's fold_early_returns removes: the code after a statement moves
  into the branches of that statement that do not return.
*/

union Opt = {
  Value   : bits(8),
  Nothing : unit,
}

register R : int

/* A return in one arm of a match, followed by more code: that code moves into the other arm. */
val first : Opt -> bits(8)
function first(o) = {
  match o {
    Value(v)  => return v,
    Nothing() => ()
  };
  R = 1;
  0x00
}

/* Two matches with returns in a row. */
val either : (Opt, Opt) -> bits(8)
function either(a, b) = {
  match a { Value(v) => return v, Nothing() => () };
  match b { Value(v) => return v, Nothing() => () };
  0xff
}

/* An arm that binds a variable the code after the match also uses: the arm's variable is renamed. */
val shadowed : (Opt, bits(8)) -> bits(8)
function shadowed(o, v) = {
  match o {
    Value(v)  => R = unsigned(v),
    Nothing() => return 0x00
  };
  v
}

/* A return in an if inside an arm, and an arm that exits: the exiting arm does not get the code after the match. */
enum Mode = { Off, Low, High }

val level : (Mode, int) -> int
function level(m, x) = {
  match m {
    Off  => return 0,
    Low  => { if x > 10 then return 10; R = x },
    High => exit()
  };
  x
}

/* A return followed by code that never runs. */
val unreachable_rest : unit -> int
function unreachable_rest() = {
  return 4;
  R = 5;
  6
}

/* A return in the value bound by a let: the let and the code after it move into the arm that does not return. */
val bound : (Opt, bits(8)) -> bits(8)
function bound(o, v) = {
  let w : bits(8) = match o {
    Value(v)  => v,
    Nothing() => return 0x00
  };
  R = 2;
  w | v
}

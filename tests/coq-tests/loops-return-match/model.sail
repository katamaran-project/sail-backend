default Order dec
$include <prelude.sail>

enum Match = { NoMatch, PartialMatch, FullMatch }

register checks : int

val match_entry : (int, int) -> Match
function match_entry(entry, address) =
  if entry == address then FullMatch
  else if entry + 1 == address then PartialMatch
  else NoMatch

// the shape of sail-riscv's pmpCheck: returns in some arms of a match inside a foreach,
// code after the match in the loop's body, and code after the loop
val check : (int, bool) -> option(int)
function check(address, privileged) = {
  if address < 0 then return None();
  foreach (i from 0 to 15) {
    match match_entry(i, address) {
      NoMatch      => (),
      PartialMatch => return Some(i),
      FullMatch    => if privileged then return None() else return Some(100 + i),
    };
    checks = checks + 1
  };
  if privileged then None() else Some(-1)
}

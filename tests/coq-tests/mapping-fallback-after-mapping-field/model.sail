default Order dec

$include <prelude.sail>
$include <option.sail>

/*
  A decoder whose last case, Illegal(s) <-> s, takes any bits, and comes right after a case that
  decodes a field with another mapping (encdec_op). Sail splits the decoder at each case with a
  mapping in its pattern, so the last case ends up alone in a match with a single case:

    match head_exp# { s => Illegal(s) }

  Without a case that can fail, Sail does not turn that match into an if, as it does for the others.
*/

enum op = { Plus, Minus }

mapping encdec_op : op <-> bits(2) = {
  Plus  <-> 0b00,
  Minus <-> 0b01
}

union instr = {
  Plain   : bits(3),
  WithOp  : (op, bits(3)),
  Illegal : bits(8)
}

mapping encdec : instr <-> bits(8) = {
  Plain(r)     <-> 0b11111 @ r,
  WithOp(o, r) <-> 0b100 @ encdec_op(o) @ r,
  Illegal(s)   <-> s
}

val decode : bits(8) -> instr
function decode(b) = encdec(b)

val is_encoding : bits(8) -> bool
function is_encoding(b) = encdec_backwards_matches(b)

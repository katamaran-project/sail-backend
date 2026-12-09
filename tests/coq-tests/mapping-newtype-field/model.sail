default Order dec

$include <prelude.sail>
$include <option.sail>

/*
  A register index as a newtype, with a mapping to its bits that has a single case:

    mapping encdec_reg : regidx <-> bits(3) = { Regidx(r) <-> r }

  Backwards, that case takes any bits, so Sail makes encdec_reg_backwards a match with a single
  case (match arg# { r => Regidx(r) }), and encdec_reg_backwards_matches one whose case is
  r => true. A decoder that uses the mapping for its register fields calls both.
*/

newtype regidx = Regidx : bits(3)

mapping encdec_reg : regidx <-> bits(3) = { Regidx(r) <-> r }

union instr = {
  Move    : (regidx, regidx),
  Illegal : bits(8)
}

mapping encdec : instr <-> bits(8) = {
  Move(rd, rs) <-> 0b10 @ encdec_reg(rd) @ encdec_reg(rs),
  Illegal(s)   <-> s
}

val decode : bits(8) -> instr
function decode(b) = encdec(b)

val register_index : bits(3) -> regidx
function register_index(b) = encdec_reg(b)

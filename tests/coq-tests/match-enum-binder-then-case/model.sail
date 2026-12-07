default Order dec

$include <prelude.sail>

/*
   A named binder in a position that a later clause matches against a case of the enum
   (Atomic(op, _, Data), then Atomic(OpSwap, _, Shadow)): every case binds the value
   to the binder's name.
*/

enum Op = { OpSwap, OpAdd, OpXor }

enum Payload = { Data, Shadow }

union Access = {
  Atomic : (Op, bool, Payload),
  Fetch : unit,
}

union Pair = {
  Both : (Op, Payload, Payload),
  Neither : unit,
}

val allowed : Op -> bool
function allowed(op) = match op {
  OpSwap => true,
  _ => false,
}

// the binder op is used by its clause, then OpSwap names a case of the same position
val check : Access -> bool
function check(access) = match access {
  Fetch() => true,
  Atomic(op, _, Data) => allowed(op),
  Atomic(OpSwap, _, Shadow) => true,
  Atomic(_, _, _) => false,
}

// the same in a tuple, without a constructor
val weight : (Op, Payload) -> int
function weight(op, payload) = match (op, payload) {
  (o, Data) => if allowed(o) then 1 else 2,
  (OpAdd, Shadow) => 3,
  (_, _) => 4,
}

// a binder after a case, in front of positions of another enum: it fills only the gaps the earlier clauses leave
val both : Pair -> bool
function both(pair) = match pair {
  Neither() => true,
  Both(op, Data, Data) => allowed(op),
  Both(OpSwap, Shadow, Shadow) => true,
  Both(op, Shadow, Shadow) => allowed(op),
  Both(_, _, _) => false,
}

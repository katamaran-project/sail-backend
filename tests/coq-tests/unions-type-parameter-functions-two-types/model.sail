default Order dec

$include <prelude.sail>

/*
  A function polymorphic in a union's type parameter, with its signature inline, used at two types:
  one copy per type, with a suffix, and each call goes to the copy at its type.
  The copies are type-checked without 'a in scope, so the annotation Access('a) of the parameter pattern
  becomes Access(payload) in one copy and Access(bool) in the other.
*/
enum payload = { Data, Other }

union Access('a : Type) = {
  Load  : 'a,
  Store : 'a,
  Fetch : unit,
}

function is_load forall ('a : Type) . (access : Access('a)) -> bool =
  match access {
    Load(_) => true,
    _       => false,
  }

val check_payload : Access(payload) -> bool
function check_payload(access) = is_load(access)

val check_bool : Access(bool) -> bool
function check_bool(access) = is_load(access)

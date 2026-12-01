default Order dec

$include <prelude.sail>

/*
  Functions polymorphic in a union's type parameter, with their signature inline, used at three types:
  their calls are inlined. The inlined body is type-checked in the caller, where 'a is not in scope, so
  the annotations Access('a) in the parameter pattern and in the body become the type of the call.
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

// the annotation that mentions 'a is in the body
function is_store forall ('a : Type) . (access : Access('a)) -> bool = {
  let a : Access('a) = access;
  match a {
    Store(_) => true,
    _        => false,
  }
}

val check_payload : Access(payload) -> bool
function check_payload(access) = is_load(access) | is_store(access)

val check_bool : Access(bool) -> bool
function check_bool(access) = is_load(access) | is_store(access)

val check_int : Access(int) -> bool
function check_int(access) = is_load(access) | is_store(access)

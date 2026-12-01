default Order dec

$include <prelude.sail>

/*
  With (polymorphic-function-max-copies 3), a function polymorphic in a union's type parameter
  that is called at three types gets a copy per type instead of having its calls inlined
  (the default, 2, would inline them).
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

val check_int : Access(int) -> bool
function check_int(access) = is_load(access)

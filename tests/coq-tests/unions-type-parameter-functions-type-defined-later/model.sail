default Order dec

$include <prelude.sail>

/*
  As in sail-riscv: the function polymorphic in the union's type parameter (core/types.sail)
  comes before the type it is called at (mem_payload, core/vmem_types.sail).
  Its copy at Access(payload) is translated after payload is defined, not in place of the function:
  there, payload would not be translated yet ("unknown type payload").
*/
union Access('a : Type) = {
  Load  : 'a,
  Store : 'a,
  Fetch : unit,
}

function is_load_store forall ('a : Type) . (access : Access('a)) -> bool =
  match access {
    Load(_)  => true,
    Store(_) => true,
    Fetch(_) => false,
  }

enum payload = { Data, Other }

val check : Access(payload) -> bool
function check(access) = is_load_store(access)

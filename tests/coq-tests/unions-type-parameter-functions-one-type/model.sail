default Order dec

$include <prelude.sail>

/*
  Functions polymorphic in a union's type parameter, with their signature inline, as in sail-riscv:

    function is_load_store forall ('a : Type) . (access : MemoryAccessType('a)) -> bool = ...

  Their parameter pattern is annotated with Access('a). They are used at one type, Access(payload),
  so each gets one copy at that type that keeps its name. The copy is type-checked without 'a in scope,
  so the annotation must become Access(payload); before, the copy failed, the function was skipped
  and its callers called a function that had no definition.
*/
enum payload = { Data, Other }
enum cacheop = { Flush, Prefetch }

union Access('a : Type) = {
  Load      : 'a,
  Store     : 'a,
  LoadStore : (bool, 'a),
  Fetch     : unit,
  Cache     : cacheop,
}

function is_load_store forall ('a : Type) . (access : Access('a)) -> bool =
  match access {
    Load(_)      => true,
    Store(_)     => true,
    LoadStore(_) => true,
    Fetch(_)     => false,
    Cache(_)     => true,
  }

// a nested constructor pattern and a wildcard
function is_prefetch forall ('a : Type) . (access : Access('a)) -> bool =
  match access {
    Cache(Prefetch) => true,
    _               => false,
  }

// the annotation that mentions 'a is in the body
function is_store forall ('a : Type) . (access : Access('a)) -> bool = {
  let a : Access('a) = access;
  match a {
    Store(_) => true,
    _        => false,
  }
}

val check : Access(payload) -> bool
function check(access) = is_load_store(access) & not_bool(is_prefetch(access)) | is_store(access)

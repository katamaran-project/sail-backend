default Order dec

$include <prelude.sail>

/*
   A register whose type is a vector, vector(4, T), becomes one register per element,
   cfgs__0 to cfgs__3, of type T. A read or write with an index that is a literal goes
   to the element's register; one with an index known only at run time calls a function
   that matches on the index, read_cfgs or write_cfgs.
*/

register cfgs  : vector(4, bits(8))
register addrs : vector(4, bits(32)) = vector_init(0x00000000)

val get_third : unit -> bits(8)
function get_third() = cfgs[2]

val set_third : bits(8) -> unit
function set_third(v) = cfgs[2] = v

val get_cfg : range(0, 3) -> bits(8)
function get_cfg(i) = cfgs[i]

val set_cfg : (range(0, 3), bits(8)) -> unit
function set_cfg(i, v) = cfgs[i] = v

val or_cfg : (range(0, 3), bits(8)) -> unit
function or_cfg(i, v) = cfgs[i] = cfgs[i] | v

val clear_all : unit -> unit
function clear_all() = {
  foreach (i from 0 to 3) {
    cfgs[i] = 0x00;
    addrs[i] = 0x00000000
  }
}

val next_addr : range(0, 2) -> bits(32)
function next_addr(i) = addrs[i + 1]

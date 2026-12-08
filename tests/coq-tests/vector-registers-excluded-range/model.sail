default Order dec

$include <prelude.sail>

/*
   The register cfgs becomes cfgs__0 to cfgs__3 (see vector-registers), and the configuration
   excludes cfgs__2 and cfgs__3 with the range cfgs__2..3: they are left out of Reg, a read of
   them is an unconstrained value, and a write a no-op. cfgs__0 and cfgs__1 stay.
*/

register cfgs : vector(4, bits(8))

val get_cfg : range(0, 3) -> bits(8)
function get_cfg(i) = cfgs[i]

val set_cfg : (range(0, 3), bits(8)) -> unit
function set_cfg(i, v) = cfgs[i] = v

val get_last : unit -> bits(8)
function get_last() = cfgs[3]

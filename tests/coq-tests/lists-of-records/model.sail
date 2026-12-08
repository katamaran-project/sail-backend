default Order dec

$include <prelude.sail>


struct region = {
  base : bits(32),
  size : bits(32),
}

register regions : list(region) = [||]

val add_region : region -> unit
function add_region(r) = {
  regions = r :: regions
}

val get_regions : unit -> list(region)
function get_regions() = {
  regions
}

default Order dec
$include <prelude.sail>

/*
   A size known only at run time, such as the width of sail-riscv's LOAD instruction (a field of type
   {1, 2, 4, 8}), is an existential that Rocq cannot name. With (enumerate-runtime-sizes execute_LOAD execute_STORE transform),
   the listed functions only are split into helpers, one per value of the size (see sizes-runtime-enumerated).
   The names are those of the Sail functions: execute_LOAD is the clause execute LOAD, which Sail splits
   off as a function of its own. (Leaving out a function is tested in RuntimeSizesTests.ml: an existential
   size left in a function gives a name with a # that Rocq does not accept.)
*/

type word_width = {1, 2, 4, 8}

register x1 : bits(64)

val read_mem : forall 'n, 'n in {1, 2, 4, 8}. (bits(64), int('n)) -> bits(8 * 'n)
function read_mem(addr, width) = sail_zeros(8 * width)

val write_mem : forall 'n, 'n in {1, 2, 4, 8}. (bits(64), int('n), bits(8 * 'n)) -> bool
function write_mem(addr, width, data) = true

scattered union instruction
union clause instruction = LOAD : (bits(12), word_width)
union clause instruction = STORE : (bits(12), word_width)

val execute : instruction -> bool
scattered function execute

// as sail-riscv's execute LOAD: the width is a field of the instruction, of type {1, 2, 4, 8}
function clause execute LOAD(imm, width) = {
  let addr : bits(64) = sail_sign_extend(imm, 64);
  let value = read_mem(addr, width);
  x1 = sail_zero_extend(value, 64);
  true
}

// as sail-riscv's execute STORE: a let whose type mentions the width
function clause execute STORE(imm, width) = {
  let addr : bits(64) = sail_sign_extend(imm, 64);
  let data = x1[width * 8 - 1 .. 0];
  write_mem(addr, width, data)
}
end execute

// as sail-riscv's pm_transform_VA: a parameter of type {0, 7, 16}
val transform : (bits(64), {0, 7, 16}) -> bits(64)
function transform(address, pmlen) = sail_sign_extend(address[63 - pmlen .. 0], 64)

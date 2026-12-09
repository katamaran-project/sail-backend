# CHERIoT translation: design

The choices behind the CHERIoT translation, and why each keeps the µSail model faithful enough to prove things about.
Configuration options are described in [`docs/usage.md`](../../../docs/usage.md); the case study's choices are all in its [`configuration.sexp`](../configuration.sexp).

## Scope

- **The core only**: RV32I/E, M, Zicsr, C (compressed, with the compressed hints), bit manipulation (Zba, Zbb, Zbc, Zbs, Zbkb, Zbkx), the CHERIoT capability instructions and their compressed forms, and the decoders' fallbacks for illegal or reserved encodings (147 `execute` clauses).
  - These are the instructions that cheriot-sail's build includes: the model's sources are its `Makefile`'s `SAIL_SRCS`, so nothing else is decoded or executed.
  - The fallbacks (`ILLEGAL`, `C_ILLEGAL`, `FENCE_RESERVED`, `FENCEI_RESERVED`, `NOT_CAPMODE`, `NOT_C_CAPMODE`) are always reachable: they raise the illegal-instruction trap.
  - Out: vector.
- **The scope is computed, not listed**: `(translate-reachable-from step fetch ext_decode encdec_backwards init_model)` ([usage](../../../docs/usage.md#translating-only-what-is-reachable)).
  - In scope: what these roots and the registers reach in Sail's call graph after the rewrites, without going through an excluded definition.
  - Left out: what they do not reach, such as assembly printing, the encoders (`encdec_forwards`), most of the accessors Sail generates for each bitfield, and vector and virtual-memory code.
  - Types are never left out: an unused type is harmless.
- **Compressed instructions** expand to a 32-bit instruction: `execute(C_ADDI(nzi, rsd)) = execute(ITYPE(sign_extend(nzi), rsd, rsd, RISCV_ADDI))`.
  - Sail's rewrites turn `execute` of a known constructor into a call to that clause (`execute_ITYPE`), so there is no recursion through `execute`.
  - C is always on: `sys_enable_rvc()` (`misa.C` at reset, `legalize_misa`) is the value `true` ([platform settings](#platform-settings)).
  - `ext_decode_compressed` tries CHERIoT's compressed decoder first, which takes the encodings of `C_JAL`, `C_JR`, `C_JALR` (as `C_CJAL`, `C_CJR`, `C_CJALR`): these three are translated but never decoded.
    `C_J` has no CHERIoT form and executes `RISCV_JAL`, which is reachable only that way (the 32-bit `JAL` encoding decodes as `CJAL`).
  - The RV64-only `C_LD`, `C_SD`, `C_LDSP`, `C_SDSP`, `C_ADDIW`, `C_ADDW`, `C_SUBW` are translated too; their `encdec_compressed` clauses need `sizeof(xlen) == 64`, so on RV32 none decodes.
- **No virtual memory.** CHERIoT has no S-mode, so `satp` is never written and Sv32 translation is dead code.
  - `translate32`, `translationException`: failures (unreachable while `satp`'s reset mode is 0, which a proof must assume).
  - `flush_TLB`, `init_vmem`: no-ops (the TLB caches page-table entries; there are none).
  - The register `tlb32` and the types `TLB_Entry`, `TLB32_Entry` are left out.
- **Bit manipulation (Zb\*)** as cheriot-sail's `Makefile` builds it (`SAIL_DEFAULT_INST`): Zba, Zbb, Zbc, Zbs, Zbkb, Zbkx.
  - `haveZb*()` are `true` in CHERIoT's Sail (`riscv_sys_regs.sail`): translated as they are, not value exclusions.
  - The RV64-only `RISCV_SLLIUW`, `ZBA_RTYPEUW`, `RISCV_RORIW`, `ZBB_RTYPEW`, `RISCV_CLZW`, `RISCV_CTZW`, `RISCV_CPOPW`, `ZBKB_PACKW` are translated too; their `encdec` clauses need `sizeof(xlen) == 64`, so on RV32 none decodes.
  - Their loops (`CLZ`, `CTZ`, `CPOP`, `ORC.B`, `REV8`, `CLMUL*`, `ZIP`, `UNZIP`, `BREV8`, `XPERM*`, and `reverse_bits_in_byte`) are helper functions (below).
- **PMP absent**: `sys_pmp_count` is `0`, a configuration the model allows (`init_pmp` asserts 0, 16 or 64).
  ```sail
  function pmp_mem_read(t, p, paddr, width, aq, rl, res, meta) =   // sail-riscv's riscv_mem.sail
    if   sys_pmp_count() == 0                                     // excluded as the value 0
    then checked_mem_read(t, paddr, width, aq, rl, res, meta)
    else match pmpCheck(paddr, width, t, p) { ... }               // unreachable: pmpCheck is a failure
  ```
  - `pmpCheck` and the PMP CSR accessors: failures. `pmp_mem_read`/`write` skip `pmpCheck` when the count is 0,
    and `is_CSR_defined` refuses the PMP CSRs (0x3A0–0x3EF) unless `sys_pmp_count() > idx`.
  - `init_pmp`: no-op. The registers `pmpcfg_n`, `pmpaddr_n`: left out of `Reg`.
  - Exact for a CHERIoT without PMP. Removing the PMP exclusions from `configuration.sexp` turns PMP back on.
- **Printing and tracing are excluded**, together with their uses (below).

## Platform settings

Sail's platform settings are externs (`sys_enable_*`, `plat_*`, `sys_pmp_count`): each emulator answers them from its configuration.
Translated as-is they are unconstrained foreign functions, so every call may return any value.

- **The rule**: a setting that CHERIoT's configuration fixes is a value exclusion with CHERIoT's value; a setting it leaves open stays unconstrained.
  - Why: a proof is about the platform being verified, CHERIoT, not about every platform the model allows; the same mechanism as `sys_pmp_count` (value exclusions, [scope](#scope)).
  - Why not more: a value CHERIoT does not fix (the simulator's memory map, say) would let a proof rely on what the hardware does not promise; unconstrained is the weakest assumption.
  - What counts as fixed: a source in cheriot-sail (its ISA document, its build, its changes to sail-riscv), cited next to the value in `configuration.sexp`.
- **Fixed** (value exclusions, `as-value` in `configuration.sexp`):

  | setting | value | why (cheriot-sail) |
  |---|---|---|
  | `sys_enable_rvc` | `true` | the ISA: C is "required ... and always enabled in misa" (`archdoc/chap-cheri-riscv.tex`) |
  | `plat_enable_misaligned_access` | `true` | CHERIoT's sail-riscv makes it the emulator's default (`c_emulator/riscv_platform_impl.c`) |
  | `sys_enable_fdext`, `sys_enable_zfinx` | `false` | the build leaves out the F/D instructions and registers (`Makefile`); otherwise `misa.F` would announce them |
  | `sys_enable_vext` | `false` | the build has no vector instructions (`Makefile`); otherwise `misa.V` would announce them |
  | `sys_pmp_count` | `0` | PMP absent (above); CHERIoT makes PMP optional |

- **Unconstrained otherwise** (each call any value): settings that CHERIoT leaves to the platform.
  - `sys_enable_writable_misa`: the ISA keeps `misa.C` on, but CHERIoT's Sail allows a writable `misa` (`ext_veto_disable_C`, `min_instruction_bytes`).
  - `sys_enable_writable_fiom`: only `menvcfg` uses it, which needs U-mode (absent).
  - `plat_mtval_has_illegal_inst_bits`: sail-riscv's default, not set by CHERIoT.
  - The memory map (`plat_ram_base`, `plat_rom_*`, `plat_clint_*`, `plat_uart_*`): sail-riscv's defaults; a CHERIoT board defines its own.
- Not settings, so unconstrained: memory, tags, `get_16_random_bits`, `elf_tohost`, console output.

## Loops are helper functions

- A loop (`foreach`, `while`, `repeat`) is a recursive helper function, called where the loop was ([usage](../../../docs/usage.md#loops)); it is not unrolled.
  ```coq
  | execute_RISCV_CLZ_loop : Fun ["i" ∷ ty.int; "жbound0" ∷ ty.int; "rs1_val" ∷ ty.bvec 32; "done" ∷ ty.bool; "result" ∷ ty.int] (ty.prod ty.bool ty.int)
  ```
  - Parameters: the loop variable, the bound, the variables the body reads and those it assigns; result: the assigned ones, assigned back at the call.
- Why:
  - a place for the loop invariant: the helper gets one contract, proved once by induction over its recursive call;
  - no path blow-up: symbolic execution of the caller uses that contract at the call instead of running the iterations (an unrolled `CLZ` has 32 branching iterations).
- Slices and updates at run-time indices in the bodies (`result[i + 7 .. i] = ...` in `REV8`) are foreign calls with a semantics (`vector_subrange`, `vector_update_subrange`, `vector_update`).

## Caught exceptions are values

- µSail has no exceptions. An exception that a `try` catches is a value; every other `throw` is `stm_fail` ([usage](../../../docs/usage.md#exceptions)).
- The core's only `try` is in `try_execute` (`riscv_step.sail`, called by `step`); it catches `Error_not_rv32e_register()` and rethrows the rest.
  ```sail
  function try_execute (x : ast) -> Retired = {
    try { execute(x) } catch {
      Error_not_rv32e_register() => { handle_illegal(); RETIRE_FAIL },
      e => throw e
    }
  }
  ```
  - `rX`, `wX`, `rC`, `wC` throw it for a register >= 16 (RV32E); Sail traps illegal.
- **Raising functions** return `ty.sum τ (ty.union Uexception)`: the four register accessors, their `_bits` wrappers, `ext_data_get_addr`, 121 of the 147 `execute_*` clauses (those that access a register), and `execute`: 131 functions.
  ```coq
  | wX : Fun ["r" ∷ ty.int; "in_v" ∷ ty.bvec 32] (ty.sum ty.unit (ty.union Uexception))
  ```
  - After each call to one, `inr e` returns `inr e`, so the rest of the instruction is skipped, as in Sail.
    What came before stays: a load into x16 has read memory when `wX` raises.
  - `try_execute` keeps its type: on `inr Error_not_rv32e_register` it runs `handle_illegal`.
- **Failures, as in Sail**: `Error_not_implemented` and `Error_internal_error` are never caught; their `throw`s, and `try_execute`'s rethrow, are `stm_fail`. In Sail the run ends there too.
- Why only caught exceptions: functions no `try` reaches keep their types and bodies, so their contracts and symbolic execution are unchanged; the others pay one `stm_match_sum` per raising call.
- No assumption about register numbers is left: an encoding with a register >= 16 traps illegal, as in Sail, so a proof need not exclude it.
- Validation: the `trap-rv32e-*` cases and every 16-bit parcel (the compressed ones naming x16-x31 included) agree with Sail ([validation](../../../validation/docs/validate.md)).

## Undefined values are unconstrained

- A Sail `undefined` (an `undefined_<type>()` call after Sail's rewrites) means "any value". It must become an *unconstrained* value: a proof holds for every value.
- Never a fixed default: a default would let a proof rely on a value the hardware does not promise.
- The mechanism is µSail's foreign call to `unconstrained σ`, whose semantics allows every value of σ:
  ```coq
  | unconstrained (σ : Ty) {inhabitant : Unconstrained σ} : FunX ctx.nil σ
  stm_foreign (unconstrained ty.bool) env.nil
  ```
- The same mechanism serves unconstrained externs and excluded definitions (below).
- `undefined_*` is ignored: after the rewrites, no in-scope code calls one.
  One that did would be a call to a missing function, which Rocq rejects; it should then be excluded as `unconstrained` by name, so that each call is `stm_foreign (unconstrained τ)` (test `undefined-as-unconstrained`).

## No monomorphisation

- A function polymorphic in a width (or a type) is **one** `Fun` constructor with the widths as implicit `nat` arguments, and one definition for all widths.
  ```sail
  val sign_extend : forall 'n 'm, 'm >= 'n. (implicit('m), bits('n)) -> bits('m)
  ```
  ```coq
  | sign_extend {kid__n : nat} {kid__m : nat} : Fun ["m" ∷ ty.int; "v" ∷ ty.bvec (kid__n)] (ty.bvec (kid__m))
  Definition fun_sign_extend {kid__n : nat} {kid__m : nat} : Stm [...] (ty.bvec (kid__m)) := ...
  ```
- Rocq infers the widths at each call.
- Why: one contract and one proof cover all widths.
  Katamaran's hand-written RiscvPmp model does the same (`mem_read (bytes : nat)`, proved once with `vm_reflexivity`).
  Monomorphisation (one copy per width) would need one contract and one proof per copy.
- An update whose high index is not known takes its length from the new value's width: `[bv with ('n - 1) .. 0 = zeros()]` is `bop.update_vector_subrange 0 kid__n`, its side condition proved from the function's hypothesis (`align_down`).
- Not translated yet:
  - an extension or truncation of a bitvector of variable width is a foreign call (`uop.zext` would need a proof of `n <= m`);
  - a width that divides a size variable is a hole (`NYI`).

## Constraints on widths are implicit hypotheses

```sail
val htif_store : forall 'n 'p8_times_n, 0 < 'n <= 8 & 'p8_times_n == 8 * 'n.   // after Sail's rewrites
  (xlenbits, int('n), bits('p8_times_n)) -> MemoryOpResult(bool)
```
```coq
| htif_store {kid__p8_times_n : nat} {kid__n : nat}
    {H : IsTrue ((0 <? Z.of_nat kid__n) && (Z.of_nat kid__n <=? 8) && (Z.of_nat kid__p8_times_n =? 8 * Z.of_nat kid__n))%Z}
    : Fun ["paddr" ∷ ty.bvec 32; "width" ∷ ty.int; "data" ∷ ty.bvec kid__p8_times_n] (ty.union Umemoryopresult_bool)
```
- **Which constraints**: the conjuncts of the function's quantifier that mention a width parameter.
  - Their other size variables become parameters too (`kid__n` above, which only `int('n)` mentions); repeated until nothing changes.
  - One hypothesis `H` per function: Katamaran's `IsTrue` of the conjuncts as a boolean over `Z` (`Z.of_nat` of each parameter), so that Sail's integer semantics (subtraction) is kept.
  - A conjunct Rocq cannot express (a boolean variable, an `App`) is left out: weaker, so sound; a body that needs it fails in Rocq.
  - The `Fun` constructor, the definition `fun_f` and the `FunDef` case (`@f kid__p8_times_n kid__n H => @fun_f kid__p8_times_n kid__n H`) take the same parameters.
- **Discharging them**: by Rocq's type class search, as for Katamaran's own `IsTrue` side conditions (`uop.vector_subrange`):
  - at concrete widths, Katamaran's hint computes the boolean;
  - otherwise, a hint in `machine.v` (`sail_constraint`) turns the `IsTrue` hypotheses in scope (the caller's own `H`, branch facts) into arithmetic and calls `lia`.
  - The same hint proves the side conditions in the body: a slice `data[15 .. 0]` needs `IsTrue (0 + 16 <=? kid__p8_times_n)`.
- **Parameters Rocq cannot infer** (those only the constraints relate to the types) are passed by name, from the argument of type `int('n)`:
  ```coq
  stm_call (htif_store (kid__n := 4)) [paddr; exp_int 4; data]
  ```
- **Branch facts** (Sail's flow typing): in a branch where Sail's constraints fix a size variable (`width == 4` gives `'n == 4`, so `'p8_times_n == 32`):
  - the branch is translated with the variable replaced by its value;
  - a Rocq match on `Nat.eq_dec` gives the equality, and each variable whose type mentions it is rebound with a cast;
  - the other arm is unreachable (Sail's typing guarantees `width = n`): `stm_fail`.
  ```coq
  stm_if (exp_var "width" = exp_int 4)
    (match Nat.eq_dec kid__p8_times_n 32 with
     | left H1 => stm_let "data" (ty.bvec 32) (stm_exp (sail_cast (fun k => ty.bvec k) H1 (exp_var "data"))) ...
     | right _ => stm_fail _ "unreachable: Sail's typing fixes kid__p8_times_n = 32 here"
     end) ...
  ```
  - A branch fact that fixes no value (`'n <= 8` in `mmio_write`, before calling `htif_store`) is decided the same way, with `sail_decide : {IsTrue b} + {~ IsTrue b}`; the `lia` hint uses it.
  - Both branches of an `if` are considered; only the size variables of the variables in scope (not Sail's existentials) go to Sail's solver.
  - `fundef_bindfree` case-splits on these decisions before `vm_compute`.
- **Dead branches**: a branch whose constraints Sail proves contradictory (`if 32 >= 64 then mem_write_value(paddr, 8, rs2_val)` in `execute_STORE`) is `stm_fail` ("unreachable"): Sail typed it under `false`, and in Rocq the callee's false hypothesis made type class search run for over 15 minutes.
- **Size variables only an `int('n)` parameter shows**: one that a type in the body mentions becomes a parameter (passed by name, from that argument).
  One that only an equation `'p == c * 'n` relates to the types is passed as `'p / c` (or `X` when the argument shows `'p` as `c * X`); the hint rewrites `Z.of_nat (a / b)` and solves with `Z.div_mod_to_equations; lia`.
- **Widths Sail proves equal to a size variable**: a let-bound width such as `8 * ('p8_times_n / 8)` (`read_ram`) or `8 * 'n` is replaced by the size variable (`'p8_times_n`) when Sail's solver proves them equal under the constraints; Rocq could not identify them otherwise.
- **Not changed**: the `ForeignKit` (externs need no hypotheses; their semantics is total), and explicit `monomorphize` (monomorphs are closed).
- Why: one definition and one contract for all widths, as RiscvPmp's `{H : restrict_bytes bytes}`; the hypotheses are exactly what Sail's type checker assumed.
- Sail's constraints on the widths become implicit hypotheses (below).
- A union with a type parameter becomes one monomorphic copy per *closed* type argument it is used at (`MemoryOpResult_bool`), or a width family (below).
- The `monomorphize` option still exists but is not used here.

## Unions at a width: families indexed by `nat`

```sail
val mem_read : forall 'n 'p8_times_n, ... . (..., int('n), ...) -> MemoryOpResult(bits('p8_times_n))
```
```coq
Inductive MemoryOpResult_bits (kid__n : nat) : Set :=
  | MemValue_bits : bv kid__n -> MemoryOpResult_bits kid__n
  | MemException_bits : ExceptionType -> MemoryOpResult_bits kid__n.
| Umemoryopresult_bits (kid__n : nat)                          (* in Unions *)
ty.union (Umemoryopresult_bits kid__p8_times_n)               (* the type of mem_read's result *)
```
- A union used at a type with one bitvector of open width is one family indexed by that width, as RiscvPmp's `memory_op_result (bytes : nat)`.
  - The shape is the type argument with the width as the index: `bits('n)`, `(bits('n), mem_meta)` (two families of `MemoryOpResult`).
  - Its uses at closed widths (`MemoryOpResult(bits(32))`) are the family at that width, so a size-polymorphic callee and its callers agree on the type.
  - Its uses at other types stay copies (`MemoryOpResult_bool`).
- In Rocq: the family's constructors take the width implicitly; `exp_union` and union matches give the tag as `(Umemoryopresult_bits _)`, and Rocq infers the width from the value's type.
- `Unions` gets an EqDec instance by injection into `N * nat`; the family itself uses `Derive EqDec`.
- A tuple match whose union or sum column has nested patterns (`(Read(Data), None())` in `phys_mem_read`) matches that column first, one case per constructor, then the fields with the other columns.

## Functions polymorphic in a type over a union

- `MemoryOpResult_add_meta`, `MemoryOpResult_drop_meta : forall ('t : Type). MemoryOpResult(('t, bool)) -> MemoryOpResult('t)`: Katamaran's unions cannot be indexed by a `Ty` (`Ty` is built over the unions), so such a function cannot be one definition.
- The user's rule:
  - used at one or two types (a width family's shape counts as one): one copy per type, type-checked again by Sail; a single copy keeps the function's name;
  - used at more types: inlined at each call (the body, type-checked again at the call).
- CHERIoT: each has one call, at `'t = bits(8 * 'n)`, so one copy each, size-polymorphic like any other function:
  ```coq
  | MemoryOpResult_drop_meta {kid__n : nat} : Fun ["r" ∷ ty.union (Umemoryopresult_bits_bool kid__n)] (ty.union (Umemoryopresult_bits kid__n))
  ```

## Externs: µSail operations or foreign functions

- A Sail extern (a `val` with a binding and no body) becomes:
  - a **µSail operation** when one matches and the widths are known (`shiftl` → `bop.shiftl`, `sub_vec` → `bop.bvsub`, `get_slice_int` → `uop.get_slice_int`, ...);
  - otherwise a **foreign function**: a `FunX` constructor with the extern's signature (implicit widths) and a `stm_foreign` call.
- Foreign semantics (`ForeignCall`) never fails and never changes registers; `pure` externs leave memory unchanged.
- The result is a Rocq term for Sail's arithmetic externs (`emod_int`, `pow2`, `count_leading_zeros`, ...), and unconstrained otherwise (memory, tags, platform settings CHERIoT leaves open):
  ```coq
  | plat_ram_base : FunX ["arg1" ∷ ty.unit] (ty.bvec 32)     (* any value: not a fixed constant *)
  | @emod_int => fun args res => γ' = γ /\ μ' = μ /\ res = inr (semantics_emod_int ...)
  ```
- Why sound: unconstrained is the weakest assumption; a term is given only where Sail's library fixes the meaning.

## Policy exclusions

Code that in-scope code reaches but the core does not want is removed **together with its uses** (the `exclude` forms in `configuration.sexp`).
`translate-reachable-from` does not follow calls into an excluded definition, so what only it reaches leaves the scope.

| policy | a use becomes | used for | why sound |
|---|---|---|---|
| no-op | `stm_exp (exp_val ty.unit tt)` | printing (`print_reg`, ...), `flush_TLB`, `init_vmem`, `init_pmp` | only for `unit` functions whose effects the model never reads back |
| failure | `stm_fail τ "f is excluded by the configuration"` | `translate32`, `translationException`, `pmpCheck`, PMP CSR accessors | the call is unreachable; a contract must show it (or `fail_rule_pre` makes it vacuous) |
| unconstrained | `stm_foreign (unconstrained τ) env.nil` | strings for printing (`bits_str`, `RegStr`, ...), `get_config_print_*` | any value is allowed, so nothing is assumed; the values only feed no-op printing |
| value | the given Sail expression, type-checked in place | `(sys_pmp_count "0")`, `(sys_enable_rvc "true")` ([platform settings](#platform-settings)) | a configuration the model allows; fixes the platform being verified |
| registers | left out of `Reg`; a read is unconstrained, a write a no-op | `tlb32`, `pmpcfg_n`, `pmpaddr_n` | only excluded code uses them meaningfully |

Example, a failure:
```coq
stm_fail (ty.sum (ty.union Uexceptiontype) ty.unit) "pmpCheck is excluded by the configuration"
```

## Configuration clean-up

- Overloads and pragmas are ignored: Sail's type checker has resolved them.
- Types no in-scope code uses are ignored: Sail's concurrency interface (`Access_kind`, ...), `regfp.sail`, the TLB entries.
- Generated helpers are skipped: `*_of_num`, `num_of_*` (except the model's own `num_of_ExceptionType`, `num_of_ext_exc_type`), `regval_of_*`, `undefined_*` (no in-scope code calls one, above).
- `option` and `result` translate to µSail's `ty.sum` (`translate-union-as-sum`).

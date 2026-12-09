# CHERIoT translation: completeness

What of CHERIoT the µSail model covers, how faithfully, and how that is checked.
The choices and why: [design](design.md); running the translation: [README](../README.md).
The progress history, roadmap and translator bugs from the way here are in [archive/](archive/).

## In short

- **Instructions**: every instruction that cheriot-sail's build includes (`SAIL_DEFAULT_INST` in its `Makefile`) is in scope: 147 `execute` clauses.
  All translate without holes or missing calls, and `base.v` and `machine.v` compile in Rocq.
- **Behaviour**: on every validation program and every compressed encoding, the model and Sail's C emulator reach the same states. No known divergence is left.
- **Not yet**: contracts, a memory model, proofs. The model is a faithful translation; nothing is proved about it yet.

## Instructions

| | in scope | notes |
|---|---|---|
| RV32I, RV32E | yes | a register >= 16 traps illegal, as in Sail ([caught exceptions](design.md#caught-exceptions-are-values)) |
| M | yes | |
| Zicsr | yes | including CHERIoT's CSRs (`mshwm`, `mccsr`, ...) |
| C, compressed hints | yes | always on: `sys_enable_rvc` is `true` ([platform settings](design.md#platform-settings)) |
| CHERIoT capability instructions, also compressed | yes | |
| Zba, Zbb, Zbc, Zbs, Zbkb, Zbkx | yes | loops as helper functions ([loops](design.md#loops-are-helper-functions)) |
| decoders' fallbacks (`ILLEGAL`, `C_ILLEGAL`, ...) | yes | the illegal-instruction trap |
| RV64-only forms (`C_LD`, `ADDIW`, `CLZW`, ...) | translated | never decoded on RV32 |
| A, F, D, Zfinx, V | no | not in cheriot-sail's build |

Some translated clauses are never decoded on CHERIoT: the RV64-only forms, and `JALR`, `C_JAL`, `C_JR`, `C_JALR`, whose encodings CHERIoT's decoders take first (`CJALR`, `C_CJAL`, ...).

## Machine

- **Privilege**: M-mode. U-mode is absent (`misa.U` = 0): an `MRET` into U stops at the next step, on the assertion in `dispatchInterrupt`, in Sail too.
  S-mode and the N extension are translated but dead (`misa.S`, `misa.N` = 0).
- **Traps and interrupts**: translated as in Sail (`step`, `dispatchInterrupt`, `trap_handler`, `handle_interrupt`, `MRET`).
- **PMP**: absent (`sys_pmp_count` = 0), which CHERIoT allows ([scope](design.md#scope)).
- **Virtual memory**: none; Sv32 is excluded, sound while `satp`'s mode is 0 ([scope](design.md#scope)).
- **Memory, tags, MMIO**: the access paths (`mem_read`, `mem_write_ea`, capability loads and stores, CLINT, UART, HTIF) are translated;
  the bytes and tags themselves are foreign functions, unconstrained in the model ([externs](design.md#externs-µsail-operations-or-foreign-functions)).
- **Platform settings**: those CHERIoT fixes are values; the others (writable `misa`, the memory map, ...) are unconstrained ([platform settings](design.md#platform-settings)).

## Semantics

| Sail | µSail | as in Sail? |
|---|---|---|
| `throw` that a `try` catches (`Error_not_rv32e_register`) | a value: the function returns `ty.sum τ (ty.union Uexception)` | yes |
| `throw` that nothing catches (`Error_not_implemented`, `Error_internal_error`) | `stm_fail` | the run ends on both sides; the message is not kept |
| `assert` | `stm_fail` when false | the run ends on both sides; the message is not kept |
| `undefined` | unconstrained ([undefined](design.md#undefined-values-are-unconstrained)) | any value, never a default |
| externs | a µSail operation, a foreign function with a semantics (`emod_int`, `pow2`, ...), or unconstrained | the semantics is given only where Sail's library fixes it |
| loops | recursive helper functions | yes, not unrolled |
| size-polymorphic functions | one `Fun` with implicit widths; Sail's constraints as implicit hypotheses ([no monomorphisation](design.md#no-monomorphisation)) | yes |
| casts | dropped, with a warning | not yet checked one by one ([below](#what-is-missing)) |
| printing, tracing | removed with their uses ([policy exclusions](design.md#policy-exclusions)) | no effect on the state |

## Assumptions a proof must make

- `satp`'s mode stays 0, so the excluded Sv32 functions (failures) are unreachable.
- Calls excluded as failures (`translate32`, `pmpCheck`, ...) are unreachable; a contract shows it.
- Memory, tags and the open platform settings have no semantics in the model: a proof needs Katamaran contracts or a memory model for them.

## How it is checked

- **The translation** (`gmake cheriot`, [README](../README.md)): translates the core and compiles it with `coqc`; fails if either fails.
- **End-to-end tests** (`tests/coq-tests`): one or more per translator feature.
- **Translation validation** (`gmake validate`, [validation](../../../validation/docs/validate.md)): short programs run from reset in a Rocq interpreter of the model and in Sail's C emulator, the full state compared after each step.
  - 70 programs: 66 reach the same states, 4 stop on both sides at the same assertion or exception (CHERIoT's `set_mtvec` and `set_xret_target` are `internal_error`, an `MRET` into the absent U-mode, an untagged `MTCC`).
  - Every 16-bit parcel (49152, all compressed encodings) for one step from one fixed state: all equal.
  - Coverage: 90% of the live functions (446 of 493), every live `execute_*` function, 39 of 40 foreign functions.
- **Limits**: one state per parcel; the 32-bit encodings only through the programs; the interpreter's soundness is not proved; 47 live functions no program calls.

## What is missing

- Ignored casts: 160 warnings in 27 in-scope definitions; check that dropping each cast is sound.
- Uncaught exceptions as values: only if a proof must tell `Error_not_implemented` and `Error_internal_error` apart from assertion failures.
- Katamaran contracts for the generated functions, and a memory model for memory and tags.
- More evidence: `riscv-tests` traces, random 32-bit encodings, the 47 uncalled live functions.

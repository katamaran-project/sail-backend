# CHERIoT translation: roadmap

What is still missing for a full translation of the CHERIoT core into Katamaran, and what each gap blocks.
The loop ranks blockers per instruction (`progress.json`, the report); [progress.md](progress.md) has the current numbers.
All 147 instructions are clean; what is covered and how it is checked: [completeness](../completeness.md).

## Memory path

- **Writes**: done. Sail's constraints are hypotheses and flow-typed branches are decided in Rocq ([design](../design.md#constraints-on-widths-are-implicit-hypotheses)); the whole write chain type-checks with its real bodies.
- **Reads**: done. Width families for `MemoryOpResult(bits('n))`, copies of `MemoryOpResult_add_meta`/`drop_meta`, tuple matches split on a union column ([design](../design.md#unions-at-a-width-families-indexed-by-nat)); `LOAD`, `LoadCapImm` are clean.
  - A width that Sail's solver proves equal to a size variable is that variable (`read_ram`'s `bits(8 * ('p8_times_n / 8))`).

## Patterns

- **A `match` on a bitvector with only a wildcard**: `match head_exp# {_ => false}` in Sail's `*_matches` mapping helpers. Not in scope today.

## Rocq output

- **Ignored casts**: 160 warnings in 27 in-scope definitions; check that dropping each cast is sound.

## Later

- **Uncaught exceptions as values**: only caught exceptions are values; `Error_not_implemented` and `Error_internal_error` are `stm_fail`, as the run ends there in Sail too ([design](../design.md#caught-exceptions-are-values)). As values only if a proof must tell them apart from assertion failures.
- **Contracts**: Katamaran contracts for the generated functions; one per size-polymorphic function, proved for all widths.

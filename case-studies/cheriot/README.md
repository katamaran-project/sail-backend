# CHERIoT case study

Translates the core of the [CHERIoT Sail model](https://github.com/microsoft/cheriot-sail) to µSail and checks the result with Rocq.

## Files

- `configuration.sexp`: the translation's configuration ([format](../../docs/usage.md#configuration-file)). It alone says what is translated:
  - `translate-reachable-from`: the core is what the fetch-decode-execute step, the decoders and the initialisation reach;
  - the policy exclusions (`exclude`), each with its reason: printing, virtual memory, PMP, and the platform settings CHERIoT fixes.
- `base.template.v`, `machine.template.v`: templates for the generated `base.v` (types, registers) and `machine.v` (functions).
- `Makefile`: runs the translation and `coqc`; `printvar.mak` prints a variable of cheriot-sail's Makefile, which it uses to get the model's sources (`SAIL_SRCS`).
- `output/`: the output (not tracked).
- `docs/`: completeness and design (below); `docs/archive/`: the progress history, roadmap and translator bugs up to the complete translation.

## Running

From the repository root, with a cheriot-sail checkout (and its `sail-riscv` submodule) at commit `518813e`:

```sh
make cheriot CHERIOT_SAIL_DIR=/path/to/cheriot-sail              # translate and compile with coqc
make cheriot-translate CHERIOT_SAIL_DIR=/path/to/cheriot-sail    # translate only
make cheriot-compare                                             # output/comparison.html
```

- `cheriot-translate`: writes `base.v` and `machine.v` to `output/`, with the inputs, `sources.txt` (the model's Sail files, in order) and `log.txt`; about a minute.
  Walkthrough from scratch: [usage](../../docs/usage.md#worked-example-cheriot-from-scratch).
- `cheriot`: also compiles both files with `coqc` (`machine.v` about a minute); fails if the translation or Rocq fails.
- Another cheriot-sail commit gives a warning: the case study was checked with `518813e`.
- `cheriot-compare`: shows each definition in `output/` next to the Sail it came from, as a single HTML page ([comparing a translation with its Sail](../README.md#comparing-a-translation-with-its-sail)).
  Run it after `cheriot-translate`, with the cheriot-sail checkout still in place.
- The same Makefile is usable on its own: `gmake -C case-studies/cheriot [translate|rocq|clean] CHERIOT_SAIL_DIR=...`.
- Translation validation (`gmake validate`, [validation](../../validation/docs/validate.md)) translates through this Makefile too.

## Documentation

- [completeness.md](docs/completeness.md): what the translation covers (instructions, machine, semantics), the assumptions a proof makes, and how it is checked.
- [design.md](docs/design.md): scope and translation choices, with examples.
- [archive/](docs/archive/): kept as they were when the translation became complete: `progress.md` (numbers and their history), `history.csv` (one line per run of the loop that measured progress, since removed), `roadmap.md`, `translator-bugs.md`.

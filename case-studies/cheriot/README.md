# CHERIoT case study

Translates the core of the [CHERIoT Sail model](https://github.com/microsoft/cheriot-sail) to µSail and checks the result with Rocq.

## Files

- `configuration.sexp`: the translation's configuration ([format](../../docs/usage.md#configuration-file)); names the templates below.
- `base.template.v`, `machine.template.v`: templates for the generated `base.v` (types, registers) and `machine.v` (functions).
- `output/`: the output of `make cheriot-translate` (not tracked).
- `printvar.mak`: prints a variable of cheriot-sail's Makefile; the loop uses it to get the model's sources (`SAIL_SRCS`).
- `docs/`: completeness, design and the loop's manual (below); `docs/archive/`: the progress history, roadmap and translator bugs up to the complete translation.

## Running

From the repository root, with a cheriot-sail checkout (and its `sail-riscv` submodule):

```sh
make cheriot-translate CHERIOT_SAIL_DIR=/path/to/cheriot-sail    # translation only
make cheriot CHERIOT_SAIL_DIR=/path/to/cheriot-sail              # the loop
make cheriot CHERIOT_SAIL_DIR=... CHERIOT_ARGS=--no-coq          # the loop without Rocq
make cheriot-compare                                             # output/comparison.html
```

- `cheriot-translate`: writes `base.v` and `machine.v` to `output/`; about a minute. Walkthrough from scratch: [usage](../../docs/usage.md#worked-example-cheriot-from-scratch).
- `cheriot-compare`: shows each definition in `output/` next to the Sail it came from, as a single HTML page ([comparing a translation with its Sail](../README.md#comparing-a-translation-with-its-sail)).
  Run it after `cheriot-translate`, with the cheriot-sail checkout still in place.
- `cheriot`: translates the core with this checkout's plugin, compiles with `coqc`, reports metrics; about 1.5 minutes.
- Fails if anything got worse than in `tests/cheriot/baseline.json`.
- Output: `tests/cheriot/output/latest/`.
- Details: [docs/loop.md](docs/loop.md).

## Documentation

- [completeness.md](docs/completeness.md): what the translation covers (instructions, machine, semantics), the assumptions a proof makes, and how it is checked.
- [design.md](docs/design.md): scope and translation choices, with examples.
- [loop.md](docs/loop.md): the loop: running it, scope file, metrics, ratchet.
- [archive/](docs/archive/): kept as they were when the translation became complete: `progress.md` (numbers and their history), `history.csv` (one line per loop run), `roadmap.md`, `translator-bugs.md`.

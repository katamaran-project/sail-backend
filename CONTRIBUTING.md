# Contributing

## Environment

- Nix: the flake (`.envrc` runs `use flake`) pins OCaml 5.5.1, Sail 0.20.3, Rocq 9.2 and Katamaran main.
- opam: see [installation](docs/installation.md).
- Keep the versions in `flake.nix` and the CI workflow (`.github/workflows/build.yaml`) in sync.
- Use GNU make 4 or later (`gmake` on macOS); macOS's `make` 3.81 cannot parse some of the Makefiles.

## Build

- `make build` (`dune build`): a cold build takes a few seconds.
- In a worktree inside another checkout (such as `.claude/worktrees/NAME`), a bare `dune build` builds the outer checkout,
  because dune takes the outermost directory with a `dune-project` as the workspace root.
  The Makefile sets `DUNE_ROOT` to its own directory, so `make` targets build the right checkout;
  run dune itself as `dune build --root .` (or with `DUNE_ROOT` set).
- `make install` (`dune install`) overwrites the plugin in the opam switch, which other checkouts may share.
  To test this checkout's plugin without installing it, use `bin/sail-local`, a drop-in `sail` that loads `_build/default/sail_plugin/sail_plugin_katamaran.cmxs`.
  The test targets do this by default.
- The plugin embeds its dependencies statically (`embed_in_plugin_libraries` in `sail_plugin/dune`), because Sail does not load them.
  A new library, or a new dependency of `common`, `sail_rewrites`, `microsail` or `nanosail`, goes there too, after the libraries it depends on: the order of the list matters.

## Layout

One dune library per top-level directory, each a public library of the package `sail_katamaran_backend` (layering in [code overview](docs/code-overview.md#project-structure)):

| directory | library | what |
|---|---|---|
| `common/` | `sail_katamaran_backend.common` | shared by all: `ExtBase`, `PP`, configuration, logging, identifiers, Sail helpers |
| `sail_rewrites/` | `sail_katamaran_backend.sail_rewrites` | the plugin's own Sail-to-Sail rewrites |
| `microsail/` | `sail_katamaran_backend.microsail` | the microsail AST (`Ast`), its printing as Rocq (`Rocq`), the templates |
| `nanosail/` | `sail_katamaran_backend.nanosail` | the nanosail AST (`Ast`), `SailToNanosail`, `NanosailToMicrosail` |
| `sail_plugin/` | (the plugin) | registers with Sail, runs the translations and the templates |
| `monads/` | `monads` (own package) | monads |

- Dependencies point one way only: `microsail` must not use `nanosail`. A decision about the program belongs in a translation, not in the printer.
- `sail_rewrites`, `microsail`, `nanosail` and the unit tests are compiled with `-open Sail_katamaran_common`, so `common`'s modules are used by their own names.

## Tests

Details in [tests](docs/tests.md).

| command | what |
|---|---|
| `make test` | unit tests (OUnit2, `tests/nanosail-tests`, `tests/monad-tests`); `VERBOSE=N` shows logging |
| `make e2e` | end-to-end tests: translate each `tests/coq-tests/*/model.sail` (and `tests/coq-tests/expected-failing/*/model.sail`), compile with `coqc` |
| `make template-tests` | template tests |
| `make cheriot-lib-tests` | unit tests of the CHERIoT loop's library |
| `make msp430-tests` | MSP430 tests |

- A new unit test suite is registered in the top-level list in `NanosailTests.ml`.
- E2E runner (`tests/coq-tests/run-tests.py`):
  - one test: `--test NAME`; also `--include REGEX`, `--exclude REGEX`, `--include-file FILE`, `--list`;
  - `--no-coq`: translation only; `--no-dump`: skip the rewrite dumps; `-j N`: jobs (default: one per CPU, each `coqc` needs about 650 MB);
  - `coqc` verdicts are cached in `~/.cache/sail-backend/coq-cache`, shared by all checkouts (`--no-coq-cache` disables it);
  - output: `tests/coq-tests/test-output/<timestamp>-<commit>[-dirty]/<test>/`, with `latest` pointing at the newest run;
  - tests that fail on purpose, because they track features that are not implemented yet, live in `tests/coq-tests/expected-failing`:
    they are reported as `XFAIL`; one that passes is an `XPASS`, which fails the run like a `FAIL` does;
  - an `XPASS` means the test must be moved out of `expected-failing` (`git mv`, printed by the runner);
    a new test for a missing feature goes into it, with a line in its `README.md` saying why it fails;
  - `--no-expected-failing` skips the expected failures.
- Each test's `configuration.sexp` does `(include ../shared-configuration.sexp)`.
- CI (`.github/workflows/build.yaml`) runs the unit tests, the template tests and the end-to-end tests, including the expected failures;
  it fails on any `FAIL` or `XPASS` ([details](docs/tests.md#continuous-integration)).

## Coding conventions

Intentional, even where not idiomatic OCaml (rationale in [code overview](docs/code-overview.md#coding-style)):

- No wildcard `_` cases in matches: a new constructor then gives a compiler error at every match to update.
- One module per type (`Ast.Expression.Variable`, not `E_Variable`), with its `equal`, `to_fexpr` and `pp`.
- Define and use `equal` for each type; no polymorphic `=`.
- Annotate functions and parameters with their types. Functions often take all available context on purpose.
- Pass source locations with `[%here]` (ppx_here) to logging and `NYI` calls.
- Use Jane Street `Base` (and `ExtBase`), not the OCaml standard library.
- `make ws` strips trailing whitespace.

## Commits

- One title line (≤ 72 characters) that states the change.
- Keep documentation and code changes in separate commits.

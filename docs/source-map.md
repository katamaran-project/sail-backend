# Source Maps

With [`(source-map FILE)`](usage.md#source-maps), the plugin writes a JSON file that links the generated Rocq to the Sail code it comes from:
which Sail definition each function body, type, register and value in the `.v` files is translated from, which Sail code each statement of a body comes from,
and which definition each call, register access, type and constructor refers to.
It is meant for tools, such as an editor extension that shows the Rocq of a Sail function, the Sail of a Rocq statement, or the definition of a called function.
The generated Rocq is the same with or without it.

## Example

The model `model.sail`

```sail
register flag : bool

val f : unit -> bool
function f() = flag
```

is translated into `machine.v` with

```coq
  Definition fun_f : Stm [
                           "ж_0"  ∷  ty.unit
                         ]
                         (ty.bool) :=
    stm_let "жreg_flag_1"
            (ty.bool)
            (stm_read_register flag)
            (stm_exp (exp_var "жreg_flag_1")).
```

at line 85, with `| f : Fun ...` at line 37 and `| f => fun_f` at line 98, and `base.v` with `| flag : Reg (ty.bool)` at line 236.
Its map, indented here for reading (the plugin writes it on one line):

```json
{
  "version": 1,
  "generator": { "sail": "0.20.3" },
  "root": "/home/me/model",
  "library_directories": [ "/home/me/.opam/default/share/sail/lib" ],
  "sources": [ { "path": "model.sail" } ],
  "outputs": [ "machine.v", "base.v" ],
  "definitions": [
    { "name": "flag", "kind": "register",
      "sail": [ { "source": 0, "start": { "line": 1, "column": 0 }, "end": { "line": 1, "column": 20 }, "kind": "register" } ] },
    { "name": "f", "kind": "function",
      "sail": [ { "source": 0, "start": { "line": 3, "column": 0 }, "end": { "line": 3, "column": 20 }, "kind": "val" },
                { "source": 0, "start": { "line": 4, "column": 0 }, "end": { "line": 4, "column": 19 }, "kind": "function" } ] },
    { "name": "__id", "kind": "val", "sail": [] },
    ...
  ],
  "spans": [
    { "output": 0, "start": { "line": 37, "column": 8 }, "end": { "line": 37, "column": 9 }, "role": "reference", "definition": 1 },
    { "output": 0, "start": { "line": 85, "column": 2 }, "end": { "line": 92, "column": 47 }, "role": "body", "definition": 1 },
    { "output": 0, "start": { "line": 89, "column": 4 }, "end": { "line": 92, "column": 46 }, "role": "statement", "definition": 1,
      "sail": { "source": 0, "start": { "line": 4, "column": 15 }, "end": { "line": 4, "column": 19 }, "generated": true } },
    { "output": 0, "start": { "line": 91, "column": 31 }, "end": { "line": 91, "column": 35 }, "role": "reference", "definition": 0 },
    { "output": 0, "start": { "line": 98, "column": 6 }, "end": { "line": 98, "column": 7 }, "role": "reference", "definition": 1 },
    { "output": 0, "start": { "line": 98, "column": 11 }, "end": { "line": 98, "column": 16 }, "role": "reference", "definition": 1 },
    { "output": 1, "start": { "line": 236, "column": 6 }, "end": { "line": 236, "column": 28 }, "role": "register", "definition": 0 }
  ],
  "untranslated": [],
  "ignored": [ 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16 ]
}
```

- The body of `f` comes from two Sail definitions, its `val` and its `function`.
- The statement spans the `stm_let`, which a rewrite made from `flag` (`4:15-4:19`), so its Sail range is `generated`.
- The references: `flag` in `stm_read_register flag` refers to the register (definition 0); `f` in the `Fun` constructor, and `f` and `fun_f` in the `FunDef` case, refer to the function (definition 1).
- The definitions from 2 on are those Sail adds itself (`__id`, `undefined_bool`, ...), which the configuration ignores; they have no location, so no ranges.

## Format

### Conventions

- **Positions** are objects `{ "line": 4, "column": 15 }`: lines count from 1, columns from 0 in bytes of UTF-8, and the end of a range is exclusive (the position just after its last character).
  Editors that count columns in UTF-16 units, such as VS Code, convert them.
- **Indices.** Spans refer to outputs, definitions and sources by their index in those lists, from 0.
- **Order.** The map is deterministic: the same translation gives the same map.
  Definitions are sorted by their first Sail range, by file and then by position, which is Sail order within a file; definitions without a range come last.
  Spans are sorted by output, then by position, an enclosing span before the spans inside it.

### Header

| Field | Meaning |
| --- | --- |
| `version` | The version of the format: 1. A tool that caches maps throws one away whose version it does not know. |
| `generator.sail` | The version of Sail that the plugin ran in. |
| `root` | The model's root, as an absolute path: the longest common directory of the model's files (see [source locations](usage.md#source-locations)). |
| `library_directories` | The directories of Sail's library, where the files `<...>` are. |

### `sources`

The Sail files that ranges refer to: `path` relative to `root`, or `<file.sail>` for a file of Sail's library (with `"library": true`), found in one of `library_directories`.

### `outputs`

The files the translation wrote, relative to the directory in which Sail ran: the outputs of the templates, and with [`preserve-file-structure`](usage.md#preserve-file-structure) also the declarations and the files in `Machine/`.

### `definitions`

The Sail definitions that spans point at, and those listed as untranslated or ignored.
A definition is the list of Sail definitions it is translated from: a function's `val` and `function` are one definition, and the copies of a polymorphic function (its monomorphs) share theirs.

| Field | Meaning |
| --- | --- |
| `name` | What the Sail definition defines (`x, y` for `let (x, y) = ...`); absent if it defines nothing, such as `default Order dec`. |
| `kind` | The kind of its last Sail definition: `function`, `val`, `type`, `register`, `value` (a `let`), `mapping`, `scattered`, `overload`, `default`, `pragma`, ... |
| `sail` | Its ranges, one per Sail definition with a known location: `source`, `start`, `end`, and the `kind` of that Sail definition. |

Some ranges are not where a reader may expect them; this is how Sail locates the definitions:

- a function that Sail generates from a mapping (`foo_forwards`) has the range of the `mapping`;
- a scattered function has the range of its `scattered function` declaration;
- a `val` that Sail adds for a function without one has the range of the `function`;
- the `val` of an `instantiation` has the range of the `instantiation`.

Operators are named as the Sail code spells them: `operator >_u`.

A range that Sail or a rewrite generated from the code at that range, such as an `undefined_E` function for an enum `E`, has `"generated": true`.

### `spans`

Where something in an output comes from.

| Field | Meaning |
| --- | --- |
| `output` | The output the span is in. |
| `start`, `end` | The span's position in the output. |
| `role` | What the span is, below. |
| `definition` | The definition it comes from; for a statement, the definition of the body that encloses it; for a reference, the definition it refers to. |
| `sail` | For a statement: the range of the Sail code it comes from (`source`, `start`, `end`, and `"generated": true` if a rewrite made the statement from that code). |

| Role | What the span covers |
| --- | --- |
| `body` | A function body, `Definition fun_f ... .` |
| `type` | A type definition, or the notation of a type abbreviation in the base module. |
| `register` | A register's constructor in `Inductive Reg`, `\| flag : Reg (ty.bool)`. |
| `value` | A top-level value, `Definition limit : Z := ... .` |
| `statement` | A statement of a body. Statements nest: a `stm_seq` encloses the statements it sequences. |
| `reference` | A name that refers to a definition: the callee of a call (`stm_call f`, `call f`); the register of `stm_read_register` and `stm_write_register`; a type (`EE` in `ty.enum EE`, `UU` and `RR` in `ty.union UU` and `ty.record RR`, also as a tag, and the notation `ty.word` of an abbreviation); a constructor of an enum or a union, in a value (`exp_union UU KC ...`) or a pattern (`\| A => ...`); and in the declarations a function's `Fun` constructor and both names of its `FunDef` case (`f => fun_f`). |

A statement whose Sail location is not known (a rewrite made it without one) has no span: the innermost enclosing statement's span stands for it.
With `(source-map-statements false)`, the map has no statement spans.

A reference points at the definition of what it names: for a monomorph `f_8`, the definition of the instance (which it shares with the other monomorphs of `f`);
for a constructor, the definition of its enum or union.
Its span lies inside the span of the statement or declaration it is part of, so a tool looks for the innermost span at a position.
Names that the program does not define, such as foreign functions and Katamaran's own functions, have no reference span.
To find the uses of a definition, collect the reference spans that point at it.

### `untranslated` and `ignored`

The Sail definitions that have no Rocq counterpart.
`untranslated` lists those the translation could not translate, with the `definition`, the `reason` (if there is one) and where in the plugin it gave up (`at`);
`ignored` lists the definitions the configuration ignores, or that the translation leaves out (such as most of Sail's library), by index.

## What has no span

- References in the base module's own declarations of types: the inductive types, their `EqDec` instances, and the kits that list the types and constructors (`TypeDeclKit`, `TypeDefKit`).
- Record fields, and the constructors of a union translated as a sum (`inl`, `inr`).
- The text of templates, and of template outputs that are not Rocq definitions: `program-requires`, `ignored-definitions`, `untranslated-definitions` (a comment), and the HTML outputs.
- The comments the translation adds, such as `(include-original-code)`'s.

## How It Works

The Sail location of a statement is decided once, when Sail is translated into nanosail (`Statement.Located`), and only carried after that.

1. The printer (`microsail/Rocq`) annotates each document it prints for a definition or a located statement with an origin (`common/SourceOrigin.ml`), as a `PP` annotation.
2. Rendering a document (`PP.to_string_with_origins`, in `common/Document/Functor.ml`) reports where each origin ended up (`Document.Span`),
   from the same code that writes the `.v` files.
3. The templates put the outputs together from pieces (`Document.SpannedText`), which moves each piece's spans to where it ends up in the file.
4. `microsail/SourceMap/Writer.ml` writes the map, converting Sail's locations into ranges (`SourceLocation`) once.

The plugin only tracks positions when a source map is asked for.

## Checking a Map

`tests/coq-tests/source_map_check.py` checks a map against the files it names: the text at every span and range must be what the map says it is (see [tests](tests.md#source-maps)).
Every end-to-end test writes a map and checks it.

```bash
tests/coq-tests/source_map_check.py DIRECTORY
```

where `DIRECTORY` is the directory in which Sail ran, with the map as `source-map.json`.

## Size and Speed

Measured on the two case studies (Sail 0.20.3; two runs each, on a laptop):

| | sail-riscv (RV32I, [`case-studies/sail-riscv`](../case-studies/sail-riscv)) | CHERIoT ([`case-studies/cheriot`](../case-studies/cheriot/README.md)) |
| --- | --- | --- |
| Generated Rocq | 133,203 lines | 48,474 lines |
| Translation without a map | 218.1 s, 218.3 s | 9.3 s, 9.1 s |
| Translation with a map | 218.4 s, 218.3 s | 9.3 s, 9.3 s |
| Map | 12.7 MB: 39,393 statement spans, 28,453 references, 2,191 others | 4.5 MB: 12,629 statement spans, 11,134 references, 1,084 others |
| Map with `(source-map-statements false)` | 4.6 MB | 1.9 MB |

Writing the map takes no measurable time, and the memory it takes is within the variation between runs.
Statement spans and references make up most of the map; even with both, it is about 13 MB, so they are on by default.

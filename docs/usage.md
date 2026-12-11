# Usage

To translate Sail to muSail, you need the following files:

* One or more Sail files that contain the code to be translated.
* A configuration file, `configuration.sexp` by convention.
* One or more template files.
  Each template file will lead to the generation of an output file.

Next, run the following command to perform the translation.

```bash
$ sail --katamaran --katamaran-config configuration.sexp SAILFILE...
```

## Worked example: CHERIoT from scratch

From nothing to Rocq files for the [CHERIoT Sail model](https://github.com/CHERIoT-Platform/cheriot-sail).
Needs opam, git, make, GNU make 4 or later for cheriot-sail's Makefile (macOS: install it as `gmake`), and Sail's system dependencies (GMP, Z3; see [installation](installation.md)).

### 1. Create an opam switch with the dependencies

```bash
opam switch create sail-backend --packages=ocaml.5.5.1,sail.0.20.3,dune,base,stdio,parsexp,pprint,ppx_here,ocaml_intrinsics_kernel,ounit2
eval $(opam env --switch=sail-backend)
```

### 2. Build the plugin

```bash
git clone https://github.com/katamaran-project/sail-backend.git
cd sail-backend/
dune build
bin/sail-local --katamaran
# No configuration file specified; use --katamaran-config to specify one
cd ..
```

- The plugin: `_build/default/sail_plugin/sail_plugin_katamaran.cmxs`.
- `bin/sail-local` is `sail` with this plugin loaded.
  Optional: `dune install` installs the plugin in the switch, so that plain `sail --katamaran` works too.

### 3. Get the CHERIoT model

```bash
git clone --recurse-submodules https://github.com/CHERIoT-Platform/cheriot-sail.git
git -C cheriot-sail checkout 518813e        # the commit the case study is tested against
git -C cheriot-sail submodule update        # sail-riscv at the matching commit
```

### 4. Translate

```bash
cd sail-backend/
make cheriot-translate CHERIOT_SAIL_DIR=$PWD/../cheriot-sail
```

- About a minute. Output in `case-studies/cheriot/output/`: `base.v` (types, registers) and `machine.v` (functions).
- Translates the core: what the fetch-decode-execute step, the decoders and the initialisation reach ([scope](../case-studies/cheriot/docs/design.md#scope)).
  The [configuration](../case-studies/cheriot/configuration.sexp) alone says what that is, with [`translate-reachable-from`](#translating-only-what-is-reachable) and its exclusions.
- The output directory also holds the inputs: the configuration and templates from [`case-studies/cheriot`](../case-studies/cheriot/README.md), and `sources.txt` (the model's Sail files, in order).
- `log.txt` is large (about 80 MB): the configuration's `(dump-nanosail-ast)` prints every definition's AST.

### 5. Compile with Rocq

Needs Rocq and Katamaran in the switch ([installation](installation.md#end-to-end-tests)).

```bash
cd case-studies/cheriot/output/
coqc base.v
coqc machine.v
```

- Both compile: `base.v` in about 7 seconds, `machine.v` in about a minute.
  What is covered: [completeness](../case-studies/cheriot/docs/completeness.md).
- `make cheriot CHERIOT_SAIL_DIR=...` does steps 4 and 5.

## Configuration File

The configuration is a file of S-expressions, read as data (as dune reads its files): one form per option.

```lisp
;; A comment
(include ../shared-configuration.sexp)
(templates base.template.v machine.template.v)
(base-name MySailModelBase)
(dump-nanosail-ast)
(ignore (functions "undefined_*" log2) (types regstate))
```

- **Values.** A name is an atom (`log2`, `base.template.v`) or a string (`"undefined_*"`); strings are needed for text with spaces, parentheses, quotes or `;`, and are written as in OCaml (`"a \"quoted\" word"`).
  Patterns are usually quoted for readability, but need not be.
- **Flags.** `(dump-nanosail-ast)` turns a flag on; `(dump-nanosail-ast true)` and `(dump-nanosail-ast false)` set it.
- **Repetition.** Repeating an option adds to it: lists are combined, and for a single value (`base-name`) the last one wins.
- **Includes.** `(include <path>)` reads another configuration file at that point, as if its forms were written there.
  A relative path is relative to the directory of the file that includes it. A file that includes itself, directly or not, is an error.
- **Errors.** An unknown option, an unknown part of an option and a malformed value stop the translation with the file and line, such as `configuration.sexp:3: unknown option no-such-option`.

The options are read by the `Configuration` module.

### `templates`

```lisp
(templates base.template.v machine.template.v)
```

The translator processes each template and writes the result to the file named after it without `.template`: `machine.template.v` produces `machine.v`.
A template's name must contain `.template` exactly once. See [template files](#template-files).

### `base-name`

```lisp
(base-name MySailModelBase)
```

The name of the base module; the default is `UntitledBase`.

### `program-name`

```lisp
(program-name MySailModelProgram)
```

The name of the program module; the default is `ModelProgram`.

### `preserve-file-structure`

```lisp
(preserve-file-structure)
```

Gives every Sail file with functions its own Rocq file with the bodies of those functions, instead of putting all bodies in the output of `program-translation`.
Off by default.

Below, `base.v` stands for the output of the template with `base-translation` and `machine.v` for that of the template with `program-translation`;
their names come from `templates`. The translator writes:

| file | contents |
|---|---|
| `base.v` | unchanged: all types, constants and registers |
| `machine_decl.v` | named after `machine.v` (`model.v` gives `model_decl.v`); the module `ModelProgramDecl` (the program name followed by `Decl`): the declarations of the functions (`Fun`, `FunX`) and `Stm` |
| `Machine/dir/foo.v` | for each Sail file `dir/foo.sail` with functions: the bodies of its functions (`Definition fun_f`) |
| `machine.v` | the bodies of the functions of Sail's library, and the program module, which includes `ModelProgramDecl` and whose `FunDef` refers to the bodies, as in `Machine.dir.foo.fun_f` |

The declarations need a file of their own because of how Katamaran is built: every body needs `Fun`, which lists all functions, and `FunDef`, a match over `Fun`, needs all bodies.
The bodies only refer to each other through `Fun`, so the files in `Machine/` do not depend on each other.

`Machine/` mirrors the directories of the Sail files, relative to a root: by default the longest common directory of the model's files.
For CHERIoT, whose files are in `src/` and `sail-riscv/model/` of the cheriot-sail checkout, `src/cheri_insts.sail` becomes `Machine/src/cheri_insts.v`
and `sail-riscv/model/riscv_insts_base.sail` becomes `Machine/sail_riscv/model/riscv_insts_base.v`.
`preserve-file-structure-root` sets the root instead, relative to the directory in which Sail runs:

```lisp
(preserve-file-structure-root "../cheriot-sail")
```

`preserve-file-structure-directory` names the directory instead of `Machine` (default), which also changes the libraries' names, e.g. `Model.src.cheri_insts`:

```lisp
(preserve-file-structure-directory "Model")
```

It must be a name that Rocq allows: a letter followed by letters, digits, `_` and `'`; another name is an error.

The names of directories and files are changed where Rocq does not allow them: other characters than letters, digits, `_` and `'` become `_`
(`sail-riscv` becomes `sail_riscv`), and a name that does not start with a letter gets the prefix `sail_`.

* A function goes to the file of its clauses.
  The functions that Sail's `split` rewrite makes from the clauses of a scattered function (`execute_ADD`) go to the files of those clauses.
  A function whose clauses come from several files (the merged `execute`, the functions of a scattered mapping) goes to the file where Sail puts it, which is the file that declares it (`scattered function execute`).
* The functions that Sail generates for a bitfield `B` (`Mk_B`, `_get_B_F`, `_update_B_F`, ...) go to the file of `B`.
* The functions of Sail's library (the files included with `$include <...>`), and functions without a source location, go to `machine.v`.
* A Sail file without functions gets no file in `Machine/`.
  `.v` files in `Machine/` and its subdirectories that are no longer generated (for example, after renaming a Sail file) are removed; directories are not.
* `base.v` and `machine.v` must be in the same directory.
  A Sail file outside the root, two Sail files that become the same Rocq file (such as `foo-bar.sail` and `foo_bar.sail`),
  and a Sail file with the name of one of the generated files (`base`, `machine`, `machine_decl`) are errors:
  with `-R` (see below), `Require base` would then match both `base.v` and `Machine/base.v`.

Compile in dependency order: `base.v`, `machine_decl.v`, the files in `Machine/` (in any order, or in parallel), and `machine.v`.
`machine.v` Requires the files in `Machine/` as `Machine.dir.foo`, so the output directory must be on the load path, e.g.:

```bash
coqc -Q . "" base.v
coqc -Q . "" machine_decl.v
find Machine -name '*.v' | while read -r file; do coqc -Q . "" "$file"; done
coqc -Q . "" machine.v
```

The generated files `Require` each other by their names relative to the output directory (`base`, `machine_decl`, `Machine.dir.foo`).
So map the output directory to the empty prefix (`-Q . ""`, as above), or use `-R` with any prefix, which also finds libraries by these partial names;
`-Q` with a prefix does not work, since it only finds libraries by their full names.

### `include-original-code`

```lisp
(include-original-code)          ; on, same as (include-original-code true)
(include-original-code false)    ; off
```

This option is off by default.
Turning it on causes the generated code to be annotated
with the original Sail code.

For example,

```coq
(*
  Original Sail code
           
    val double : int -> int
    $[complete]
    function double x = $[overloaded { "name" = "*", "is_infix" = true }] mult_atom(2, x)
*)
Definition fun_double : Stm [
                              "x"  ∷  ty.int
                            ]
                            (ty.int) :=
  stm_exp (((exp_int 2%Z))*((exp_var "x"))).
```

### `pretty-print-function-calls`

```lisp
(pretty-print-function-calls)       ; on
(pretty-print-function-calls true)  ; on
(pretty-print-function-calls false) ; off
```

This option is off by default.
It determines how calls are printed: calls to Sail functions (`stm_call`) and calls to externs, which become foreign calls (`stm_foreign`).
On, they use Katamaran's `call` and `foreign` notations, which take the arguments one after another:

```coq
(call foo (exp_int 1%Z) (exp_false) (exp_val (ty.bvec 4) ([bv 1])))%exp
(foreign combine (exp_var "a") (exp_var "b"))%exp
(call baz)%exp                                      (* no arguments *)
```

Off, the arguments form an environment, a chain of `env.snoc`:

```coq
stm_call foo (env.snoc (env.snoc (env.snoc (env.nil)
                                           (_::_)
                                           ((exp_int 1%Z))%exp)
                                 (_::_)
                                 ((exp_false))%exp)
                       (_::_)
                       ((exp_val (ty.bvec 4) ([bv 1])))%exp)
stm_foreign combine (env.snoc (env.snoc (env.nil)
                                        (_::_)
                                        ((exp_var "a"))%exp)
                              (_::_)
                              ((exp_var "b"))%exp)
```

Both denote the same term: the notations stand for `stm_call` and `stm_foreign` with such an environment.

The notations only accept a name as the function, so two kinds of calls use `stm_call` and `stm_foreign` even when the option is on:

* calls to a function with a size variable that Rocq cannot infer and that is passed by name, such as `stm_call (store_bytes (kid__n := 4)) (env.snoc ...)`;
* the foreign calls that produce an unconstrained value, `stm_foreign (unconstrained (ty.int)) env.nil`.

### `annotate-functions-with-ast`

```lisp
(annotate-functions-with-ast)
```

Annotates functions with the nanosail AST.

```coq
    (*
      AST
        Def:Function[name=Identifier["foo"],
                     type=Def:FunctionType[parameters=[
                                                        Parameter[Identifier["x"],
                                                                  Type:Int[NumExpr:Var[Identifier["'n"]]]]
                                                      ],
                                           return_type=Type:Int[NumExpr:BinOp["Add",
                                                                              NumExpr:Var[Identifier["'n"]],
                                                                              NumExpr:Var[Identifier["'n"]]]]],
                     extended_type="TODO",
                     body=Stm:Expression[BinaryOp[Plus,
                                                  Var[Identifier["x"],
                                                      Type:Int[NumExpr:Var[Identifier["'n"]]]],
                                                  Var[Identifier["x"],
                                                      Type:Int[NumExpr:Var[Identifier["'n"]]]]]],
                     polymorphic=True,
                     monomorphs=[]]
      
      Extended type
        parameter x
          int($0)
        return value
          $0 + $0
    *)
    Definition fun_foo : Stm [
                               "x"  ∷  ty.int
                             ]
                             (ty.int) :=
      stm_exp (((exp_var "x"))+((exp_var "x"))).
```

### Other flags

- `(dump-nanosail-ast)`: prints each definition's nanosail AST to the log as soon as it is translated (large: about 80 MB for the CHERIoT core).
- `(pretty-print-lists)`, `(pretty-print-let)`, `(pretty-print-match-enum)`, `(pretty-print-binary-operators)`, `(pretty-print-function-calls)`: Rocq notations instead of plain constructors in the output; see the `Configuration` module for examples.
- `(literal-zeros-and-ones)`: `bv 0` instead of `Bitvector.bv.zero`, and likewise for ones.
- `(inline-definitions-in-notations false)`: on by default. Inlines definitions; added because Coq could not derive `NoConfusionHom` for `Reg` automatically (see `tests/coq-tests/no-confusion-hom`).
- `(pattern-tree-max-permutations 10000)`: the number of orderings tried when translating a `match`; see `SailToNanosail.Translate.Match`.
- `(polymorphic-function-max-copies 2)`: a function polymorphic in a union's type parameter (`forall ('a : Type). MemoryAccessType('a) -> bool`) that is called at no more types than this is copied once per type; called at more, each call is inlined. 2 by default; 0 inlines every call. See [functions polymorphic in a width or a type](#functions-polymorphic-in-a-width-or-a-type) and `Sail_katamaran_rewrites.UnionPolymorphicFunctions`.
- `(enumerate-runtime-sizes)` or `(enumerate-runtime-sizes execute_LOAD execute_STORE)`: copies the code that depends on a size known only at run time once per value of the size (as helper functions for a parameter), in every function or only in the listed ones. Off by default. See [sizes known only at run time](#sizes-known-only-at-run-time).
- `(enumerate-runtime-sizes-max-values 8)`: the most values such a size may take to be enumerated; 8 by default.
- `(split-vector-registers)`: splits each vector register into one register per element. Off by default. See [vector registers](#vector-registers).
- `(template-block-delimiters "(*<" ">*)")`: the lines that start and end a template block.

### `monomorphize`

Consider the following Sail function:

```sail
val foo : forall 'n 'm. (bitvector('n), bitvector('m)) -> bitvector(4)
```

This function is polymorphic and should probably be monomorphized.
This can be achieved using

```lisp
(monomorphize
 (foo (name foo_8_8) (values ("'n" 8) ("'m" 8)))
 (foo (name foo_4_1) (values ("'n" 4) ("'m" 1)))
 (foo (name foo_1_2) (values ("'n" 1) ("'m" 2))))
```

This causes `foo` to be monomorphized three times into `foo_8_8`, `foo_4_1` and `foo_1_2`.
This feature is optional and has no tests at the moment; see [monomorphization](monomorphization.md).

For now, only type-level variables of kind `Int` can be specified.

### `union-as-sum`

Translates a union with two constructors to Microsail's built-in `ty.sum`, instead of to a `ty.union` of its own.
Because `ty.sum` is polymorphic, this also works for unions that are polymorphic in types,
which Microsail's `ty.union` cannot express.
All instances share the same representation: there is no need to monomorphize `option(int)` and `option(bits(3))` separately.

```lisp
(union-as-sum
 (option Some None)
 (result Ok Err))
```

Each entry names the union, the constructor that becomes `inl` and the constructor that becomes `inr`.
Because the constructors are named explicitly, unions whose names or constructor order
differ from Sail's `option` and `result` can be translated as well.

With the configuration above, Sail's

```sail
union option('a : Type) = { Some : 'a, None : unit }
union result('a : Type, 'b : Type) = { Ok : 'a, Err : 'b }
```

are translated as follows:

| Sail               | µSail                                                         |
|--------------------|---------------------------------------------------------------|
| `option(T)`        | `ty.sum T ty.unit`, i.e., `ty.option T`                       |
| `result(A, B)`     | `ty.sum A B`                                                  |
| `Some(x)`, `Ok(x)` | `exp_inl x`, printed as `exp_unop (uop.inl (σ2 := ...)) x`    |
| `None()`, `Err(x)` | `exp_inr` of `tt` or `x`, printed like `exp_inl`              |
| `match`            | `stm_match_sum`                                               |

Nested patterns inside the constructors (e.g., `Some(Foo(x))`) are not supported yet.
Functions that are polymorphic in types, such as `is_some : forall ('a : Type). option('a) -> bool`, are not supported by Microsail.
See the `tests/coq-tests/sum-unions-*` tests.

### Ignoring definitions

Ignored definitions are not translated; the log reports each one as skipped.
The option `ignore` selects them by name, in parts by kind of definition:

```lisp
(ignore
 (functions "undefined_*" "*_of_num" log2)   ; function definitions and their top-level type constraints
 (values initial_regstate)                    ; top-level let definitions
 (types regstate)                             ; type definitions
 (pragmas file_start file_end)                ; pragmas ($include_start, ...)
 (overloads))                                 ; all overloads: Sail resolves them
```

- **Patterns.** A name matches exactly, except that each `*` matches any text: `"undefined_*"` selects every name that starts with `undefined_`, `"*"` selects everything.
- **Exceptions.** `(except <names> ...)` among the names of a part exempts names from that part's patterns:

  ```lisp
  (ignore (functions "num_of_*" (except num_of_ExceptionType num_of_ext_exc_type)))
  ```

  An exception applies only to the patterns of the same part, in the same form: names that another form lists are still ignored.
- **Functions.** `functions` ignores both a function's definition and its top-level type constraint (its `val`).
  `function-definitions` and `type-constraints` ignore only one of the two.
- `(default-order false)` keeps Sail's `default Order` line, which is ignored by default.

Each form adds to the earlier ones.
To leave out everything that some functions do not reach, see [`translate-reachable-from`](#translating-only-what-is-reachable).
See `tests/coq-tests/ignore-functions-by-name`.

### Renaming identifiers

A Sail definition named like a Katamaran definition clashes in Rocq (`write_register` is already declared by `DefaultRegStoreKit`).
There is no automatic renaming scheme: the clash fails in Rocq until the configuration renames the identifier.

```lisp
(rename
 (read_register read_register_model)
 (write_register write_register_model))
```

* Every occurrence of the identifier in the output is renamed: its definition and all its uses.
* The other options (`ignore`, `exclude`, ...) still take Sail's names.
* Renaming one identifier to two different names is an error; each form adds to the earlier ones.

See `tests/coq-tests/model-008`.

### Excluding definitions together with their uses

Ignoring a function only drops its definition: its callers still call it, so they refer to a function that `machine.v` does not define.
*Excluding* a definition drops it and also rewrites every use of it. The configuration says what a use becomes:

```lisp
(exclude
 (as-no-op print_reg trace_write)      ; a call becomes the unit value
 (as-failure translate32)              ; a call becomes stm_fail
 (as-unconstrained pmp_allows)         ; a call becomes an unconstrained value
 (as-value (pmp_check "None()"))       ; a call becomes the given Sail expression
 (registers pmpaddr0 pmpcfg_n__17..63)) ; left out of Reg
```

- **No-op**: each call becomes the unit value `stm_exp (exp_val ty.unit tt)`. Only for functions that return `unit`, such as printing and tracing.
  A call to such a function that has another type stops the translation with an error.
- **Failure**: each call becomes `stm_fail τ "f is excluded by the configuration"`, for code that must be unreachable.
  Whether a failure is harmless depends on Katamaran's `fail_rule_pre`: when it is false, a contract must show that the failure cannot happen.
- **Unconstrained**: each call becomes an unconstrained value of the call's type τ, `stm_foreign (unconstrained τ) env.nil`.
  The generated program declares one foreign function family, `unconstrained (σ : Ty) : FunX ctx.nil σ`, whose `ForeignCall` semantics allows every value of σ, never fails, and leaves registers and memory unchanged.
  A proof about a caller must therefore hold for every value the call could return: the value is universally quantified, as undefined values are.
  The result does not depend on the arguments, and two calls can return different values. The arguments are still computed.
  (`unconstrained` has an implicit argument, a value of σ, which Rocq finds by type class search. It only shows that σ has a value, which `ForeignProgress` needs; it plays no part in the semantics.)
- **Value**: each call becomes the given Sail expression, parsed, then type-checked at the type of the call in the call's environment, and translated as if it were written there.
  Arguments with an effect are still computed (`let excluded_call_arguments = <arguments> in <expression>`); the others are dropped.
  For a function whose result is known or chosen, such as a platform setting (`sys_pmp_count` is `0`) or a check that is assumed to pass (`pmpCheck` is `None()`).
  An expression that does not parse or type-check stops the translation with an error.
- **Registers**: an excluded register is left out of `Reg`. Each read of it becomes an unconstrained value of its type, as above, and each write a no-op (the written value is still computed).
  A range `r__17..63` stands for the element registers `r__17` to `r__63` of a vector register `r` (see [Vector registers](#vector-registers)).
  Excluding `r` itself keeps it whole: it is not split, and left out of `Reg`.

An excluded function's definition and its `val` specification are not translated, as with `(ignore (functions ...))`.
The names are Sail's names. Each form adds to the earlier ones; excluding the same function in two different ways is an error.
The CHERIoT case study's [configuration](../case-studies/cheriot/configuration.sexp) uses each of them, with the reason for each exclusion.
See the `tests/coq-tests/exclude-*` tests. `as-value` takes pairs of the function's name and the expression.

### Translating only what is reachable

A model holds much that a proof does not need: printing, extensions that are not built, helpers that nothing calls.
Some of it may not translate, which breaks the generated Rocq although no proof would ever use it.
`translate-reachable-from` names the functions the translation starts from; the functions and top-level values they do not reach are ignored, as if `(ignore (functions ...) (values ...))` listed them:

```lisp
(translate-reachable-from step init_model)
```

- **What is reached** follows Sail's call graph (`Libsail.Callgraph`) of the program after all rewrites, the program that is translated: a function reaches what its body calls or reads, and so on.
- **Roots**: the functions named, and every register that is not excluded (a register's initial value can call a function).
  A root must be a function with a body that is neither ignored nor excluded; otherwise the translation stops with an error. Patterns are not allowed.
- **Cuts**: an ignored or excluded function or value is not translated, so what it calls is not reached through it.
  With `(exclude (as-no-op print_insn))`, the functions that only `print_insn` calls are left out too.
- **Types** are always kept, used or not.
- The plugin reports how many functions and values it left out; `VERBOSE=3` lists them.

Each form adds roots to the earlier ones. Without the option, everything is translated.
See `tests/coq-tests/translate-reachable-from`.

### Vector registers

Katamaran has no type for a vector of values. With `(split-vector-registers)` (off by default), a register whose type is a vector is split into one register per element:

```sail
register cfgs : vector(3, bits(8))
```

becomes the registers `cfgs__0`, `cfgs__1` and `cfgs__2` of type `bits(8)`, and two functions that pick an element's register by its index,
`cfgs__read(i)` and `cfgs__write(i, v)` (`if i == 0 then cfgs__0 else if i == 1 then ...`).
A read `cfgs[i]` or write `cfgs[i] = v` with an index known at compile time reads or writes the element's register; one with an index known only at run time calls `cfgs__read` or `cfgs__write`.
An initial value `vector_init(n, x)` becomes the initial value `x` of each element.
The elements keep the type that Sail gives them, as the element registers of Katamaran's hand-written `RiscvPmp` (`pmp0cfg`, `pmp1cfg`) do, but without re-encoding the elements.

Without the setting, every vector register is kept whole, as a hole in `Reg`.
With it, a vector register is still kept whole, with a warning, when the program uses it other than through its elements (passes it to a function, assigns it a vector), also in an ignored function;
when its length is not a constant; when its initial value is not one value for every element; or when the name of an element or of one of the functions is taken.
The configuration can exclude some of the elements (`(exclude (registers cfgs__2..3))`, see above), or the whole register.
See the tests `tests/coq-tests/vector-registers` and `tests/coq-tests/vector-registers-excluded-range`.

### Externs: muSail operations and foreign functions

A Sail *extern* is a `val` specification with an extern binding and no Sail body, such as
`val emod_int = pure {ocaml: "modulus", …, _: "emod_int"} : (int, int) -> int`.
A call to an extern becomes one of two things:

- **A muSail operation**, when the extern corresponds to one and the call's arguments allow it.
  The translator recognises an extern by its *binding key*: its binding for all targets (`_`), or else its binding for C (`c`), or else its Sail name.
  So sail-riscv's `val shiftl = pure {_: "shiftl"}` is recognised as Sail's `sail_shiftleft`.

  | binding key | becomes | condition |
  |---|---|---|
  | `shiftl`, `shiftr` | `bop.shiftl`, `bop.shiftr` (the amount converted as for `sail_shiftleft`) | amount or width known at compile time |
  | `shift_bits_left`, `shift_bits_right` | `bop.shiftl`, `bop.shiftr` | |
  | `sub_vec` | `bop.bvsub` | |
  | `sub_vec_int` | `bop.bvsub` (the integer converted as for `add_bits_int`) | |
  | `eq_anything` | `bop.relop bop.eq` | |
  | `vector_access` on bits | `uop.vector_subrange i 1` | index and width known at compile time |
  | `get_slice_int` | `uop.get_slice_int (n := w)` | width known, start 0 |
  | `sail_truncateLSB` | `uop.vector_subrange (n - m) m` | both widths known |

  Sail-named builtins that were already translated as operations (`sail_zero_extend`, `truncate`, `sail_shiftleft`, …) become foreign calls
  where they used to stay a call to an undefined function or become a hole (for example a width that is not known at compile time).
- **A foreign function** otherwise: a constructor of `FunX` with the extern's signature, and each call a `stm_foreign`:

  ```coq
  | popcount {kid__n : nat} : FunX [ "arg1" ∷ ty.bvec (kid__n) ] (ty.int)
  ...
  stm_foreign popcount (env.snoc env.nil (_::_) (exp_var "w"))
  ```

  The parameters are named `arg1`, `arg2`, …; a `unit` parameter stays, as for functions.
  The type-level integers of bitvector widths (and type variables) become implicit arguments, which Rocq infers at the call.
  Only the externs that some call is translated into a foreign call to get a constructor.
  An extern whose signature muSail cannot express (vectors, type applications, a result of a type variable's type) keeps the old translation, a `stm_call` to a function that `machine.v` does not define.

The semantics of a foreign function (`ForeignCall`, in `machine.v`) never fails and never changes the registers.
A `pure` extern leaves the memory unchanged; a `monadic` one may change it in any way.
Its result is either given by a Rocq term, or else *unconstrained*: any value of the result type, so that a proof about a caller must hold for every value the call could return (the value is universally quantified, as undefined values are).
Two calls to an unconstrained foreign function can return different values, even without arguments: a platform setting such as `plat_ram_base` is not a fixed constant unless the configuration gives it a term.

```lisp
(foreign-functions
 (semantics (gcd_int "Z.gcd arg1 arg2")
            (plat_ram_base "bv.of_Z 0x80000000"))
 (unconstrained pow2))
```

- `semantics` gives the result as a Rocq term, the body of
  `Definition semantics_<name> {kid__n : nat} (arg1 : Val σ1) … : Val τ := <term>.`
  The term refers to the arguments as `arg1`, `arg2`, …, to the type-level integers as `kid__n` (for `'n`), and can use `bv_width x`, the width of the bitvector `x`.
- `unconstrained` makes the result unconstrained, also when the translator has a default term.

Externs of Sail's library with a well-known meaning have a default term (by binding key; see `default_semantics` in `nanosail/NanosailToMicrosail/NanosailToMicrosail.ml`):
`emod_int`, `ediv_int` (Euclidean), `tdiv_int`, `tmod_int` (rounding towards zero), `pow2`, `min_int`, `max_int`, `abs_int`, `length` (the width), `count_leading_zeros`, `count_trailing_zeros`,
and, for the calls that do not become operations, `zeros` (`sail_zeros`), `shiftl`, `shiftr`, `get_slice_int`, `sail_truncate`, `sail_truncateLSB`, `zero_extend`, `sign_extend` and `vector_access`,
and the slices and updates whose indices are known only at run time (`v[i + 7 .. i]`, `[v with i + 7 .. i = x]`, `[v with i = b]` in a loop): `vector_subrange`, `vector_update_subrange`, `vector_update`.
All other externs (platform settings, memory and tag accesses, `cancel_reservation`, …) are unconstrained.
No foreign function reads the memory, so its contents cannot be observed; a term that reads it would need the writes to have a semantics too.
The names are Sail's names; giving a function two different semantics is an error.
See the tests `tests/coq-tests/externs-foreign-functions` and `externs-operations`.

### Functions polymorphic in a width or a type

A Sail function that is polymorphic in the width of a bitvector, or in a type, becomes one `Fun` constructor with the widths and types as implicit arguments,
in order of appearance in its signature, and one definition for all of them:

```coq
| extend_to {kid__n : nat} {kid__m : nat} : Fun [ "m" ∷ ty.int; "v" ∷ ty.bvec (kid__n) ] (ty.bvec (kid__m))
Definition fun_extend_to {kid__n : nat} {kid__m : nat} : Stm [ ... ] (ty.bvec (kid__m)) := ...
```

This is what Katamaran's RiscvPmp case study does by hand (`read_ram (bytes : nat)`); a contract can be proved once for all widths.
Rocq infers the arguments at each call. A width that only appears in an integer type (`int('n)`) needs none: `ty.int` has no index.

Sail's constraints on the widths become one implicit hypothesis, a boolean over `Z` under Katamaran's `IsTrue`:

```coq
| store_bytes {kid__p8_times_n : nat} {kid__n : nat}
    {H : IsTrue ((2 <=? Z.of_nat kid__n) && (Z.of_nat kid__n <=? 8) && (Z.of_nat kid__p8_times_n =? 8 * Z.of_nat kid__n))%Z}
    : Fun [ "width" ∷ ty.int; "data" ∷ ty.bvec (kid__p8_times_n) ] (ty.unit)
```

- Only the conjuncts that mention a width; their other size variables (`kid__n`, only in `int('n)`) become parameters too.
- Rocq proves the hypothesis at each call by type class search: Katamaran's hint computes it at concrete widths; the generated hint `sail_constraint` proves it with `lia` from the hypotheses in scope. It proves side conditions in the body the same way (a slice `data[15 .. 0]`).
- A size variable that Rocq cannot infer is passed by name, from the argument of type `int('n)`: `stm_call (store_bytes (kid__n := 4)) ...`.
  So is a size variable that only the result type mentions, when its size is known: Rocq would infer it from the type the context expects, but a `match` on the result fixes none.
  Its size comes from an argument or from an equation of the constraints: `vmem_read(..., 1, ...)` with `'p8_times_width == 8 * 'width` becomes `stm_call (vmem_read (kid__p8_times_width := 8) (kid__width := 1)) ...`.
  It is passed only at a constant size: a size over the caller's own size variables (`8 * kid__n`) need not be the same term as the type the context expects (`kid__p8_times_n`).
- In a branch where Sail's flow typing fixes a size variable (`if width == 4`), the branch is translated at that value:
  a `match` on `PeanoNat.Nat.eq_dec kid__n 4` gives the equality, each variable whose type mentions it is rebound with `sail_cast`, and the other arm (unreachable for Sail) is `stm_fail`.
  A branch fact that fixes no value (`if width <= 8`) is decided with `sail_decide`, so that `lia` can use it.
- A let-bound width that Sail's solver proves equal to a size variable (`8 * 'n`, `8 * ('p / 8)` with `'p == 8 * 'n`) is that variable.

Still, inside such a function:

- an extension or truncation of a bitvector whose width is a size variable is a foreign call to the extern (`sail_zero_extend`, …);
- a width that depends on the *value* of a parameter (`val f : forall 'n. (itself('n), …)` with `bits('n)` in its body) or that divides a size variable (`bits(8 * ('n / 8))`) is a hole (`NYI`), with a message that says so;
- a call to a function whose result type alone mentions a type variable (`internal_error : … -> 'a`), whose value is discarded, gets the type `unit`.

A union with a type parameter used at a bitvector of open width (`MemoryOpResult(bits('n))`) is one family indexed by the width,
`Inductive MemoryOpResult_bits (kid__n : nat)` with the tag `Umemoryopresult_bits (kid__n : nat)`; its uses at closed widths are the family at that width.
A function polymorphic in a type that such a union takes (`forall ('t : Type). MemoryOpResult('t) -> ...`) is copied per type it is called at when there are at most `(polymorphic-function-max-copies N)` such types (2 by default; a single copy keeps its name), and inlined at each call otherwise.
The type variable is replaced in the annotations of its parameters and body too, so a signature written inline
(`function is_load_store forall ('a : Type) . (access : MemoryAccessType('a)) -> bool`) works as well.
If a call can be neither inlined nor sent to a copy, the calling function is not translated, and the reason is listed with the untranslated definitions.
See the tests `tests/coq-tests/unions-width-family` and `tests/coq-tests/unions-type-parameter-functions-*`.

A struct with one numeric parameter is a record family indexed by it, as a union width family:

```sail
struct S('m) = { value : bits(8 * 'm), tag : bool }
```
```coq
Record S (kid__m : nat) : Set := MkS { S_value : bv (8 * kid__m); S_tag : bool }.
| Rs (kid__m : nat)                                (* in Records; EqDec via N * nat *)
ty.record (Rs 4)                                   (* S(4) *)
exp_record (Rs kid__n) [...]                       (* construction gives the index *)
stm_match_record (Rs _) ...                        (* field access: Rocq infers it *)
```

- Constructor and projections take the index implicitly (`MkS v t`, `S_value r`).
- A struct with several parameters, or a type parameter, is not a family.
- An alias with parameters is expanded: `mybits(8 * 'm)` is `bits(8 * 'm)`.
- Not yet: a field whose width Sail renamed in a signature (`bits(8 * 'n)` becomes `bits('p8_times_n)` by Sail's `toplevel_nexps`); Rocq sees `bv p` against `bv (8 * n)` and would need a cast.

See the tests `tests/coq-tests/records-width-family` and `tests/coq-tests/bitvectors-variables`.

Explicit monomorphisation (`monomorphize`) is unaffected.
See the tests `tests/coq-tests/size-parameters-implicit` and `tests/coq-tests/size-constraints-hypotheses`.

### Sizes known only at run time

A size can be known only at run time, such as the width of sail-riscv's LOAD instruction, a field of type `word_width = {1, 2, 4, 8}`.
Sail gives it an existential size variable (`int('ex#)`), which Rocq cannot name: the function gets an implicit argument `{kid__ex…# : nat}`
that no caller can supply, and whose `#` Rocq does not accept.

With `(enumerate-runtime-sizes)`, the code that depends on such a size is copied once per value it can take, with the value in place of the variable,
as Katamaran's hand-written RiscvPmp case study does with `mem_read 1`, `mem_read 2` and `mem_read 4`.
How depends on what binds the variable.

**A function parameter**: the function is split into helpers, one per value, and becomes a dispatcher that calls the helper for the parameter's value.

```sail
function clause execute LOAD(imm, width) = {
  let addr : bits(64) = sail_sign_extend(imm, 64);
  let value = read_mem(addr, width);                // bits(8 * width)
  x1 = sail_zero_extend(value, 64);
  true
}
```

becomes

```sail
function execute_LOAD_width_1(imm) = {
  let addr : bits(64) = sail_sign_extend(imm, 64);
  let value = read_mem(addr, 1);
  x1 = sail_zero_extend(value, 64);
  true
}
...                                                 // execute_LOAD_width_2, _4, _8

function execute_LOAD(imm, width) =
  if width == 1 then execute_LOAD_width_1(imm)
  else if width == 2 then execute_LOAD_width_2(imm)
  else if width == 4 then execute_LOAD_width_4(imm)
  else if width == 8 then execute_LOAD_width_8(imm)
  else { assert(false, "unreachable: width has no other value"); exit(()) }
```

- A function with several clauses or a guard, or whose parameters are not all variables (sail-riscv's `pm_transform_VA` takes `Virtaddr(vaddr)`), is not split: its parameter's statements are copied in place, as for a `let` below.
  So is a parameter whose size is not a size variable of the function (`int(2 * 'n)`), and a function whose split fails (more values than the maximum, or helpers that do not type-check).
- The helpers cover all values of the parameter's type, even where its uses are in a branch that rules some out.
- A helper is named after the function, the parameter and the value, and does not take the parameter (it takes `unit` if that was the only one).
  Size variables that the value fixes are replaced in its signature: a helper of `vmem_read_addr : forall 'width, ... -> result(bits(8 * 'width), ...)` at width 2 returns `result(bits(16), ...)`.
  Each helper can have a contract of its own.
- A parameter whose size is the function's own size variable (`width : int('width)`) can stay polymorphic (an implicit argument in Rocq).
  It is split only when a size inside the function depends on it: when fixing `'width` changes the values that size can take.
  sail-riscv's `vmem_read_addr` gets `in_page_bytes` from `split_on_page_boundary(vaddr, width)`, with `0 < 'p <= 'width`: 1 to 8 values in all, but only 1 at width 1.

**A `let` or a match arm**: the statements that depend on the size are copied in place.

```sail
let (in_page_bytes, next_page_bytes) = split_on_page_boundary(vaddr, 4);
if in_page_bytes == 1 then { ... 1 ... }
else if in_page_bytes == 2 then { ... 2 ... }
...
else { assert(false, "unreachable: in_page_bytes has no other value"); exit(()) }
```

- The copies cover the statements from the first one that uses the variable to the end of the one that contains its last use.
  When all uses are inside one `let`, block, `if` or `match` (not in its bound value, condition or matched value), the copies are made inside it: in each branch that uses the variable.
- A size with one value is replaced without copies.
- One variable is enumerated at a time, and the function is type-checked again before the next one, so that each size is enumerated with what Sail knows in its copy:
  inside the copy where `in_page_bytes` is 1 and the width 4, `next_page_bytes` can only be 3.

**For both:**

- Only in the listed functions, if the option lists any (the names of the Sail functions: the clause `execute LOAD` is the function `execute_LOAD`).
- The sizes considered are those of variables whose integer type `int(e)` depends on a size known only at run time (`int('ex#)`, `int('bytes)` where a pattern in the body names `'bytes`, as in `let ('n, 'bytes) = split(width)`, or `int(if 'b then 'p else 'width)` for a size chosen at run time), and that appear in a type other than an integer or a boolean (a bitvector, the result of a call).
  A size used only as an integer is left as it is: `ty.int` has no index.
- The values are those Sail's solver finds for the size, one after the other, until it shows there are no others; at most `(enumerate-runtime-sizes-max-values N)` (8 by default).
- A size with more values or without bounds, a variable that the copied statements bind again, or copies or helpers that do not type-check leave the whole function as it is (without helpers), with a warning;
  if the function is then not translated, the reason is added to its message in the list of untranslated definitions.

See the tests `tests/coq-tests/sizes-runtime-enumerated`, `tests/coq-tests/sizes-runtime-enumerated-listed`, `tests/coq-tests/sizes-runtime-helpers`, `tests/coq-tests/sizes-runtime-helpers-nested` (a recursive function, and helpers split again) and `tests/unit-tests/RuntimeSizesTests.ml`.

### Exceptions

µSail has no exceptions. An exception that a `try` catches is a value; any other `throw` fails.

- The *caught constructors*: those that the handlers of some `try` may catch.
  A handler pattern names its constructor (`Error_bad() => ...`); a catch-all that only rethrows (`e => throw e`) catches nothing, any other catch-all catches every constructor.
- A function *raises* if a call from the body of a `try` reaches it and a caught exception can leave it:
  it throws a caught constructor, or calls a raising function, outside a `try`.
- A raising function returns `ty.sum τ E` (`E` the exception type) instead of `τ`: `inl v` for a result, `inr e` for an exception.
  After each call to a raising function, `inr e` returns `inr e`: the rest of the function is skipped.
- `try { e } catch { ... }` matches the result of `e`: `inl v` is `v`, `inr e` runs the handlers.
  A constructor that no handler matches is rethrown.
- Fails (`stm_fail τ "failure"`), as before: a `throw` of a constructor no `try` catches, any `throw` in a function that does not raise, and `inr e` from a raising call in a function that does not raise.
- A function that does not raise keeps its type. With no `try`, every `throw` fails and nothing changes type.

```sail
function check(x) = { if x > 15 then throw(Error_bad()); x + 1 }
function foo(x) = try check(x) catch { Error_bad() => 0 }
```
```coq
Definition fun_check : Stm [ "x" ∷ ty.int ] (ty.sum ty.int (ty.union Uexception)) :=
  stm_match_sum (stm_if (x > 15) (inr Error_bad) (inl tt))     (* simplified *)
    "u" (stm_exp (inl (x + 1)))
    "e" (stm_exp (inr e)).
Definition fun_foo : Stm [ "x" ∷ ty.int ] ty.int :=
  stm_match_sum (stm_call check [x])
    "v" (stm_exp v)
    "e" (match e with Error_bad => 0 end).
```

See the tests `tests/coq-tests/exception-*`.

### Early returns

µSail has no early return, so a function's result must be the value of its body.
Sail's `early_return` rewrite removes the returns after which nothing else runs, and the returns in an `if` whose other branch can take the rest of the block.
The plugin's own rewrite `fold_early_returns` removes most of the others: the code after a statement moves into the branches of that statement that do not return,
and each `return v` becomes `v`.

```sail
function f(x : option(int)) -> int = {
  match x {
    Some(n) => return n,
    None()  => ()
  };
  let y : int = 1;
  y + 1
}
```

becomes

```sail
function f(x : option(int)) -> int =
  match x {
    Some(n) => n,
    None()  => { let y : int = 1; y + 1 }
  }
```

- The same holds for the branches of an `if`, the bodies of `let` and `var`, nested blocks, and returns nested in these.
- A return in the value that a `let` (or `var`) binds moves the `let`, with the code after it, into the branches of that value that do not return:

  ```sail
  let y : int = match x { Some(n) => n, None() => return 0 };
  y + 1
  ```

  becomes `match x { Some(n) => let y : int = n in y + 1, None() => 0 }`.
- Code after a `return` (or in a branch after which the function always returns, exits or throws) is dropped: it never runs.
- When several branches do not return, each gets a copy of the code after the statement.
- A variable that a branch binds, and that the moved code also uses for an outer variable, is renamed in that branch (`n` becomes `n_1`, the first such name not in use),
  so that the moved code still refers to the outer variable (the same holds for the variables of a branch that a `let` moves into):

  ```sail
  match x { Some(n) => use(n), None() => return 0 };
  n
  ```

  becomes `match x { Some(n_1) => { use(n_1); n }, None() => 0 }`.
- A function whose rewritten body does not type-check keeps its returns, with a warning.

See the tests `tests/coq-tests/early-return` and `tests/coq-tests/early-return-match`, and `tests/unit-tests/EarlyReturnsTests.ml`.

The returns that remain, most often a return inside a loop, are handled as [exceptions](#exceptions) of their own,
one channel per function (`Early_Return_Loop_f` for the returns of `f`, the prefix of the names the translation generates for them):

- A remaining `return v` in `f` throws `v`; a `try` around the body of `f` catches it and returns it, so `f` keeps its type.
- The helper of a loop that may return (it returns, or calls the helper of a loop that may) returns `ty.sum τ T`, with `T` the return type of `f`:
  `inl` when the loop finishes, `inr v` when it returns `v`. It calls itself only on `inl`, so the loop stops at the return.
- A call to the helper continues with the code after the loop on `inl`, and returns `inr v` on `inr v`.
- This runs when `f` is translated, before Sail's exceptions are handled: a helper that also raises a Sail exception returns `ty.sum (ty.sum τ T) E`,
  and a return inside a Sail `try` lifts that try's body and handler to `ty.sum τ T`.

```sail
function first_index_of(x, b) = {
  foreach (i from 0 to 7) { if x[i] == b then return Some(i) };
  None()
}
```
```coq
Definition fun_first_index_of_loop : Stm [ "i" ∷ ty.int; "bound" ∷ ty.int; "x" ∷ ty.bvec 8; "b" ∷ ty.bvec 1 ]
                                         (ty.sum ty.unit (ty.sum ty.int ty.unit)) :=   (* simplified *)
  stm_if (i <= bound)
    (stm_match_sum (stm_if (x[i] = b) (inr (inl i)) (inl tt))
       "u" (stm_call first_index_of_loop [i + 1; bound; x; b])
       "r" (stm_exp (inr r)))
    (stm_exp (inl tt)).
```

A function whose remaining returns the pass cannot handle (for example the assignment of a returning call to a variable whose type it does not know) is not translated, with a message that names the channel.
See the tests `tests/coq-tests/loops-return-*` and `tests/unit-tests/ExceptionsTests.ml`.

### Loops

A loop (`foreach`, `while`, `repeat`) becomes a call to a *helper function* that runs it by recursion; the loop is not unrolled.

```sail
function popcount(v : bits(8)) -> int = {
  count : int = 0;
  foreach (i from 0 to 7)
    if v[i] == bitone then count = count + 1;
  count
}
```
```coq
| popcount_loop : Fun [ "i" ∷ ty.int; "жbound0" ∷ ty.int; "v" ∷ ty.bvec 8; "count" ∷ ty.int ] (ty.int)

Definition fun_popcount_loop : Stm [...] (ty.int) :=
  stm_if (exp_var "i" <= exp_var "жbound0")
    (stm_seq (* the body: if v[i] == bitone then count = count + 1 *)
             (stm_call popcount_loop [exp_var "i" + exp_int 1; exp_var "жbound0"; exp_var "v"; exp_var "count"]))
    (stm_exp (exp_var "count")).

(* in fun_popcount *)
stm_let "жstart4" ty.int (stm_exp (exp_int 0))
  (stm_let "жbound0" ty.int (stm_exp (exp_int 7))
     (stm_assign "count" (stm_call popcount_loop [exp_var "жstart4"; exp_var "жbound0"; exp_var "v"; exp_var "count"]))) ;;
stm_exp (exp_var "count")
```

- The helper is named after its function: `f_loop`, or `f_loop1`, `f_loop2`, … if `f` has several loops; it precedes `f`.
- Its parameters are the local variables the loop uses without binding them: first those it only reads, then those it assigns.
  A `foreach` helper takes the loop variable, the bound and the step (unless it is a literal) first.
- Its result is the assigned variables: `unit`, the value, or a tuple (`ty.prod` for two); the call assigns them back.
  The body assigns the helper's own parameters.
- `foreach`: counts up while `i <= bound`, or down (`downto`) while `i >= bound`, by the step; the bounds and the step are evaluated once, before the loop, as in Sail.
- `while c do body`: `if c then (body; recurse) else result`. `repeat body until c`: `body; if c then result else recurse`.
- A helper takes the widths of its parameters' types implicitly, and the constraints of its function that are over them.
- Why a function and not unrolling: a proof gives the helper one contract, the loop invariant, and symbolic execution uses it at the call
  instead of executing every iteration (an unrolled `foreach` over 32 bits whose body branches has up to 2^32 paths).

See the tests `tests/coq-tests/loops-*`.

### Patterns in function parameters

A parameter that is a pattern rather than a name, such as a constructor, a struct or a nested tuple,
becomes a fresh parameter `arg#0`, `arg#1`, …, and the body starts by matching it against the pattern.
Parameters that are names keep their names.

```sail
newtype regidx = Regidx : bits(5)

function wX_bits (Regidx(i) : regidx, data : bits(32)) = sail_zero_extend(i, 32) + data
```
```coq
Definition fun_wX_bits : Stm [ "arg#0" ∷ ty.union Uregidx; "data" ∷ ty.bvec 32 ] (ty.bvec 32) :=
  stm_match_union_alt_list Uregidx (stm_exp (exp_var "arg#0"))
    [ existT KRegidx (MkAlt (pat_var "i") (* the body *)) ]
    Logic.I.
```

- A `newtype` is a union with one constructor, here `Uregidx`; it is not erased.
- Patterns that can fail to match (a literal, one constructor of several) never reach this step:
  Sail's own rewrites turn them into a match with a failure branch, on a parameter `merge#var` or `p0#`.

See the tests `tests/coq-tests/parameter-pattern-*`.

### Matches whose first case always applies

A `match` whose first case is a variable or a wildcard is that case, whatever the type of the matched value: the case always applies, and the cases after it are never reached.
`match v { s => Wrap(s) }` becomes `let s = v in Wrap(s)`, and `match v { _ => false }` becomes `false`.
Other matches on a bitvector, a bit, an `int`, a `nat`, a range, a `string` or a struct are not supported; matches on literals usually do not reach the translation, as Sail turns them into `if`s.

Sail's mappings produce such matches on bitvectors:

- A mapping that wraps bits in a `newtype`, such as `mapping encdec_reg : regidx <-> bits(5) = { Regidx(r) <-> r }`:
  backwards, its only case takes any bits.
- The last case of a decoder, such as `Illegal(s) <-> s`, when it comes right after a case that decodes a field with another mapping (`encdec_reg(rs1)`).
  Sail splits a decoder at each such case, so the last case ends up alone in a match that Sail does not turn into an `if`.

See the tests `tests/coq-tests/match-single-case`, `mapping-newtype-field` and `mapping-fallback-after-mapping-field`.

### Source locations

Sail puts the paths of its files into strings, as it got them on its command line: `__FILE__`, `__LOC__`, the message of an `assert` without one,
and the `assert` it adds to a match that is not exhaustive (`"Pattern match failure at ..."`).
The translation writes these paths relative to the model, so that the generated Rocq is the same wherever the Sail files are:

- a file of Sail's library (included with `$include <...>`) as in its `$include`: `<vector_dec.sail>`;
- any other file relative to the model's root: the longest common directory of the model's files (those with definitions or expressions, other than the library's).
  The root is not where Sail runs, so that the output also does not depend on how the files are given (absolute, or relative to some directory).

```coq
(* sail --katamaran ... /home/user/cheriot-sail/src/*.sail /home/user/cheriot-sail/sail-riscv/model/main.sail *)
stm_assert (exp_var "ga#3328") (exp_string "sail-riscv/model/riscv_insts_zbkb.sail:47.27-47.28")
```

- The plugin's rewrite `relative_source_paths` does this in the string literals of the AST.
  The Sail location of an untranslated definition (the template variable `untranslated-definitions`) is written the same way.
- A path counts only as a whole, not as part of a longer file name.
- Sail's and the plugin's own messages (errors, warnings, logs) and the AST of [`annotate-functions-with-ast`](#annotate-functions-with-ast) keep the paths as given.

See `tests/template-tests/007` (Sail runs on an absolute path), `tests/coq-tests/source-locations-relative` and `tests/unit-tests/SourcePathsTests.ml`.

### Source maps

`(source-map FILE)` writes a source map to `FILE`, relative to the directory in which Sail runs: a JSON file that links the generated Rocq to the Sail code,
for tools such as an editor extension. The generated Rocq is the same with or without it. Off by default.
The map of an earlier run is removed before the outputs are written, so a translation that fails leaves no map.

```lisp
(source-map katamaran.map.json)
(source-map-statements false)      ; only definitions, no statements
```

For each function body, type, register and value in the outputs, the map says which Sail definitions it is translated from,
for each statement of a body, which Sail code it comes from, and for each called function, register read or written, type and constructor, which definition it refers to.
`(source-map-statements false)` leaves the statements out, which makes the map smaller; they are in by default.

[Source maps](source-map.md) describes the format, and what has no span (record fields, the base module's declarations of types, the text of templates, comments).

## Template Files

The option [`templates`](#templates) names the template files; each one produces an output file.

A possible template file would be

```text
O tempora

(*<
  "some generated text"
>*)

O mores
```

After processing, the corresponding output file will contain

```text
O tempora

some generated text

O mores
```

Template files are processed line by line.
Lines outside a block are copied to the output file; each block is replaced by what it generates, followed by a newline.
A block starts with a line `(*<` and ends with a line `>*)`, which are Rocq comments, so that a template is a valid Rocq file
(the option `template-block-delimiters` changes them).

A block contains S-expressions, as in the configuration file, and generates their texts one after the other:

* an output name, replaced by that output:
  * `base-translation`, `program-translation`: the translation of the base module and of the program module;
  * `program-requires`: the libraries the program module needs (see below); `program-translation` must come after it in the same template;
  * `base-html-translation`, `program-html-requires`, `program-html-translation`: the same, as HTML ([HTML generation](./html-generation.md));
  * `untranslated-definitions`: the untranslated definitions (their Sail source and locations), escaped so that they are valid inside a Rocq comment;
  * `ignored-definitions`: the ignored definitions;
  * `argument-types-of-polymorphic-function-calls`: see [monomorphization](./monomorphization.md);
* a string, copied as it is;
* `(when untranslated-definitions <contents> ...)`: the contents if there are untranslated definitions, else nothing.

The templates of the tests and case studies, such as `case-studies/cheriot/base.template.v`, are

```coq
(*<
  base-translation
>*)

(*<
  (when untranslated-definitions "(* UNTRANSLATED_DEFINITIONS: the Sail definitions below have no translation *)")
>*)
```

The outputs and conditions are defined in `Templates.Outputs`; a finer-grained output needs a new name there.

A Sail name can also be the name of a definition in a library the generated Rocq imports, such as a type `size` or a constructor `Half` (stdpp),
or a constructor `In` (Stdlib's lists). In Rocq, the name imported last wins, so the libraries must be imported before the generated definitions:

* `base-translation` imports its libraries before its definitions, and writes stdpp's names in full (`finite.Finite`).
* The program module needs more libraries. `program-translation` does not import them: the output `program-requires` does,
  and the template puts it above its `Require` of the base library:

  ```coq
  (*<
    program-requires
  >*)

  Require Export base.

  (*<
    program-translation
  >*)
  ```

  A template with `program-translation` but without `program-requires` before it is an error.
  A template with both translations puts `program-requires` above `base-translation`; after it, it is an error.
  With [`preserve-file-structure`](#preserve-file-structure), the files the translator writes besides the template's output start with these libraries.

See `tests/coq-tests/names-of-library-definitions`.

If generating a template's output fails (an error in a block, or in the translation), the output is still written, so that it shows what was generated,
but it ends with a comment that gives the error and `Check translation_failed.`, so that Rocq does not compile it; Sail then stops with the error.
The outputs of the templates after it, and with [`preserve-file-structure`](#preserve-file-structure) the declarations and the files in `Machine/`
of an earlier run, are replaced by that comment and command, so that none of them compiles with the text of an earlier run.
An output that is not a Rocq file (`.v`), such as an HTML one, gets an HTML comment instead.

## Verbosity Level

The verbosity level can be set using the environment variable `VERBOSE`:

```bash
$ VERBOSE=0 sail ...
```

* `VERBOSE=0`: quiet mode. Suppresses all logging.
* `VERBOSE=1`: only errors are shown.
* `VERBOSE=2`: only errors and warnings are shown. This is the default.
* `VERBOSE=3`
* `VERBOSE=4`: maximum level.

See `LogLib.VerbosityLevel` for more detailed information.

## HTML Generation

See [dedicated page](./html-generation.md).

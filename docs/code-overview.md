# Code Overview

## Project Structure

This repository contains six projects:

* `monads`: a small library providing a number of monads used by the Sail backend.
* `common`: what every part of the translator shares: the extensions of `Base`, documents and their printing, the configuration, logging, identifiers and the helpers for Sail's AST. The other libraries and the unit tests open it, so its modules are used by their own names; the plugin names them in full (`Sail_katamaran_common.Configuration`).
* `sail_rewrites`: relies on `common` and `monads`; the plugin's own Sail-to-Sail rewrites.
* `nanosail`: relies on `common`, `sail_rewrites`, `microsail` and `monads`; the nanosail AST, the translation of Sail into it (`SailToNanosail`) and its translation into microsail (`NanosailToMicrosail`). Inside it, `Ast` is nanosail's AST and microsail's is `Microsail.Ast`.
* `microsail`: relies on `common` and `monads`, not on `nanosail`; the microsail AST (`Ast`), its printing as Rocq (`Rocq`), and the templates.
* `sail_plugin`: a very small project that imports `nanosail`, `microsail` and `sail_rewrites` and registers itself with Sail as a plugin. It translates Sail into nanosail, nanosail into microsail, and gives the microsail program to the templates.

They form two opam packages: `monads`, and `sail_katamaran_backend` with the plugin and the four libraries it embeds (`sail_katamaran_backend.common`, `.sail_rewrites`, `.microsail` and `.nanosail`).

The libraries depend on each other in one direction only, and dune enforces it:

```text
sail_plugin ──▶ nanosail ──▶ microsail ──▶ common, monads
                   │
                   └──────▶ sail_rewrites ──▶ common, monads
```

A library holds the translation that produces the next language: nanosail holds both the translation of Sail into nanosail and that of nanosail into microsail.
microsail knows nothing of nanosail: its AST has its own vocabulary (kinds, numeric expressions, ...), and its printer and templates take a microsail program only.

**Note regarding dependencies**
When Sail loads the plugin, it does not automatically also load the dependencies needed by this plugin.
It is therefore necessary to statically link nanosail's dependencies.
See the `dune` file for the plugin project (`embed_in_plugin_libraries`).

## Translation Overview

The translation takes place in three phases:

* Sail is translated into nanosail, an intermediate language bridging Sail and muSail (`Nanosail.SailToNanosail`).
* Nanosail is translated into microsail, which decides every muSail construct (`Nanosail.NanosailToMicrosail`).
* Microsail is printed as Rocq (`Microsail.Rocq`): user-provided templates describe which part goes where in which file (`Microsail.Templates`).

```text
Sail ──SailToNanosail──▶ nanosail ──NanosailToMicrosail──▶ microsail ──Rocq, Templates──▶ .v files
```

The plugin (`sail_plugin/sail_plugin_katamaran.ml`) runs the three phases in turn.

Where things are:

* `sail_plugin/`: registers the `--katamaran` options with libsail; `Rewrites.ml` selects the Sail rewrites that run before translation, and lists the plugin's own rewrites, which run after Sail's.
* `sail_rewrites/`: the plugin's own Sail-to-Sail rewrites, a library of their own (`Sail_katamaran_rewrites`): `ConstantTypeConditionals.ml` (folds `if 32 == 32 then 34 else 64` in types to `34`), `EarlyReturns.ml` (removes early returns by moving the code after a statement into its branches that do not return), `RelativeSourcePaths.ml` (writes the paths of the Sail files in string literals relative to the model), `VectorRegisters.ml` (with `split-vector-registers`, a register whose type is a vector becomes one register per element, `cfgs__0`, ..., with the functions `cfgs__read` and `cfgs__write` for the indices known only at run time; it adds and removes definitions, which the `recheck_defs` after these rewrites type checks) and `RuntimeSizes.ml` (with `enumerate-runtime-sizes`, copies the code that depends on a size known only at run time once per value of the size: a function per value for a parameter, in place for a size bound inside).
  The rewrites that follow change only the functions that are translated (`FunctionClauses.ml`: not ignored functions, not top-level lets), and each type checks what it changes; a final `recheck_defs` and `attach_effects` after them bring the types and effects around the changes up to date:
  `AssertMessages.ml` (an assert message becomes a literal: its value if it is known at compile time, such as a top-level string value or a concatenation of known parts, and a fixed message otherwise), `ExcludedCalls.ml` (`exclude-functions-as-value`), `SolvedIndices.ml` (slice indices that Sail's solver knows become literals), `ConstantConditions.ml` (an `if` whose condition is known becomes its live branch: a literal, a comparison of known integers, or a condition without an effect whose type, once typed again, is `bool(true)` or `bool(false)`), `RuntimeWidths.ml` (bitvectors of run-time width under a truncation or zero extension become shifts and masks) `ParameterPatterns.ml` (a parameter that is a pattern, such as `Regidx(i)`, becomes a fresh parameter that the body matches on), `RegisterSetters.ml` (a call to a bitfield setter with a register reference, `_set_Status_IE(ref status, v)` from `status->IE() = v`, becomes `status = _update_Status_IE(status, v)`), `TupleParameters.ml` (the single parameter `merge#var` that Sail's `merge_function_clauses` gives a scattered function becomes one parameter per argument) and `UnionPolymorphicFunctions.ml` (a function polymorphic in the type parameter of a union that the translation specialises is copied per type it is called at, or its calls are inlined; the copies go into the program). `SailExpressions.ml` holds their helpers, `UnionTypes.ml` the helpers shared with `SailToNanosail.UnionInstances`, and `IgnoredDefinitions.ml` decides which definitions the configuration ignores.
* `common/SourcePaths.ml`: the paths of the model's Sail files (root, Sail's library) and how the translation writes them (see [Source locations](usage.md#source-locations)).
* `nanosail/SailToNanosail/Translate/`: one translator per Sail construct. The largest is `Function.ml`, which turns Sail expressions into muSail statements and carries the expected type along.
  A loop becomes a recursive helper function (`statement_of_loop`); the `TranslationContext` collects the helpers of the function being translated, and `Translation.translate_definition_and_loop_functions` emits them before it.
  For every branch, `specialise_branch` asks Sail's solver whether the branch is dead and which size variables it fixes; `BranchConstraints.ml` limits these queries to what the branch's added constraints can change (each query starts `z3`).
* `nanosail/Ast/`: the nanosail AST. Expressions and statements are separate, as in muSail; numeric expressions and constraints are kept.
  `TypeLevelParameters.ml` decides a function's implicit arguments in Rocq (its size and type variables), which of them Rocq infers at a call, and which constraints become a hypothesis; `microsail/Rocq/TypeLevelParameterPrinting.ml` prints them.
  `Extern.ml` decides which externs of the program can become foreign functions (a `FunX` constructor), computed once per program; which of them do depends on the calls (`microsail/Rocq/ForeignFunctions.ml`).
  `TypeFamily.ml` decides which unions and records are width families (one size parameter, `Record S (kid__m : nat)`); the translation records the decision in microsail (`TypeDef.Variant.family_parameters`, `TypeDef.Record.family_parameters`).
* `microsail/Ast/`: the microsail AST, what the translation from nanosail decides before it is printed. `NanosailToMicrosail.of_program` translates the whole program into a `Program.t` (purely, given the program-level facts in `context`, computed once by `NanosailToMicrosail.context_of_program`):
  types (`Ty.ml`, Katamaran's `Ty`), expressions (`Exp.ml`, its `Exp`) and statements (`Stm.ml`, its `Stm`);
  values (`Val.ml`); registers (`Reg.ml`); type definitions (`TypeDef.ml`), with the EqDec instance each gets (`EqDecPlan.ml`: numbered, via its tag, or `Derive EqDec` with `NoConfusion`, and how the tag types are compared);
  functions (`Fun.ml`: a declaration per `Fun` constructor, a definition per body, one per monomorph of a polymorphic function, with the signature Rocq gets) and the foreign functions their bodies call (`Foreign.ml`, with their semantics);
  the Sail definitions that the generated code only lists: ignored ones, and those nanosail could not translate (`Untranslated.ml`).
  Microsail has its own kinds, type quantifiers, numeric expressions and constraints, sum sides and comparisons (`Kind.ml`, `TypeQuantifier.ml`, `Numeric.ml`, `SumSide.ml`, `Comparison.ml`, `Signedness.ml`), which `NanosailToMicrosail.Vocabulary` converts nanosail's into, so that the printer does not depend on nanosail.
  `ConstructorFields.ml` packs the fields of a union constructor into one value (unit, the field, a pair or a tuple).
  Every size is decided there (`NanosailToMicrosail.decide_size`: simplified, abbreviations inlined, or a hole), inside a type or not (an operator's width, a record family's index, a named size argument); inside a function, the size variables its signature binds are known (`NanosailToMicrosail.inside_function`).
  The translation classifies every call, with the compile-time integers in scope where it is: a call with its callee (`Stm.callee`, with its named size arguments), a foreign call, or a builtin, which becomes muSail's unary and binary operators (`Exp.unary_operator`, `Exp.binary_operator`), a literal, an assertion (`Stm.Assert`) or a hole.
* `nanosail/NanosailToMicrosail/`: the translation of nanosail into microsail, `NanosailToMicrosail.ml`, and the modules that decide for it, each about one kind of construct; `NanosailToMicrosail.ml` exports them for the unit tests.
  `Signatures.ml` keeps each function's signature, computed once per program; `NanosailToMicrosail` reads it from its context (`Signatures.find`).
  `NamedSizeArguments.ml` decides which size variables a call passes by name, such as `(read (kid__p := 16) (kid__n := 2))`, and at which sizes.
  `Specialization.ml` decides what a branch that Sail's flow typing specialises decides in Rocq (`PeanoNat.Nat.eq_dec kid__n 8`, `sail_decide`) and which `sail_cast` steps its variables and result need; `NanosailToMicrosail` decides it for each branch (with the size variables the function binds) and builds it from microsail nodes (`Stm.DecideEquality`, `Stm.DecideFacts`, `Exp.Cast`, lets and `stm_fail`).
  `Sizes.ml` decides what a size (a bitvector width, a vector length, a family index, a named size argument) becomes before it is printed: numeric type abbreviations inlined (with `inline-definitions-in-notations`) and, inside a function, which sizes are holes (an unbound size variable, a division of one).
  `Bitvector.ml` decides how a bitvector expression `[b, 0b1, 0b0, c]` is built: one literal if every bit is known, otherwise runs of known bits (`0b10`) and the other elements, which `NanosailToMicrosail` concatenates with `bop.bvapp`.
  `ValueNames.ml` decides the Rocq names of the top-level values (Sail lets), once per program: a value that shares its name with a type gets `_value` (`width_value` next to `type width`), because Rocq has one namespace; a name that two types have is an error.
  `InlinedScrutinee.ml` decides when `let x = S in match x {…}` becomes `match S {…}` (the cases do not use `x`); `NanosailToMicrosail` makes the match.
  `CompileTimeIntegers.ml` evaluates integer expressions and statements known at compile time (literals, `+ - *`, local variables bound to a known value, top-level values), and decides what each binder binds (`of_let_binder`, `bind_unknown`); `NanosailToMicrosail.of_statement` keeps the local variables in scope at each call.
  `BuiltinCalls.ml` decides what a call to a Sail builtin becomes (an operation, a literal, a call, a foreign call or a hole): the builtins that make or change the width of a bitvector (`sail_zeros`, `sail_ones`, `sail_zero_extend`, `sail_sign_extend`, `truncate`), the builtins that are one muSail operator (`add_bits`, `not_bool`, ...), the shifts, `add_bits_int`/`sub_vec_int`, the slices (`subrange_bits`, `update_subrange_bits`, the externs bound to `vector_access`, `get_slice_int`, `sail_truncateLSB`), `bitvector_concat`, `make_the_value`/`size_itself_int` and `sail_assert`. `of_sail_name` and `of_extern_binding` say which builtins it covers; `NanosailToMicrosail` turns what it decides into muSail operators.
  `ForeignCalls.ml` classifies a call to a builtin or an extern given what is known at compile time (`classify`, with `BuiltinCalls`): an extern becomes a foreign call unless it is bound to an operation it can be. `NanosailToMicrosail` classifies every call with it, and `NanosailToMicrosail.foreign_functions` collects the foreign functions from the translated bodies (`Stm.foreign_functions`), which `FunDeclKit` and `ForeignKit` print.
* `microsail/Rocq/`: prints microsail as Rocq; it decides nothing about the program. `Katamaran.ml` takes the microsail program, which the plugin translates (`NanosailToMicrosail.of_program`) before it processes the templates, and every template block prints from it: `Type.pp_ty`, `Expressions.pp_exp`, `Statements.pp_stm`, `ValueDefinitions`, `Registers`, `Types/`, `EqDec.ml`, `BaseModule.ml` and `ProgramModule/` (`FunDeclKit`, `FunDefKit`, `ForeignKit`). `FunctionCalls` only prints calls. `GenerationContext` (GC) only collects what printing produces: annotations, comments, the holes and their numbers, and failures with their Sail locations.
  With `preserve-file-structure`, `FileStructure.ml` decides which Sail file each function belongs to and which file in `Machine/` that becomes,
  and `ProgramModule.generate_files` splits the program into declarations, one file per Sail file, and the program module.
* `common/Configuration.ml`: the configuration options and how they are read; `ConfigurationFile.ml` reads the S-expression files (with `parsexp`), `NameFilter.ml` the name patterns of `ignore` ([configuration file](usage.md#configuration-file)).
* `microsail/Templates/`: replaces the `(*< ... >*)` blocks in templates; `Outputs.ml` defines what a block can generate (`base-translation`, `program-translation`, ...).
  `AdditionalFiles.ml` writes the files of `preserve-file-structure` that no template produces (`machine_decl.v`, `Machine/*.v`), once all templates are processed.
* `microsail/SourceMap/`: the [source map](source-map.md). `Writer.ml` writes it from the spans that rendering reports (`OutputFile.ml`: a file the templates wrote, with its spans);
  `LocationCoverage.ml` logs how many statements have a Sail location. The printer annotates what it prints with origins (`common/SourceOrigin.ml`, `PP.annotate_origin`);
  `common/Document/Span.ml` and `SpannedText.ml` say where they end up; `common/SourceLocation.ml` converts Sail's locations.
* `common/ExtBase/`: extensions to Jane Street `Base`, which the code uses instead of the OCaml standard library.

## nanosail's `Ast` Module

The `Ast` module of the `nanosail` library contains all definitions related to the nanosail intermediate language.
Microsail's is `Microsail.Ast` (see [Nanosail to muSail](#nanosail-to-musail)).
When Sail and muSail disagree in their representations, nanosail tends to side with muSail.

* Nanosail makes the distinction between expressions and statements the same way muSail does.
* Nanosail keeps track of some extra information that cannot be directly translated to muSail,
  such as numeric expressions and constraints, which come in handy for monomorphization.
* Similarly to Sail, a nanosail program (see `Ast.Program.t`) consists of a series of definitions.
  See `Ast.Definition` for which types of definitions exist.

```text
Ast
├── Program                   the definitions of a program, and the argument types of its polymorphic calls
├── Definition
│   ├── Type                  Variant, Sum, Enum, Record, Abbreviation
│   ├── Function              name, type, body and monomorphs
│   ├── FunctionType          the parameter and result types (more in the TopLevelTypeConstraint)
│   ├── TopLevelTypeConstraint  Sail's val: the full type of a function
│   ├── Register, Value
│   ├── Untranslated          a Sail definition that could not be translated
│   └── Select                selectors to look definitions up
├── Statement ──▶ Expression ──▶ Value, UnaryOperator, BinaryOperator
├── Type ◀──▶ TypeArgument ◀──▶ Numeric.Expression, Numeric.Constraint (refinement types)
├── Kind                      the kind of a type-level variable: Int, Bool or Type
├── TypeQuantifier            forall (x1 : kind) ... (xn : kind)
├── SumSide                   inl or inr of muSail's ty.sum
├── Extern                    which externs can become foreign functions
├── TypeFamily                which unions and records are width families
├── TypeLevelParameters       a function's implicit arguments and hypotheses in Rocq
└── Renaming                  renaming variables in statements and expressions
```

## Sail to Nanosail

All Sail to nanosail translation logic is grouped in the `SailToNanosail` module.
To assist in the translation, we defined a monad `TranslationContext`, which is basically a combination of the State and the Result monads.
It provides the following functionality:

* It can generate unique identifiers using `generate_unique_identifier` and `generate_unique_identifiers`.
* It keeps track of all translated definitions.
  * `store_definition` adds a new definition to the list.
  * `lookup_definition`/`lookup_definition_opt` looks for a definition that satisfies a predicate.
    Useful predicates are readily available in `Ast.Definition.Select`.
  * Other helper functions such as `lookup_register_type`, `is_register`, `lookup_variant_by_constructor` are also available.
* It keeps track of calls made to polymorphic functions (`register_polymorphic_function_call_type_arguments`), which is useful for reporting them to the user
  so that they know which monomorphizations to ask for.
* There are two types of failures: `NotYetImplemented` and `Failure`
  * A `Failure` causes the translation to be halted and should be used sparingly.
  * Each Sail definition is translated in turn.
    When a `NotYetImplemented` is signaled, the current definition being translated is given up on:
    a `Ast.Definition.UntranslatedDefinition` gets registered and the translation process moves on to the next definition.

```text
SailToNanosail
├── TranslationContext        the monad: definitions, unique identifiers, failures
├── Prelude                   pre-existing definitions
├── UnionInstances            specialises unions with a type parameter; leaves out the functions that stay polymorphic in one
└── Translate                 one translator per Sail construct
    ├── Function              functions, expressions and statements
    ├── Match                 matches: the pattern trees
    ├── BranchConstraints     what Sail's solver is asked about each branch
    ├── Type, TypeQuantifier, Numeric, Literal, Identifier
    ├── TypeDefinition        Enum, Variant, Record, TypeAbbreviation
    └── Register, ValueDefinition, TopLevelTypeConstraint
```

## Nanosail to muSail

`Nanosail.NanosailToMicrosail.of_program` translates a nanosail program into microsail (`Microsail.Ast.Program.t`).
It is a pure function: what it needs to know about the whole program is computed once, in its `context` (`context_of_program`).
It decides everything: which muSail construct each part becomes, every size, and what cannot be translated,
which becomes a hole (such as `Ty.Hole`, or a size `Hole { message }`) or a failure in microsail.

`Microsail.Rocq` prints microsail and decides nothing about the program.
`Rocq.Katamaran` takes the microsail program, and each template block (see `Microsail.Templates`) prints a part of it.
Printing runs in a monad, `GenerationContext`, which collects what printing produces:

* the comments and annotations of the generated code, grouped in blocks (see below);
* the holes, numbered, with the OCaml location that made them (`not_yet_implemented`);
* failures, with the Sail location (`with_sail_location`) and the construct being printed (`with_context`);
* the Sail definitions that generated code comes from, which it shows as comments (`add_original_definition`).

Generated code can also be annotated with the functions involved in generating it (a bit like a stack trace).
This is not part of `GenerationContext`, but of `PP` (`PP.annotate`), see below.

### Blocks

Generated code can be annotated with comments:

```coq
(* Some comments *)
Some generated code
```

This can be achieved by defining a block and making a call to `add_comment` inside of it:

```ocaml
GenerationContext.block begin
  let* () = add_comment @@ PP.string "Some comments"
  in
  PP.string "Some generated code"
end
```

`add_comment` will attach comments to the current block.
Blocks can be nested.
Comments and annotations are always attached to the current innermost block.

One can also add annotations, which are basically numbered comments:

```coq
(*
  Some comments
  
  [1] An annotation
  
  [2] Another annotation
*)
Some generated code, a reference to annotation 1 and annotation 2.
```

is generated by

```ocaml
GenerationContext.block begin
  let* () = add_comment @@ PP.string "Some comments"
  and* ref1 = GenerationContext.add_annotation @@ PP.string "An annotation"
  and* ref2 = GenerationContext.add_annotation @@ PP.string "Another annotation"
  in
  PP.format "Some generated code, a reference to annotation %d and annotation %2" ref1 ref2
end
```

These numbered annotations are often used to leave "not-yet-implemented holes" in the translation:

```ocaml
let translate_bool (b : bool) : PP.t GenerationContext.t =
  match b with
  | true  -> GenerationContext.return @@ P.string "true"
  | false -> GenerationContext.not_yet_implemented [%here]
```

## Logging

The `Logging` module can be used to log messages.
We currently support four levels (error, warning, info, debug).
Using the environment variable `VERBOSE` one can choose
up to which level log messages should be shown:

* `VERBOSE=0`: quiet mode, no logging takes place.
* `VERBOSE=1`: only errors are shown.
* ...
* `VERBOSE=4`: all messages are printed.

## F-Expressions

OCaml does not provide a standard way of converting values to strings.
Originally we intended to implement all kinds of `string_of_` functions
but the one dimensional nature of strings impeded readability.

F-Expressions are more structured than plain strings and allow for better pretty printing.
Apart from integers, booleans, strings and lists,
F-expressions have function application written
`Head[pos1, pos2, ..., keyword1=val1, keyword2=val2], ...`.
See the `FExpr` module for more details.

We defined `to_fexpr` functions for most types, which can be helpful for debugging.
A `FExpr.pp_diff` function is available to highlight differences
between two F-expressions, which is useful while testing.

## `PP`

The `PP` module offers limited pretty print functionality.
Originally, the more powerful `PPrint` module was used, but we wanted to be able
to annotate each generated piece of text with information about which
functions were responsible for its generation.
Later, we also added support for decoration: foreground/background colors, bold, underline, ...
An annotation holds the OCaml locations that the HTML output shows, and the origins that the [source map](source-map.md) links to Sail (`PP.annotate_origin`, `PP.to_string_with_origins`).

```ocaml
horizontal [
  string "Charles";
  space;
  vertical [ string "Jason"; string "Henry" ]  
]
```

gives

```text
Charles Jason
        Henri
```

## `StringOf` Module

This module was originally meant to group all `string_of_` functionality
but ultimately ended up only providing this functionality for Sail types.

Most of the functionality has been taken straight from `Libsail`.
Having our own module, however, allowed us to add string conversions
for types neglected by `Libsail` (e.g. `aval`) and customize the conversion
if we felt the `Libsail` implementation fell short.

For our own types, we preferred defining `to_fexpr` functions in their respective modules,
e.g., `Ast.Type.to_fexpr` for nanosail types.

## Coding Style

Below we justify our coding style, which may be considered to be rather unidiomatic.

### No wildcards

We shied away from using wildcards in match expressions, instead opting to handle each case explicitly.
Whenever a type is extended with a new case (something that was expected to occur frequently as development progressed),
a simple rebuild would lead the compiler to point out all the locations in the code that required an update to deal with this new case.

**Note**
This has somewhat been thwarted by what seems to be a bug in the OCaml compiler:
it happened more than once that the build process simply got stuck until typing errors were fixed.

### Module per Type

Many types are defined in their own personal module.
We felt this led to much cleaner code:

* No prefixes necessary for constructor: `E_Variable` but simply `Variable`.
* Clearer names: `Ast.Expression.Variable` instead of `E_Variable`.
* Typing context often allows us to omit the `Ast.Expression.` prefix in many cases such as in match patterns.
* `open Ast.Expression` is always available if one gets tired of the long names.
* Related functionality can be bundled in the same module, e.g., `Ast.Variable.equal`.
* More consistent naming for related functions, i.e., all equality functions can be called `equal`.

### Explicit `equals`

Given that the standard equality operator `=` cannot be customized for specific types,
it seemed better to eschew it completely.
Instead, we chose to define `equal` function for each type, accepting
that large amounts boilerplate code is the cost for more robust code.

### Explicit Typing

We chose to annotate most of our code with types.

* In our opinion, it leads to clearer code.
* It avoids issues with records with share field names.
* Our functions often receive "too many" parameters, i.e., they were made
  to receive all information that was available, not just information that
  was actually required.
  We chose this approach due to the very incremental/iterative nature of the development process:
  the first implementation of a function would contain only very specific functionality,
  and it was unclear what information would be necessary when the function would later be fleshed out more.
  Having functions receive all available information from the get-go
  made it much easier when we later had to revisit the function to extend its functionality,
  as we had a clear view of all available puzzle pieces.

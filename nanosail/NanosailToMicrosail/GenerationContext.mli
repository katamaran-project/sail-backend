type 'a t

val act     : (unit -> 'a) -> 'a t
val return  : 'a -> 'a t
val bind    : 'a t -> ('a -> 'b t) -> 'b t
val fail    : Lexing.position -> string -> 'a t

(* Fails with exactly the given message, without adding location/context info. *)
val fail_raw : string -> 'a t

val recover : 'a t -> (string -> 'a t) -> 'a t

(* Runs a computation with the given Sail source location recorded, so that
   failures occurring within it are annotated with that location. *)
val with_sail_location : Libsail.Parse_ast.l -> 'a t -> 'a t

(* Runs a computation with the given description pushed onto the structural
   context stack, so that failures within it mention that context. *)
val with_context : string -> 'a t -> 'a t

(* Runs a computation in a fresh scope binding the given identifiers to their
   compile time known integer values, None meaning "in scope but unknown", which
   shadows any outer binding of the same name. *)
val with_compile_time_integers : (Ast.Identifier.t * Z.t option) list -> 'a t -> 'a t
val with_compile_time_integer  : Ast.Identifier.t -> Z.t option -> 'a t -> 'a t

(* Looks up a local variable's compile time known integer value.
     None          : not bound locally at all
     Some None     : bound locally, but its value is not known at compile time
     Some (Some n) : bound locally to n *)
val get_compile_time_integer_scope : Ast.CompileTimeIntegers.scope t

val map     : f:('a -> 'b t) -> 'a list -> 'b list t

val generate            : Ast.Program.t -> 'a t -> 'a
val block               : PP.t t -> PP.t t
val add_annotation      : PP.t -> int t
val add_comment         : PP.t -> unit t
val not_yet_implemented : ?message : string -> Lexing.position -> PP.t t
val generation_block    : Lexing.position -> string -> PP.t t -> PP.t t
val pp_annotate         : Lexing.position -> PP.t t -> PP.t t
val pp_annotate'        : Lexing.position -> string -> PP.t t -> PP.t t

(* todo move this elsewhere *)
val pp_inductive_type :
  PP.t ->
  ?parameters : (PP.t * PP.t) list ->
  PP.t ->
  ((?parameters:PP.t -> ?typ:PP.t -> PP.t -> unit t) -> 'a t) ->
  PP.t t

val add_original_definition  : Sail.sail_definition -> unit t
val add_original_definitions : Sail.sail_definition list -> unit t

val log : Lexing.position -> (Lexing.position -> PP.t lazy_t -> unit) -> PP.t lazy_t -> unit t

val get_program : Ast.Program.t t

(* The externs that calls were translated into foreign calls to (see ForeignFunctions) *)
val use_foreign_function   : Ast.Identifier.t -> unit t
val used_foreign_functions : Ast.Identifier.Set.t t

(* The type-level variables (kid__n) bound by the signature of the function definition being generated,
   if any (see Ast.TypeLevelParameters and Numeric.Expression.pp) *)
val with_bound_type_level_identifiers : Ast.Identifier.Set.t -> 'a t -> 'a t
val get_bound_type_level_identifiers  : Ast.Identifier.Set.t option t

(* The signature of a function (see Ast.Signatures): computed once per function of the program *)
val get_signature : Ast.Definition.Function.t -> Ast.TypeLevelParameters.signature t

(* The whole table, for pure code that needs signatures (see Ast.Signatures.find) *)
val get_signatures : Ast.Signatures.t t

(* The externs of the program that can become foreign functions (see Ast.Extern), computed once *)
val get_externs : Ast.Extern.table t

(* The numeric type abbreviations of the program (see Ast.Sizes.inline), computed once *)
val get_numeric_abbreviations : Ast.Sizes.abbreviations t

(* The Rocq names of the program's top-level values that are renamed (see Ast.ValueNames), computed once *)
val get_value_names : Ast.ValueNames.t t

(* The program's top-level integer values (see Ast.CompileTimeIntegers), computed once *)
val get_top_level_integers : Ast.CompileTimeIntegers.top_level t

(* The program's top-level string values (see Ast.CompileTimeStrings), computed once *)
val get_top_level_strings : Ast.CompileTimeStrings.top_level t

val select_definitions    : (Sail.sail_definition * Ast.Definition.t, 'a) Ast.Definition.Select.selector -> 'a list t
val lookup_definition_opt : (Sail.sail_definition * Ast.Definition.t, 'a) Ast.Definition.Select.selector -> 'a option t

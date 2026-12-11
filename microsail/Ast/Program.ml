(*
   A whole muSail program, as the translation decides it from a nanosail program (see
   NanosailToMicrosail.of_program): the base (types, registers, values) and the program (functions).
   Rocq.Katamaran prints it, as the base and program modules or over several files.

   Each part keeps the order of the Sail definitions; definitions come with their Sail definition
   (Sail.sail_definition) where the generated code shows it as a comment or places it by its file.
*)


type t =
  {
    type_definitions           : (Sail.sail_definition * TypeDef.t) list;
    (* the registers with their Sail definitions *)
    registers                  : (Sail.sail_definition * Reg.t) list;
    (* the definitions of the top-level values, with their Sail definitions; Error if a Rocq name is ambiguous (see NanosailToMicrosail.of_value_definition) *)
    value_definitions          : (Sail.sail_definition * (Val.definition, string) Result.t) list;
    (* the functions with their Sail definitions, and the declarations of their concrete instances (the Fun constructors) *)
    functions                  : (Sail.sail_definition * Fun.t) list;
    declarations               : Fun.declaration list;
    (* the externs that the function bodies call as foreign functions (the FunX constructors) *)
    foreign_functions          : Foreign.t list;
    (* whether some function has a hypothesis or a specialised branch (see Nanosail.Ast.TypeLevelParameters.needs_hypothesis_support) *)
    needs_hypothesis_support   : bool;
    (* the concrete instances whose bodies decide a branch in Rocq (see Nanosail.Ast.TypeLevelParameters.specialised_functions) *)
    specialised_functions      : Identifier.t list;
    (* for each polymorphic function, the argument types of its calls (see Nanosail.Ast.Program.polymorphic_argtypes) *)
    polymorphic_argument_types : (Identifier.t * Ty.t list list) list;
    (* the Sail definitions that have no counterpart in Rocq, and those that could not be translated, which the generated code lists *)
    ignored_definitions        : Sail.sail_definition list;
    untranslated_definitions   : (Sail.sail_definition * Untranslated.t) list;
  }


(* The enums, unions and records of the program *)
let enums (program : t) : (Sail.sail_definition * TypeDef.Enum.t) list =
  TypeDef.enums program.type_definitions

let variants (program : t) : (Sail.sail_definition * TypeDef.Variant.t) list =
  TypeDef.variants program.type_definitions

let records (program : t) : (Sail.sail_definition * TypeDef.Record.t) list =
  TypeDef.records program.type_definitions

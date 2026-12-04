open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = GenerationContext


(*
   The context of the translation into the muSail IR (see MuSailIR.Translation.context), from what the
   generation context computed for the program, with the size variables bound where it is asked for
   (inside a function definition, those of its signature).
*)
let get : MuSailIR.Translation.context GC.t =
  let* value_names                  = GC.get_value_names
  and* program                      = GC.get_program
  and* signatures                   = GC.get_signatures
  and* top_level_integers           = GC.get_top_level_integers
  and* top_level_strings            = GC.get_top_level_strings
  and* externs                      = GC.get_externs
  and* bound_type_level_identifiers = GC.get_bound_type_level_identifiers
  and* numeric_abbreviations        = GC.get_numeric_abbreviations
  in
  GC.return MuSailIR.Translation.{
      value_names;
      union_parameters         = union_parameters_of_program program;
      record_parameters        = record_parameters_of_program program;
      result_type_is_ambiguous = result_type_is_ambiguous_of_program program signatures;
      top_level_integers;
      top_level_strings;
      externs;
      named_size_arguments     = named_size_arguments_of_program program signatures;
      bound_type_level_identifiers;
      inline_abbreviations     = if Configuration.(get inline_definitions_in_notations) then Some numeric_abbreviations else None;
    }

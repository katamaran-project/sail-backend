(*
   Whether the configuration ignores a definition: the translation leaves it out, and the plugin's
   rewrites leave it as it is.
*)
open ExtBase


let should_ignore (definition : Sail.sail_definition) : bool =
  let open Libsail.Ast
  in
  let Libsail.Ast.DEF_aux (definition, _annotation) = definition
  in
  let should_ignore_pragma (identifier : string) =
    Configuration.should_ignore_pragma identifier

  and should_ignore_function_definition (function_definition : 'a fundef) =
    Configuration.should_ignore_function_definition (Sail.identifier_of_function_definition function_definition)

  and should_ignore_type_definition (type_definition : 'a type_def) : bool =
    Configuration.should_ignore_type_definition (Sail.identifier_of_type_definition type_definition)

  and should_ignore_value_definition (pattern : Libsail.Type_check.tannot pat) : bool =
    Configuration.should_ignore_value_definition (Sail.identifier_of_value_definition pattern)

  and should_ignore_top_level_type_constraint (top_level_type_constraint : Sail.type_annotation val_spec) =
    Configuration.should_ignore_top_level_type_constraint (Sail.identifier_of_top_level_type_constraint top_level_type_constraint)

  and should_ignore_default_definition (_default_spec : default_spec) : bool =
    Configuration.(get ignore_default_order)

  and should_ignore_overload (_identifier : string) : bool =
    Configuration.(get ignore_overloads)

  and should_ignore_register_definition (register_definition : Sail.type_annotation dec_spec) : bool =
    Configuration.is_excluded_register (Sail.identifier_of_register_definition register_definition)

  in
  match definition with
  | DEF_type type_definition          -> should_ignore_type_definition type_definition
  | DEF_fundef function_definition    -> should_ignore_function_definition function_definition
  | DEF_mapdef _                      -> false
  | DEF_impl _                        -> false
  | DEF_let (pattern, _)              -> should_ignore_value_definition pattern
  | DEF_val top_level_type_constraint -> should_ignore_top_level_type_constraint top_level_type_constraint
  | DEF_outcome (_, _)                -> false
  | DEF_instantiation (_, _)          -> false
  | DEF_fixity (_, _, _)              -> false
  | DEF_overload (identifier, _)      -> should_ignore_overload (StringOf.Sail.id identifier)
  | DEF_default default_spec          -> should_ignore_default_definition default_spec
  | DEF_scattered _                   -> false
  | DEF_measure (_, _, _)             -> false
  | DEF_loop_measures (_, _)          -> false
  | DEF_register register_definition  -> should_ignore_register_definition register_definition
  | DEF_internal_mutrec _             -> false
  | DEF_constraint _                  -> false
  | DEF_pragma (identifier, _)        -> should_ignore_pragma identifier

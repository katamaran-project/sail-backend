(*
   The externs of a program that can become muSail foreign functions: val specifications with
   an extern binding, without a Sail body, whose signature muSail can express, such as

     val emod_int = pure {ocaml: "modulus", ..., _: "emod_int"} : (int, int) -> int

   Which of them a FunX constructor gets depends on the calls (see NanosailToMicrosail.ForeignFunctions).
*)
open ExtBase


type t =
  {
    identifier      : Identifier.t;          (* the extern's name, also its name in FunX *)
    sail_name       : string;                (* the extern's Sail name *)
    pure            : bool;                  (* pure (true) or monadic (false) *)
    bindings        : (string * string) list;(* the extern's bindings, e.g., ("c", "emod_int") *)
    parameter_types : Type.t list;
    result_type     : Type.t;
  }


let equal (extern : t) (extern' : t) : bool =
  Identifier.equal extern.identifier extern'.identifier
  && String.equal extern.sail_name extern'.sail_name
  && Bool.equal extern.pure extern'.pure
  && List.equal (fun (target, name) (target', name') -> String.equal target target' && String.equal name name') extern.bindings extern'.bindings
  && List.equal Type.equal extern.parameter_types extern'.parameter_types
  && Type.equal extern.result_type extern'.result_type


(*
   The name by which the translator recognises the builtin an extern binds to:
   its binding for all targets (_), or else its binding for C, or else its Sail name.
*)
let binding_key (foreign_function : t) : string =
  let find (target : string) : string option =
    List.Assoc.find foreign_function.bindings ~equal:String.equal target
  in
  match find "_" with
  | Some key -> key
  | None     -> begin
      match find "c" with
      | Some key -> key
      | None     -> foreign_function.sail_name
    end


(*
   The extern declared by the Sail definition, if it is the val specification of an extern:
   its Sail name and its extern binding.
*)
let extern_of_sail_definition (sail_definition : Sail.sail_definition) : (string * Libsail.Ast.extern) option =
  let Libsail.Ast.DEF_aux (unwrapped_definition, _annotation) = sail_definition
  in
  match unwrapped_definition with
  | DEF_val (VS_aux (VS_val_spec (_, identifier, Some extern), _)) -> Some (Libsail.Ast_util.string_of_id identifier, extern)
  | DEF_val (VS_aux (VS_val_spec (_, _, None), _))                 -> None
  | DEF_type _                 -> None
  | DEF_fundef _               -> None
  | DEF_mapdef _               -> None
  | DEF_impl _                 -> None
  | DEF_let (_, _)             -> None
  | DEF_outcome (_, _)         -> None
  | DEF_instantiation (_, _)   -> None
  | DEF_fixity (_, _, _)       -> None
  | DEF_overload (_, _)        -> None
  | DEF_default _              -> None
  | DEF_scattered _            -> None
  | DEF_measure (_, _, _)      -> None
  | DEF_loop_measures (_, _)   -> None
  | DEF_register _             -> None
  | DEF_internal_mutrec _      -> None
  | DEF_constraint _           -> None
  | DEF_pragma (_, _)          -> None


(* The Sail name of the function the Sail definition gives a body to, if any *)
let function_with_body (sail_definition : Sail.sail_definition) : string option =
  let Libsail.Ast.DEF_aux (unwrapped_definition, _annotation) = sail_definition
  in
  match unwrapped_definition with
  | DEF_fundef function_definition -> Some (Libsail.Ast_util.string_of_id @@ Libsail.Ast_util.id_of_fundef function_definition)
  | DEF_val _                  -> None
  | DEF_type _                 -> None
  | DEF_mapdef _               -> None
  | DEF_impl _                 -> None
  | DEF_let (_, _)             -> None
  | DEF_outcome (_, _)         -> None
  | DEF_instantiation (_, _)   -> None
  | DEF_fixity (_, _, _)       -> None
  | DEF_overload (_, _)        -> None
  | DEF_default _              -> None
  | DEF_scattered _            -> None
  | DEF_measure (_, _, _)      -> None
  | DEF_loop_measures (_, _)   -> None
  | DEF_register _             -> None
  | DEF_internal_mutrec _      -> None
  | DEF_constraint _           -> None
  | DEF_pragma (_, _)          -> None


(*
   Whether a type can appear in a FunX signature: muSail has a counterpart for it, and the
   type-level integers it mentions (bitvector widths) can be bound by implicit arguments.
*)
let rec is_supported_type (typ : Type.t) : bool =
  match typ with
  | Unit                       -> true
  | Bool                       -> true
  | Int _                      -> true
  | String                     -> true
  | Bit                        -> true
  | Nat                        -> true
  | Range (_, _)               -> true
  | Enum _                     -> true
  | Record _                   -> true
  | Variant _                  -> true
  | Alias (_, _)               -> true
  | Bitvector _                -> true
  | TypeVariable _             -> true
  | List element_type          -> is_supported_type element_type
  | Tuple element_types        -> List.for_all ~f:is_supported_type element_types
  | Sum (left, right)          -> is_supported_type left && is_supported_type right
  | Application (_, _)         -> false
  | Vector (_, _)              -> false
  | Implicit _                 -> false
  | Function _                 -> false


(*
   The externs of the program that can become foreign functions: val specifications with
   an extern binding, without a Sail body, whose signature muSail can express.
*)
let of_program (program : Program.t) : t list =
  let with_body =
    Base.Set.of_list (module Base.String) @@ List.filter_map ~f:(Fn.compose function_with_body fst) program.definitions
  in
  let extern_of ((sail_definition, definition) : Sail.sail_definition * Definition.t) : t option =
    match extern_of_sail_definition sail_definition, definition with
    | Some (sail_name, extern), TopLevelTypeConstraintDefinition { identifier; typ = Function { parameter_types; result_type }; _ } -> begin
        if
          Base.Set.mem with_body sail_name
          || not (List.for_all ~f:is_supported_type (result_type :: parameter_types))
          (* the result type needs a value that Rocq can construct (see pp_foreign_progress_case) *)
          || List.exists (TypeLevelParameters.of_type result_type) ~f:(fun (_, kind) -> match kind with Type -> true | Int | Bool -> false)
        then None
        else Some { identifier; sail_name; pure = extern.pure; bindings = extern.bindings; parameter_types; result_type }
      end
    | Some _, _ -> None
    | None  , _ -> None
  in
  List.filter_map ~f:extern_of program.definitions


(*
   The externs of a program, in the order of the Sail definitions and by name, computed once per program
   (NanosailToMicrosail.GenerationContext keeps it). If two externs share a name, the first wins.
*)
type table = {
  in_order : t list;
  by_name  : t Identifier.Map.t;
}


let table_of_program (program : Program.t) : table =
  let in_order = of_program program
  in
  let by_name =
    List.fold in_order ~init:Identifier.Map.empty ~f:(fun by_name (extern : t) ->
        Identifier.Map.add_new by_name ~key:extern.identifier ~data:extern
      )
  in
  { in_order; by_name }


(* The extern with the given name, if it can become a foreign function *)
let find (table : table) (identifier : Identifier.t) : t option =
  Identifier.Map.find table.by_name identifier


(* The externs among the given names, in the order of the Sail definitions *)
let among (table : table) (identifiers : Identifier.Set.t) : t list =
  List.filter table.in_order ~f:(fun (extern : t) -> Identifier.Set.mem identifiers extern.identifier)

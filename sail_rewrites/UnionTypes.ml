(*
   Helpers for the unions with type parameters that the translation specialises (see SailToNanosail.UnionInstances
   for the unions themselves, and UnionPolymorphicFunctions for the functions polymorphic in their type parameter).

   muSail has no unions with type parameters, so the translation makes a monomorphic union of each closed
   type argument that the code uses. A union with a type parameter is specialised unless the configuration
   translates it to a sum.
*)
open ExtBase


module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_util
end


module Union = struct
  type t =
    {
      identifier   : S.id             ;
      kinded_ids   : S.kinded_id list ;
      constructors : S.type_union list;
      position     : int              ;
      definition   : Sail.sail_definition;
    }
end


(*
   Replaces the type variable kid by argument in the type annotations of a pattern or an expression.

   A copy of a function at a type, or a call to it that is inlined, is type-checked again without the
   function's type variable in scope. A function whose signature is written inline,

     function is_load forall ('a : Type) . (access : Access('a)) -> bool = ...

   has Access('a) as the annotation of its parameter pattern; checked as is, Sail reports that 'a is unbound.
   Its copy at Access(payload) needs the annotation (access : Access(payload)) instead.
*)
let substitute_in_pattern_annotations
    (kid      : S.kid    )
    (argument : S.typ_arg)
    (pattern  : 'a S.pat ) : 'a S.pat
  =
  Libsail.Rewriter.fold_pat
    { Libsail.Rewriter.id_pat_alg with p_typ = (fun (typ, pattern) -> S.P_typ (S.typ_subst kid argument typ, pattern)) }
    pattern


let substitute_in_expression_annotations
    (kid        : S.kid    )
    (argument   : S.typ_arg)
    (expression : 'a S.exp ) : 'a S.exp
  =
  Libsail.Rewriter.fold_exp
    { Libsail.Rewriter.id_exp_alg with
      e_typ   = (fun (typ, expression) -> S.E_typ (S.typ_subst kid argument typ, expression));
      le_typ  = (fun (typ, identifier) -> S.LE_typ (S.typ_subst kid argument typ, identifier));
      pat_alg = { Libsail.Rewriter.id_pat_alg with p_typ = (fun (typ, pattern) -> S.P_typ (S.typ_subst kid argument typ, pattern)) };
    }
    expression


(*
   Sail's message for a type error, with the errors it is caused by, e.g.,
   "Well-formedness check failed for type: Unbound type variable 'a in type 'a".
*)
let rec describe_type_error (error : Libsail.Type_error.type_error) : string =
  match error with
  | Err_inner (outer, _location, _message, inner) -> describe_type_error outer ^ ": " ^ describe_type_error inner
  | Err_no_overloading _ | Err_unresolved_quants _ | Err_failed_constraint _ | Err_subtype _ | Err_no_num_ident _
  | Err_other _ | Err_not_in_scope _ | Err_instantiation_info _ | Err_function_arg _ | Err_no_function_type _
  | Err_unbound_id _ | Err_vector_subrange _ | Err_hint _ | Err_with_hint _ | Err_alternate _ -> begin
      match Libsail.Type_error.string_of_type_error error with
      | (message, None      ) -> message
      | (message, Some extra) -> message ^ " (" ^ extra ^ ")"
    end


(* Why type-checking failed: Sail's message and where, for a type error *)
let describe_exception (exception_ : exn) : string =
  match exception_ with
  | Libsail.Type_error.Type_error (location, error) -> Printf.sprintf "%s at %s" (describe_type_error error) (Sail.string_of_location location)
  | other                                           -> Stdlib.Printexc.to_string other



let identifier_of_sail_id (identifier : S.id) : Identifier.t =
  Identifier.mk @@ S.string_of_id identifier


let rec simplify_type (typ : S.typ) : S.typ =
  let S.Typ_aux (unwrapped_type, location) = typ
  in
  let simplified : S.typ_aux =
    match unwrapped_type with
    | Typ_internal_unknown            -> unwrapped_type
    | Typ_id _                        -> unwrapped_type
    | Typ_var _                       -> unwrapped_type
    | Typ_fn (parameter_types, typ)   -> Typ_fn (List.map ~f:simplify_type parameter_types, simplify_type typ)
    | Typ_bidir (left, right)         -> Typ_bidir (simplify_type left, simplify_type right)
    | Typ_tuple types                 -> Typ_tuple (List.map ~f:simplify_type types)
    (*
       bool('p) and int('n) are bool and int: the translation erases their index, so that
       MemoryOpResult(bool('p)), the type of a flow-typed boolean result, is MemoryOpResult(bool)
    *)
    | Typ_app (S.Id_aux (Id "atom_bool", identifier_location), _) -> Typ_id (S.Id_aux (Id "bool", identifier_location))
    | Typ_app (S.Id_aux (Id "atom", identifier_location), _)      -> Typ_id (S.Id_aux (Id "int", identifier_location))
    | Typ_app (identifier, arguments) -> Typ_app (identifier, List.map ~f:simplify_type_argument arguments)
    | Typ_exist (kinded_ids, nc, typ) -> Typ_exist (kinded_ids, nc, simplify_type typ)
  in
  S.Typ_aux (simplified, location)

and simplify_type_argument (type_argument : S.typ_arg) : S.typ_arg =
  let S.A_aux (unwrapped_argument, location) = type_argument
  in
  let simplified : S.typ_arg_aux =
    match unwrapped_argument with
    | A_typ typ  -> A_typ (simplify_type typ)
    | A_nexp n   -> A_nexp (S.nexp_simp n)
    | A_bool nc  -> A_bool nc
  in
  S.A_aux (simplified, location)


(* Expands type synonyms and simplifies numeric expressions, so that equal types have the same string representation *)
let normalise_type
    (environment : Libsail.Type_check.Env.t option)
    (typ         : S.typ                          ) : S.typ
  =
  let expanded =
    match environment with
    | Some environment -> (try Libsail.Type_check.Env.expand_synonyms environment typ with Libsail.Type_error.Type_error _ -> typ)
    | None             -> typ
  in
  simplify_type expanded


let normalise_type_argument
    (environment   : Libsail.Type_check.Env.t option)
    (type_argument : S.typ_arg                      ) : S.typ_arg
  =
  let S.A_aux (unwrapped_argument, location) = type_argument
  in
  match unwrapped_argument with
  | A_typ typ -> S.A_aux (A_typ (normalise_type environment typ), location)
  | A_nexp _  -> simplify_type_argument type_argument
  | A_bool _  -> type_argument


let key_of_type_arguments (type_arguments : S.typ_arg list) : string =
  String.concat ~sep:", " @@ List.map ~f:S.string_of_typ_arg type_arguments


let rec iter_type
    (f   : S.typ -> unit)
    (typ : S.typ        ) : unit
  =
  f typ;
  let S.Typ_aux (unwrapped_type, _location) = typ
  in
  match unwrapped_type with
  | Typ_internal_unknown            -> ()
  | Typ_id _                        -> ()
  | Typ_var _                       -> ()
  | Typ_fn (parameter_types, typ)   -> List.iter ~f:(iter_type f) parameter_types; iter_type f typ
  | Typ_bidir (left, right)         -> iter_type f left; iter_type f right
  | Typ_tuple types                 -> List.iter ~f:(iter_type f) types
  | Typ_app (_identifier, arguments) -> List.iter ~f:(iter_type_argument f) arguments
  | Typ_exist (_, _, typ)           -> iter_type f typ

and iter_type_argument
    (f             : S.typ -> unit)
    (type_argument : S.typ_arg    ) : unit
  =
  let S.A_aux (unwrapped_argument, _location) = type_argument
  in
  match unwrapped_argument with
  | A_typ typ -> iter_type f typ
  | A_nexp _  -> ()
  | A_bool _  -> ()


(* Identifiers of the types that a type argument mentions *)
let type_identifiers_in_type_argument (type_argument : S.typ_arg) : S.id list =
  let identifiers = ref []
  in
  let visit (typ : S.typ) : unit =
    let S.Typ_aux (unwrapped_type, _location) = typ
    in
    match unwrapped_type with
    | Typ_id identifier          -> identifiers := identifier :: !identifiers
    | Typ_app (identifier, _)    -> identifiers := identifier :: !identifiers
    | Typ_internal_unknown       -> ()
    | Typ_var _                  -> ()
    | Typ_fn (_, _)              -> ()
    | Typ_bidir (_, _)           -> ()
    | Typ_tuple _                -> ()
    | Typ_exist (_, _, _)        -> ()
  in
  iter_type_argument visit type_argument;
  !identifiers


(*
   Suffix for the names of a copy, derived from its type arguments, e.g., bool, bits_8, bits_32_ExceptionType.
*)
let suffix_of_type_arguments ?(family_index : bool = false) (type_arguments : S.typ_arg list) : string =
  let rec parts_of_type (typ : S.typ) : string list =
    let S.Typ_aux (unwrapped_type, _location) = typ
    in
    match unwrapped_type with
    | Typ_id identifier               -> [ S.string_of_id identifier ]
    | Typ_app (identifier, arguments) -> begin
        let name =
          match S.string_of_id identifier with
          | "bitvector" -> "bits"
          | name        -> name
        in
        name :: List.concat_map ~f:parts_of_type_argument arguments
      end
    | Typ_tuple types                 -> List.concat_map ~f:parts_of_type types
    | Typ_internal_unknown            -> [ S.string_of_typ typ ]
    | Typ_var _                       -> [ S.string_of_typ typ ]
    | Typ_fn (_, _)                   -> [ S.string_of_typ typ ]
    | Typ_bidir (_, _)                -> [ S.string_of_typ typ ]
    | Typ_exist (_, _, _)             -> [ S.string_of_typ typ ]

  and parts_of_type_argument (type_argument : S.typ_arg) : string list =
    let S.A_aux (unwrapped_argument, _location) = type_argument
    in
    match unwrapped_argument with
    | A_typ typ -> parts_of_type typ
    | A_nexp n  -> if family_index then [] else [ S.string_of_nexp n ]
    | A_bool nc -> [ S.string_of_n_constraint nc ]
  in
  let joined =
    String.concat ~sep:"_" @@ List.concat_map ~f:parts_of_type_argument type_arguments
  in
  let sanitised =
    String.map joined ~f:(fun c -> if Char.is_alphanum c || Char.equal c '_' then c else '_')
  in
  (* collapse runs of underscores and remove leading and trailing ones *)
  let parts =
    List.filter (String.split sanitised ~on:'_') ~f:(fun part -> not (String.is_empty part))
  in
  String.concat ~sep:"_" parts


(* The index of a width family *)
let family_index_kid : S.kid = S.mk_kid "n"


(*
   The shape of type arguments that mention exactly one bitvector, with its width replaced by the
   index of a family, and that width: [(bitvector(8 * 'n), bool)] gives [(bitvector('n), bool)] and 8 * 'n.
*)
let family_shape (type_arguments : S.typ_arg list) : (S.typ_arg list * S.nexp) option =
  let widths : S.nexp list ref = ref []
  in
  let rec shape_of_type (typ : S.typ) : S.typ =
    let S.Typ_aux (unwrapped_type, location) = typ
    in
    match unwrapped_type with
    | Typ_app (S.Id_aux (Id "bitvector", identifier_location), [ S.A_aux (A_nexp width, argument_location) ]) -> begin
        widths := width :: !widths;
        S.Typ_aux (Typ_app (S.Id_aux (Id "bitvector", identifier_location), [ S.A_aux (A_nexp (S.nvar family_index_kid), argument_location) ]), location)
      end
    | Typ_app (identifier, arguments) -> S.Typ_aux (Typ_app (identifier, List.map ~f:shape_of_argument arguments), location)
    | Typ_tuple types                 -> S.Typ_aux (Typ_tuple (List.map ~f:shape_of_type types), location)
    | Typ_internal_unknown | Typ_id _ | Typ_var _ | Typ_fn _ | Typ_bidir _ | Typ_exist _ -> typ
  and shape_of_argument (type_argument : S.typ_arg) : S.typ_arg =
    let S.A_aux (unwrapped_argument, location) = type_argument
    in
    match unwrapped_argument with
    | A_typ typ -> S.A_aux (A_typ (shape_of_type typ), location)
    | A_nexp _  -> type_argument
    | A_bool _  -> type_argument
  in
  let shape = List.map ~f:shape_of_argument type_arguments
  in
  match !widths with
  | [ width ] -> Some (shape, width)
  | _         -> None


let is_closed (type_arguments : S.typ_arg list) : bool =
  List.for_all type_arguments ~f:(fun type_argument -> Libsail.Ast_compare.KidSet.is_empty (S.tyvars_of_typ_arg type_argument))


(* The type definition in a definition, if it is one *)
let type_definition_of (definition : Sail.sail_definition) : Sail.type_annotation S.type_def option =
  let S.DEF_aux (unwrapped_definition, _annotation) = definition
  in
  match unwrapped_definition with
  | DEF_type type_definition  -> Some type_definition
  | DEF_fundef _              -> None
  | DEF_mapdef _              -> None
  | DEF_impl _                -> None
  | DEF_let (_, _)            -> None
  | DEF_val _                 -> None
  | DEF_outcome (_, _)        -> None
  | DEF_instantiation (_, _)  -> None
  | DEF_fixity (_, _, _)      -> None
  | DEF_overload (_, _)       -> None
  | DEF_default _             -> None
  | DEF_scattered _           -> None
  | DEF_measure (_, _, _)     -> None
  | DEF_loop_measures (_, _)  -> None
  | DEF_register _            -> None
  | DEF_internal_mutrec _     -> None
  | DEF_constraint _          -> None
  | DEF_pragma (_, _)         -> None


(* The definitions with their index, without those that the configuration ignores *)
let indexed_definitions
    (definitions   : Sail.sail_definition list   )
    (should_ignore : Sail.sail_definition -> bool) : (int * Sail.sail_definition) list
  =
  List.filter ~f:(fun (_, definition) -> not (should_ignore definition)) @@ List.mapi definitions ~f:(fun index definition -> (index, definition))


(* The index of the definition of each type *)
let type_positions (indexed_definitions : (int * Sail.sail_definition) list) : int Identifier.Map.t =
  let add_type_definition map (index, definition) =
    match type_definition_of definition with
    | Some type_definition -> Identifier.Map.overwrite map ~key:(Identifier.mk @@ Sail.identifier_of_type_definition type_definition) ~data:index
    | None                 -> map
  in
  List.fold_left indexed_definitions ~init:Identifier.Map.empty ~f:add_type_definition


(* The unions that are specialised, by name: those with a type parameter that is a type, other than sums (is_sum) *)
let specialised_unions
    (indexed_definitions : (int * Sail.sail_definition) list)
    (is_sum              : Identifier.t -> bool             ) : Union.t Identifier.Map.t
  =
  let add_union map (index, definition) =
    match type_definition_of definition with
    | Some (TD_aux (TD_variant (identifier, type_quantifier, constructors, _), _)) -> begin
        let kinded_ids = S.quant_kopts type_quantifier
        in
        let identifier' = identifier_of_sail_id identifier
        in
        if
          List.exists kinded_ids ~f:S.is_typ_kopt && not (is_sum identifier')
        then
          Identifier.Map.overwrite map ~key:identifier' ~data:({ identifier; kinded_ids; constructors; position = index; definition } : Union.t)
        else
          map
      end
    | Some (TD_aux (TD_abbrev (_, _, _), _))    -> map
    | Some (TD_aux (TD_record (_, _, _, _), _)) -> map
    | Some (TD_aux (TD_enum (_, _, _), _))      -> map
    | Some (TD_aux (TD_bitfield (_, _, _), _))  -> map
    | Some (TD_aux (TD_abstract (_, _, _), _))  -> map
    | None                                      -> map
  in
  List.fold_left indexed_definitions ~init:Identifier.Map.empty ~f:add_union


(* Whether the configuration translates the union with the given name to a sum *)
let is_sum (identifier : Identifier.t) : bool =
  Option.is_some (Configuration.sum_union_for identifier)


(*
   The functions polymorphic in a type that a specialised union takes as argument in their signature
   (MemoryOpResult_drop_meta : forall ('t : Type). MemoryOpResult(('t, bool)) -> MemoryOpResult('t)),
   with that type variable, and their type quantifier and type.
   Unions cannot be indexed by a Ty in Katamaran, so such a function cannot be one muSail definition.
*)
let polymorphic_over_unions
    (indexed_definitions : (int * Sail.sail_definition) list)
    (unions              : Union.t Identifier.Map.t         ) : (S.id * S.kid * S.typquant * S.typ) list
  =
  List.filter_map indexed_definitions ~f:(fun (_, definition) ->
      let S.DEF_aux (unwrapped_definition, _annotation) = definition
      in
      match unwrapped_definition with
      | DEF_val (VS_aux (VS_val_spec (TypSchm_aux (TypSchm_ts (type_quantifier, typ), _), identifier, _), _)) -> begin
          let type_kids =
            List.filter_map (S.quant_kopts type_quantifier) ~f:(fun kinded_id -> if S.is_typ_kopt kinded_id then Some (S.kopt_kid kinded_id) else None)
          in
          let over_union = ref false
          in
          let visit (typ : S.typ) : unit =
            let S.Typ_aux (unwrapped_type, _location) = typ
            in
            match unwrapped_type with
            | Typ_app (union_identifier, arguments) when Identifier.Map.mem unions (identifier_of_sail_id union_identifier) -> begin
                if List.exists arguments ~f:(fun argument ->
                    List.exists type_kids ~f:(fun kid -> Libsail.Ast_compare.KidSet.mem kid (S.tyvars_of_typ_arg argument)))
                then over_union := true
              end
            | Typ_internal_unknown | Typ_id _ | Typ_var _ | Typ_fn _ | Typ_bidir _ | Typ_tuple _ | Typ_app _ | Typ_exist _ -> ()
          in
          iter_type visit typ;
          match type_kids with
          | [ type_kid ] when !over_union -> Some (identifier, type_kid, type_quantifier, typ)
          | _                             -> None
        end
      | DEF_type _ | DEF_fundef _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_outcome _ | DEF_instantiation _
      | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
      | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> None
    )


(* The name of a val spec or a function definition *)
let definition_name (definition : Sail.sail_definition) : string option =
  let S.DEF_aux (unwrapped_definition, _annotation) = definition
  in
  match unwrapped_definition with
  | DEF_val value_specification    -> Some (Sail.identifier_of_top_level_type_constraint value_specification)
  | DEF_fundef function_definition -> Some (Sail.identifier_of_function_definition function_definition)
  | DEF_type _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_outcome _ | DEF_instantiation _
  | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
  | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> None


let is_val_spec (definition : Sail.sail_definition) : bool =
  let S.DEF_aux (unwrapped_definition, _annotation) = definition
  in
  match unwrapped_definition with
  | DEF_val _ -> true
  | DEF_fundef _ | DEF_type _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_outcome _ | DEF_instantiation _
  | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
  | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> false

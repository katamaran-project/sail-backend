(*
   Specialisation of unions with type parameters.

   muSail has no unions with type parameters: Katamaran's Ty is built over the closed set of unions,
   so a union cannot be indexed by a Ty. A Sail union with a type parameter, such as

     union AccessType ('a : Type) = { Read : 'a, Write : 'a, ReadWrite : ('a, 'a), InstructionFetch : unit }

   is therefore translated to one monomorphic union for each closed type argument that the translated code uses,
   e.g., AccessType(ext_access_type).

   Before translation starts, a pass over the whole Sail AST (definitions ignored by the configuration excepted)
   collects these instances from all types in it: the types of all expressions and patterns,
   of top-level type constraints, registers, record fields, union constructors and type abbreviations.
   Type arguments that contain type variables (e.g., MemoryOpResult('t) inside a function that is polymorphic in 't)
   do not make an instance; types that mention them are not translated.

   Naming: a union that is used at one type only keeps Sail's names for itself and its constructors.
   A union used at several types gets a copy per type, whose name and constructor names have a suffix
   derived from the type argument (Res(bool) becomes Res_bool with constructors Val_bool, Exc_bool),
   because Rocq constructor names are global.

   Placement: a copy can only be defined after its type arguments are, which can be later than the union
   (CHERIoT defines AccessType in its prelude and ext_access_type later).
   Each copy is emitted after the last of the union's definition and the definitions of the types its
   type arguments mention.

   Functions polymorphic in the union's type parameter (is_load_store : forall ('a : Type). MemoryAccessType('a) -> bool)
   cannot be one muSail function either: a rewrite copies each per type it is called at, or inlines its calls
   (see Sail_katamaran_rewrites.UnionPolymorphicFunctions). Those that stay polymorphic are left out.

   Width families: a union with one type parameter that is used at a bitvector whose width is open
   (MemoryOpResult(bits('p8_times_n)) in a size-polymorphic function) gets one family indexed by the width
   instead, as Katamaran's RiscvPmp memory_op_result (bytes : nat):

     Inductive MemoryOpResult_bits (kid__n : nat) : Set := MemValue_bits : bv kid__n -> ... | ...

   Its uses at closed widths (MemoryOpResult(bits(32))) are the family at that width, so that a size-polymorphic
   function and its callers agree on the type. Its uses at other types are copies, as above.
*)
open ExtBase


module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_util
end

module UnionTypes = Sail_katamaran_rewrites.UnionTypes
module Union      = UnionTypes.Union


module Instance = struct
  type t =
    {
      union_identifier : Ast.Identifier.t                     ;  (* name of the union in Sail                     *)
      identifier       : Ast.Identifier.t                     ;  (* name of the monomorphic copy                   *)
      type_arguments   : S.typ_arg list                       ;  (* normalised, closed type arguments              *)
      constructors     : (S.type_union * S.typ * Ast.Identifier.t) list;  (* Sail constructor, its field type in the copy, its name in the copy *)
      position         : int                                  ;  (* index of the Sail definition after which the copy is emitted *)
      depth            : int                                  ;  (* number of specialised unions in the type arguments *)
      family           : bool                                 ;  (* a width family: type_arguments is [bitvector('n)] for its index 'n *)
    }

  (* Name in the copy of the constructor named constructor_identifier in Sail *)
  let constructor
      (instance               : t               )
      (constructor_identifier : Ast.Identifier.t) : Ast.Identifier.t option
    =
    let has_name (S.Tu_aux (Tu_ty_id (_, sail_identifier), _), _, _) =
      String.equal (S.string_of_id sail_identifier) (Ast.Identifier.to_string constructor_identifier)
    in
    Option.map (List.find instance.constructors ~f:has_name) ~f:(fun (_, _, identifier) -> identifier)

  let to_string (instance : t) : string =
    Printf.sprintf "%s(%s) as %s"
      (Ast.Identifier.to_string instance.union_identifier)
      (String.concat ~sep:", " @@ List.map ~f:S.string_of_typ_arg instance.type_arguments)
      (Ast.Identifier.to_string instance.identifier)
end


(*
   A copy of a function polymorphic in a type over a specialised union, at one type (see collect):
   its val spec and function, type-checked with the type variable replaced.
*)
type t =
  {
    environment : Libsail.Type_check.Env.t option;
    unions      : Union.t Ast.Identifier.Map.t     ;  (* the unions that are specialised, by name *)
    instances   : Instance.t list                  ;
    polymorphic : S.id list                        ;  (* the functions that stay polymorphic in a type over a specialised union *)
  }


let empty : t =
  {
    environment = None;
    unions      = Ast.Identifier.Map.empty;
    instances   = [];
    polymorphic = [];
  }


(*
   Collects the instances of the unions with type parameters in the given definitions.
   should_ignore tells which definitions the configuration ignores.
   is_sum tells which unions the configuration translates to sums (these are not specialised).
*)
let collect
    (definitions   : Sail.sail_definition list           )
    (environment   : Libsail.Type_check.env              )
    (should_ignore : Sail.sail_definition -> bool        )
    (is_sum        : Ast.Identifier.t -> bool            ) : t
  =
  let environment' = Some environment
  in
  let indexed_definitions = UnionTypes.indexed_definitions definitions should_ignore
  in
  (* index of the definition of each type *)
  let type_positions : int Ast.Identifier.Map.t = UnionTypes.type_positions indexed_definitions
  in
  (* the unions to specialise *)
  let unions : Union.t Ast.Identifier.Map.t = UnionTypes.specialised_unions indexed_definitions is_sum
  in
  (* instances, by union and key *)
  let found : (Ast.Identifier.t * S.typ_arg list) list ref = ref []
  in
  (* the unions used at a bitvector of open width: they get a width family *)
  let families : (string, S.typ_arg list) Stdlib.Hashtbl.t = Stdlib.Hashtbl.create 4      (* by union(shape), the shape *)
  in
  let family_key (union_identifier : Ast.Identifier.t) (shape : S.typ_arg list) : string =
    Ast.Identifier.to_string union_identifier ^ "(" ^ UnionTypes.key_of_type_arguments shape ^ ")"
  in
  (* a shape is a family's if the width is its only size variable *)
  let open_family_shape (arguments : S.typ_arg list) : S.typ_arg list option =
    match UnionTypes.family_shape arguments with
    | Some (shape, _) when not (Libsail.Ast_compare.KidSet.exists (fun kid -> Libsail.Ast_compare.Kid.compare kid UnionTypes.family_index_kid <> 0)
                                  (List.fold shape ~init:Libsail.Ast_compare.KidSet.empty ~f:(fun kids argument -> Libsail.Ast_compare.KidSet.union kids (S.tyvars_of_typ_arg argument)))) -> Some shape
    | Some _ | None -> None
  in
  let keys : (string, unit) Stdlib.Hashtbl.t = Stdlib.Hashtbl.create 16
  in
  let visit (typ : S.typ) : unit =
    let S.Typ_aux (unwrapped_type, _location) = typ
    in
    match unwrapped_type with
    | Typ_app (identifier, arguments) -> begin
        let identifier' = UnionTypes.identifier_of_sail_id identifier
        in
        let normalised = List.map ~f:(UnionTypes.normalise_type_argument environment') arguments
        in
        if
          Ast.Identifier.Map.mem unions identifier'
          && not (UnionTypes.is_closed normalised)
          && Option.is_some (open_family_shape normalised)
        then begin
          match open_family_shape normalised with
          | Some shape -> Stdlib.Hashtbl.replace families (family_key identifier' shape) shape
          | None       -> ()
        end
        else if
          Ast.Identifier.Map.mem unions identifier' && UnionTypes.is_closed arguments
        then begin
          let key = Ast.Identifier.to_string identifier' ^ "(" ^ UnionTypes.key_of_type_arguments arguments ^ ")"
          in
          if not (Stdlib.Hashtbl.mem keys key) then begin
            Stdlib.Hashtbl.add keys key ();
            found := (identifier', arguments) :: !found
          end
        end
      end
    | Typ_internal_unknown -> ()
    | Typ_id _             -> ()
    | Typ_var _            -> ()
    | Typ_fn (_, _)        -> ()
    | Typ_bidir (_, _)     -> ()
    | Typ_tuple _          -> ()
    | Typ_exist (_, _, _)  -> ()
  in
  let visit_type (typ : S.typ) : unit =
    UnionTypes.iter_type visit (UnionTypes.normalise_type environment' typ)
  in
  let visit_annotation ((location, tannot) : S.l * Libsail.Type_check.tannot) : S.l * Libsail.Type_check.tannot =
    begin
      match Libsail.Type_check.destruct_tannot tannot with
      | Some (_, typ) -> visit_type typ
      | None          -> ()
    end;
    (location, tannot)
  in
  let visit_definition (definition : Sail.sail_definition) : unit =
    let S.DEF_aux (unwrapped_definition, _annotation) = definition
    in
    begin
      match unwrapped_definition with
      | DEF_val (VS_aux (VS_val_spec (TypSchm_aux (TypSchm_ts (_, typ), _), _, _), _)) -> visit_type typ
      | DEF_register (DEC_aux (DEC_reg (typ, _, _), _))                               -> visit_type typ
      | DEF_type (TD_aux (type_definition, _)) -> begin
          match type_definition with
          | TD_record (_, _, fields, _)          -> List.iter fields ~f:(fun ((_, typ), _) -> visit_type typ)
          | TD_variant (_, _, constructors, _)   -> List.iter constructors ~f:(fun (S.Tu_aux (Tu_ty_id (typ, _), _)) -> visit_type typ)
          | TD_abbrev (_, _, type_argument)      -> UnionTypes.iter_type_argument visit type_argument
          | TD_enum (_, _, _)                    -> ()
          | TD_bitfield (_, _, _)                -> ()
          | TD_abstract (_, _, _)                -> ()
        end
      | DEF_fundef _              -> ()
      | DEF_mapdef _              -> ()
      | DEF_impl _                -> ()
      | DEF_let (_, _)            -> ()
      | DEF_outcome (_, _)        -> ()
      | DEF_instantiation (_, _)  -> ()
      | DEF_fixity (_, _, _)      -> ()
      | DEF_overload (_, _)       -> ()
      | DEF_default _             -> ()
      | DEF_scattered _           -> ()
      | DEF_measure (_, _, _)     -> ()
      | DEF_loop_measures (_, _)  -> ()
      | DEF_internal_mutrec _     -> ()
      | DEF_constraint _          -> ()
      | DEF_pragma (_, _)         -> ()
    end;
    ignore (S.map_def_annot visit_annotation definition : Sail.sail_definition)
  in
  List.iter indexed_definitions ~f:(fun (_, definition) -> visit_definition definition);
  let found = List.rev !found
  in
  (* normalised type arguments of each found instance *)
  let found =
    List.map found ~f:(fun (union_identifier, arguments) -> (union_identifier, List.map ~f:(UnionTypes.normalise_type_argument environment') arguments))
  in
  let joins_family (union_identifier : Ast.Identifier.t) (arguments : S.typ_arg list) : bool =
    match UnionTypes.family_shape arguments with
    | Some (shape, _) -> Stdlib.Hashtbl.mem families (family_key union_identifier shape)
    | None            -> false
  in
  let family_shapes (union_identifier : Ast.Identifier.t) : S.typ_arg list list =
    Stdlib.Hashtbl.fold (fun key shape shapes -> if String.equal key (family_key union_identifier shape) then shape :: shapes else shapes) families []
    |> List.sort ~compare:(fun x y -> String.compare (UnionTypes.key_of_type_arguments x) (UnionTypes.key_of_type_arguments y))
  in
  (* the instances of a union; a family stands for all its uses at bitvectors *)
  let instances_of (union_identifier : Ast.Identifier.t) : (Ast.Identifier.t * S.typ_arg list * bool) list =
    let copies =
      List.filter_map found ~f:(fun (identifier, arguments) ->
          if
            Ast.Identifier.equal identifier union_identifier
            && not (joins_family union_identifier arguments)
          then Some (identifier, arguments, false)
          else None
        )
    in
    List.map (family_shapes union_identifier) ~f:(fun shape -> (union_identifier, shape, true)) @ copies
  in
  let make_instances (union : Union.t) : Instance.t list =
    let union_identifier = UnionTypes.identifier_of_sail_id union.identifier
    in
    let union_instances = instances_of union_identifier
    in
    let single = List.length union_instances = 1
    in
    let used_suffixes : (string, unit) Stdlib.Hashtbl.t = Stdlib.Hashtbl.create 4
    in
    let make_instance (_, type_arguments, family) : Instance.t =
      let suffix =
        if single
        then ""
        else begin
          let base = if family then UnionTypes.suffix_of_type_arguments ~family_index:true type_arguments else UnionTypes.suffix_of_type_arguments type_arguments
          in
          let rec unique (candidate : string) (counter : int) : string =
            if Stdlib.Hashtbl.mem used_suffixes candidate
            then unique (Printf.sprintf "%s_%d" base counter) (counter + 1)
            else candidate
          in
          let suffix = unique base 2
          in
          Stdlib.Hashtbl.add used_suffixes suffix ();
          "_" ^ suffix
        end
      in
      let substitute (typ : S.typ) : S.typ =
        match List.zip union.kinded_ids type_arguments with
        | Ok pairs -> List.fold_left pairs ~init:typ ~f:(fun typ (kinded_id, type_argument) -> S.typ_subst (S.kopt_kid kinded_id) type_argument typ)
        | Unequal_lengths -> typ
      in
      let constructors =
        let make_constructor (constructor : S.type_union) =
          let S.Tu_aux (Tu_ty_id (typ, identifier), _) = constructor
          in
          (constructor, substitute typ, Ast.Identifier.mk @@ S.string_of_id identifier ^ suffix)
        in
        List.map ~f:make_constructor union.constructors
      in
      let position =
        let positions_of_arguments =
          List.filter_map ~f:(fun identifier -> Ast.Identifier.Map.find type_positions (UnionTypes.identifier_of_sail_id identifier)) @@
            List.concat_map ~f:UnionTypes.type_identifiers_in_type_argument type_arguments
        in
        List.fold_left positions_of_arguments ~init:union.position ~f:Int.max
      in
      let depth =
        List.count ~f:(fun identifier -> Ast.Identifier.Map.mem unions (UnionTypes.identifier_of_sail_id identifier)) @@
          List.concat_map ~f:UnionTypes.type_identifiers_in_type_argument type_arguments
      in
      {
        union_identifier;
        identifier = Ast.Identifier.mk @@ S.string_of_id union.identifier ^ suffix;
        type_arguments;
        constructors;
        position;
        depth;
        family;
      }
    in
    List.map ~f:make_instance union_instances
  in
  {
    environment = environment';
    unions;
    instances   = List.concat_map ~f:make_instances (Ast.Identifier.Map.data unions);
    polymorphic = List.map (UnionTypes.polymorphic_over_unions indexed_definitions unions) ~f:(fun (identifier, _, _, _) -> identifier);
  }


let is_specialised
    (union_instances  : t               )
    (union_identifier : Ast.Identifier.t) : bool
  =
  Ast.Identifier.Map.mem union_instances.unions union_identifier


(* The copies to emit after the definition with the given index, the copies whose arguments mention others last *)
let instances_after
    (union_instances : t  )
    (index           : int) : Instance.t list
  =
  let instances =
    List.filter union_instances.instances ~f:(fun (instance : Instance.t) -> instance.position = index)
  in
  List.stable_sort instances ~compare:(fun (x : Instance.t) (y : Instance.t) -> Int.compare x.depth y.depth)


module Lookup = struct
  type t =
    | NotSpecialised                   (* not a union that is specialised *)
    | Instance of Instance.t
    | Family of Instance.t * S.nexp    (* a width family at the given width *)
    | NoInstance of string             (* a specialised union at type arguments that have no copy, e.g., because they contain type variables *)
end


let lookup
    (union_instances  : t             )
    (union_identifier : S.id          )
    (type_arguments   : S.typ_arg list) : Lookup.t
  =
  let union_identifier' = UnionTypes.identifier_of_sail_id union_identifier
  in
  if
    not (is_specialised union_instances union_identifier')
  then
    Lookup.NotSpecialised
  else begin
    let type_arguments' = List.map ~f:(UnionTypes.normalise_type_argument union_instances.environment) type_arguments
    in
    let family =
      match UnionTypes.family_shape type_arguments' with
      | None                -> None
      | Some (shape, width) -> begin
          Option.map ~f:(fun instance -> (instance, width)) @@
            List.find union_instances.instances ~f:(fun (instance : Instance.t) ->
                instance.family
                && Ast.Identifier.equal instance.union_identifier union_identifier'
                && String.equal (UnionTypes.key_of_type_arguments instance.type_arguments) (UnionTypes.key_of_type_arguments shape))
        end
    in
    match family with
    | Some (instance, width) -> Lookup.Family (instance, width)
    | None -> begin
    let key = UnionTypes.key_of_type_arguments type_arguments'
    in
    let matches (instance : Instance.t) =
      Ast.Identifier.equal instance.union_identifier union_identifier' && String.equal (UnionTypes.key_of_type_arguments instance.type_arguments) key
    in
    match List.find union_instances.instances ~f:matches with
    | Some instance -> Lookup.Instance instance
    | None          -> begin
        let reason =
          if UnionTypes.is_closed type_arguments'
          then Printf.sprintf "no copy of union %s for type arguments %s" (Ast.Identifier.to_string union_identifier') key
          else Printf.sprintf "union %s with type parameter used at non-closed type arguments %s" (Ast.Identifier.to_string union_identifier') key
        in
        Lookup.NoInstance reason
      end
    end
  end


(* Is the constructor (Sail name) one of a specialised union? *)
let is_constructor_of_specialised_union
    (union_instances        : t               )
    (constructor_identifier : Ast.Identifier.t) : bool
  =
  let has_constructor (union : Union.t) =
    List.exists union.constructors ~f:(fun (S.Tu_aux (Tu_ty_id (_, identifier), _)) -> String.equal (S.string_of_id identifier) (Ast.Identifier.to_string constructor_identifier))
  in
  List.exists (Ast.Identifier.Map.data union_instances.unions) ~f:has_constructor


(* The copy with the given name, if any *)
let find_instance
    (union_instances     : t               )
    (instance_identifier : Ast.Identifier.t) : Instance.t option
  =
  List.find union_instances.instances ~f:(fun (instance : Instance.t) -> Ast.Identifier.equal instance.identifier instance_identifier)


(*
   Name of a constructor (Sail name) in the type with the given name:
   the name in the copy if the type is a copy of a specialised union, the Sail name otherwise.
*)
let constructor_in
    (union_instances        : t               )
    (type_identifier        : Ast.Identifier.t)
    (constructor_identifier : Ast.Identifier.t) : Ast.Identifier.t
  =
  match find_instance union_instances type_identifier with
  | Some instance -> Option.value (Instance.constructor instance constructor_identifier) ~default:constructor_identifier
  | None          -> constructor_identifier


let instances (union_instances : t) : Instance.t list =
  union_instances.instances


(* The Sail definition of the union of which the instance is a copy *)
let union_definition
    (union_instances : t         )
    (instance        : Instance.t) : Sail.sail_definition option
  =
  Option.map (Ast.Identifier.Map.find union_instances.unions instance.union_identifier) ~f:(fun (union : Union.t) -> union.definition)


(* Whether the function stays polymorphic in a type over a specialised union: the translation leaves it out *)
let is_polymorphic_function
    (union_instances : t   )
    (identifier      : S.id) : bool
  =
  List.exists union_instances.polymorphic ~f:(fun identifier' -> String.equal (S.string_of_id identifier) (S.string_of_id identifier'))


(* Whether the definition is the val spec or the function of a function that stays polymorphic (see is_polymorphic_function) *)
let is_polymorphic_function_definition
    (union_instances : t                   )
    (definition      : Sail.sail_definition) : bool
  =
  match UnionTypes.definition_name definition with
  | Some name -> is_polymorphic_function union_instances (S.mk_id name)
  | None      -> false

open ExtBase

let pp (identifier : Identifier.t) : PP.t =
  PP.annotate [%here] @@ PP.string @@ Identifier.to_string identifier

(* todo make functions below configurable *)

(*
   The reified names below put a letter in front of the Sail name and keep its case: Sail names are case-sensitive
   (mode and MODE can be two different types), and Rocq constructor names share one namespace
*)

let reified_enum_name (identifier : Identifier.t) : Identifier.t =
  Identifier.add_prefix "E" identifier


let reified_record_name (identifier : Identifier.t) : Identifier.t =
  Identifier.add_prefix "R" identifier


let reified_variant_name (identifier : Identifier.t) : Identifier.t =
  Identifier.add_prefix "U" identifier


let reified_variant_constructors_collection_name (variant_identifier : Identifier.t) : Identifier.t =
  Identifier.add_suffix "Constructor" variant_identifier


(* K followed by the constructor's name: Load and LOAD can be constructors of different unions *)
let reified_variant_constructor_name (identifier : Identifier.t) : Identifier.t =
  Identifier.add_prefix "K" identifier


let record_constructor_name (identifier : Identifier.t) : Identifier.t =
  Identifier.add_prefix "Mk" identifier


(*
   Name of the Rocq projection for a record field.

   Rocq record projections are global, whereas Sail allows different structs to share field names
   (e.g., CHERIoT's Capability and EncCapability both have address, B, T and reserved).
   Prefixing each projection with the name of its record keeps the names unique and stable:
   adding a struct never renames the projections of another one.
   Only the Rocq projections are renamed; µSail refers to fields by their Sail names (as strings).
*)
let record_field_projection_name
    (record_identifier : Identifier.t)
    (field_identifier  : Identifier.t) : Identifier.t
  =
  Identifier.add_prefix (Identifier.to_string record_identifier ^ "_") field_identifier


(*
   A printed name, marked as a reference to the definition of identifier, for the source map. The name
   can differ from the identifier: an enum E is printed as its reified name Ee in ty.enum Ee.
*)
let annotate_reference
    ~(target    : SourceOrigin.Target.t)
    (identifier : Identifier.t          )
    (printed    : PP.t                  ) : PP.t
  =
  PP.annotate_origin (Reference { target; name = Identifier.to_string identifier }) printed


(*
   The identifier, marked as a reference to the definition it names, for the source map: a function
   (in a call, its Fun constructor or its case in FunDef), a register (read or written), a type or a
   constructor
*)
let pp_reference
    ~(target    : SourceOrigin.Target.t)
    (identifier : Identifier.t          ) : PP.t
  =
  annotate_reference ~target identifier @@ pp identifier


(* The reified name of a type (ty.enum Ee, ty.union Uu, ty.record Rr), as a reference to the type *)
let pp_reified_type_reference
    (reified_name : Identifier.t -> Identifier.t)
    (identifier   : Identifier.t                ) : PP.t
  =
  annotate_reference ~target:Type identifier @@ pp @@ reified_name identifier

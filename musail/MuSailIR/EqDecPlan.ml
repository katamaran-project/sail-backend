(*
   How the base module decides equality of each type definition (see TypeDef): which EqDec instance it
   gets (NanosailToMicrosail.EqDec prints the instances themselves), and whether it needs Derive NoConfusion.
   NanosailToMicrosail.Katamaran.pp_no_confusion and pp_eqdecs both follow this plan, so that NoConfusion is
   derived exactly for the types whose instance is Derive EqDec.
*)
open ExtBase


type t =
  | NoInstance   (* abbreviations and sums: no instance of their own *)
  | Numbered     (* enums: to_N maps each value to its position (NanosailToMicrosail.EqDec.pp_enum_definition_instance) *)
  | ViaTag       (* unions without type parameters: through their constructor tag and fields (NanosailToMicrosail.EqDec.pp_variant_instance) *)
  | Derived      (* records, and unions with type parameters: Derive EqDec, which needs Derive NoConfusion *)


let equal (x : t) (y : t) : bool =
  match x, y with
  | NoInstance, NoInstance -> true
  | Numbered  , Numbered   -> true
  | ViaTag    , ViaTag     -> true
  | Derived   , Derived    -> true
  | NoInstance, (Numbered | ViaTag | Derived)
  | Numbered  , (NoInstance | ViaTag | Derived)
  | ViaTag    , (NoInstance | Numbered | Derived)
  | Derived   , (NoInstance | Numbered | ViaTag) -> false


let to_string (plan : t) : string =
  match plan with
  | NoInstance -> "NoInstance"
  | Numbered   -> "Numbered"
  | ViaTag     -> "ViaTag"
  | Derived    -> "Derived"


(*
   union option('a) = { Some : 'a, None : unit } is Derived: its instance must be parameterized by
   an EqDec instance for 'a, which Derive does for us. union ast = { ... } is ViaTag.
   A width family such as MemoryOpResult_bits('n) has type parameters too, so it is Derived.
*)
let of_variant (variant_definition : TypeDef.Variant.t) : t =
  let Ast.TypeQuantifier.TypeQuantifier items = variant_definition.type_quantifier
  in
  if List.is_empty items
  then ViaTag
  else Derived


let of_type_definition (type_definition : TypeDef.t) : t =
  match type_definition with
  | Abbreviation _                  -> NoInstance
  | Sum          _                  -> NoInstance
  | Enum         _                  -> Numbered
  | Variant      variant_definition -> of_variant variant_definition
  | Record       _                  -> Derived


(* Derive EqDec relies on NoConfusion; the other instances do not, and nothing else in the generated code uses it *)
let needs_no_confusion (plan : t) : bool =
  match plan with
  | Derived                        -> true
  | NoInstance | Numbered | ViaTag -> false


(*
   The tag types Unions and Records (one value per union or record) are numbered like enums, unless one of
   their values is a width family (see Ast.TypeFamily), such as Rs (kid__m : nat) for struct S('m): then the tag takes the width
   too, and its instance injects into N * nat (NanosailToMicrosail.EqDec.pp_indexed_tag_instance).
*)
module Tags = struct
  type t =
    | Numbered
    | Indexed

  let equal (x : t) (y : t) : bool =
    match x, y with
    | Numbered, Numbered -> true
    | Indexed , Indexed  -> true
    | Numbered, Indexed
    | Indexed , Numbered -> false

  let to_string (plan : t) : string =
    match plan with
    | Numbered -> "Numbered"
    | Indexed  -> "Indexed"

  let of_type_quantifiers (type_quantifiers : Ast.TypeQuantifier.t list) : t =
    if List.exists type_quantifiers ~f:Ast.TypeFamily.is_family
    then Indexed
    else Numbered

  let of_variants (variant_definitions : TypeDef.Variant.t list) : t =
    of_type_quantifiers @@ List.map variant_definitions ~f:(fun (definition : TypeDef.Variant.t) -> definition.type_quantifier)

  let of_records (record_definitions : TypeDef.Record.t list) : t =
    of_type_quantifiers @@ List.map record_definitions ~f:(fun (definition : TypeDef.Record.t) -> definition.type_quantifier)

  (* the generic part of the indexed instances (NanosailToMicrosail.EqDec.pp_indexed_tag_generic_definitions) is emitted once, if either needs it *)
  let needs_indexed_generic_definitions ~(unions : t) ~(records : t) : bool =
    match unions, records with
    | Indexed , (Numbered | Indexed) -> true
    | Numbered, Indexed              -> true
    | Numbered, Numbered             -> false
end

(*
   The type definitions of a muSail program, as the translation decides them: nanosail's type definitions
   (Nanosail.Ast.Definition.Type) with muSail types (see Ty) for the fields, the constructors and the aliases.
   Rocq prints them: the Rocq types (Types), the tag types and the kits of the base module
   (BaseModule), and their EqDec instances (EqDec, see eq_dec_plan).

     union U('n) = { A : bits('n), B : (int, bool) }

   becomes

     Variant { identifier = U; type_quantifier = 'n : Int; constructors = [ A, [ Bitvector (Size n) ]; B, [ Int; Bool ] ] }

   The size of a type in a type definition is decided outside any function: nothing is a hole for being
   unbound (see Translation.decide_size).
*)
open ExtBase

module Identifier     = Nanosail.Ast.Identifier
module TypeQuantifier = Nanosail.Ast.TypeQuantifier


let equal_type_quantifier (type_quantifier : TypeQuantifier.t) (type_quantifier' : TypeQuantifier.t) : bool =
  let TypeQuantifier.TypeQuantifier items  = type_quantifier
  and TypeQuantifier.TypeQuantifier items' = type_quantifier'
  in
  let equal_item ((identifier, kind) : Identifier.t * Nanosail.Ast.Kind.t) ((identifier', kind') : Identifier.t * Nanosail.Ast.Kind.t) : bool =
    Identifier.equal identifier identifier' && Fun.equal_kind kind kind'
  in
  List.equal equal_item items items'


(* A union: one constructor per case, with the types of its fields (none for a constructor of unit) *)
module Variant = struct
  type constructor = Identifier.t * Ty.t list

  type t =
    {
      identifier      : Identifier.t    ;
      type_quantifier : TypeQuantifier.t;   (* the parameter of a width family (see Nanosail.Ast.TypeFamily) *)
      constructors    : constructor list;
    }

  let equal (variant : t) (variant' : t) : bool =
    let equal_constructor ((identifier, fields) : constructor) ((identifier', fields') : constructor) : bool =
      Identifier.equal identifier identifier' && List.equal Ty.equal fields fields'
    in
    Identifier.equal variant.identifier variant'.identifier
    && equal_type_quantifier variant.type_quantifier variant'.type_quantifier
    && List.equal equal_constructor variant.constructors variant'.constructors
end


(* A union translated as a sum (ty.sum, see translate-union-as-sum): it has no Rocq type of its own *)
module Sum = struct
  type constructor =
    {
      constructor_identifier : Identifier.t;
      field_type             : Ty.t        ;
    }

  type t =
    {
      identifier      : Identifier.t    ;
      type_quantifier : TypeQuantifier.t;
      left            : constructor     ;
      right           : constructor     ;
    }

  let equal (sum : t) (sum' : t) : bool =
    let equal_constructor (constructor : constructor) (constructor' : constructor) : bool =
      Identifier.equal constructor.constructor_identifier constructor'.constructor_identifier
      && Ty.equal constructor.field_type constructor'.field_type
    in
    Identifier.equal sum.identifier sum'.identifier
    && equal_type_quantifier sum.type_quantifier sum'.type_quantifier
    && equal_constructor sum.left sum'.left
    && equal_constructor sum.right sum'.right
end


module Enum = struct
  type t =
    {
      identifier : Identifier.t     ;
      cases      : Identifier.t list;
    }

  let equal (enum : t) (enum' : t) : bool =
    Identifier.equal enum.identifier enum'.identifier
    && List.equal Identifier.equal enum.cases enum'.cases
end


module Record = struct
  type t =
    {
      identifier      : Identifier.t              ;
      type_quantifier : TypeQuantifier.t          ;   (* the parameter of a width family (see Nanosail.Ast.TypeFamily) *)
      fields          : (Identifier.t * Ty.t) list;
    }

  let equal (record : t) (record' : t) : bool =
    let equal_field ((identifier, typ) : Identifier.t * Ty.t) ((identifier', typ') : Identifier.t * Ty.t) : bool =
      Identifier.equal identifier identifier' && Ty.equal typ typ'
    in
    Identifier.equal record.identifier record'.identifier
    && equal_type_quantifier record.type_quantifier record'.type_quantifier
    && List.equal equal_field record.fields record'.fields
end


(*
   type xlen : Int = 32 (a numeric abbreviation, a Rocq definition of a nat), type b : Bool = 'n > 0 (a
   constraint), or type word = bits(32) (an alias, a notation ty.word for the muSail type and a definition
   of the Rocq type of its values)
*)
module Abbreviation = struct
  type type_abbreviation =
    | NumericExpression of TypeQuantifier.t * Ty.size
    | NumericConstraint of TypeQuantifier.t * Nanosail.Ast.Numeric.Constraint.t
    | Alias             of TypeQuantifier.t * Ty.t

  type t =
    {
      identifier   : Identifier.t     ;
      abbreviation : type_abbreviation;
    }

  let equal_type_abbreviation (abbreviation : type_abbreviation) (abbreviation' : type_abbreviation) : bool =
    match abbreviation, abbreviation' with
    | NumericExpression (quantifier, size), NumericExpression (quantifier', size') -> begin
        equal_type_quantifier quantifier quantifier' && Ty.equal_size size size'
      end
    | NumericConstraint (quantifier, constraint_), NumericConstraint (quantifier', constraint_') -> begin
        equal_type_quantifier quantifier quantifier' && Nanosail.Ast.Numeric.Constraint.equal constraint_ constraint_'
      end
    | Alias (quantifier, typ), Alias (quantifier', typ') -> begin
        equal_type_quantifier quantifier quantifier' && Ty.equal typ typ'
      end
    | NumericExpression _, (NumericConstraint _ | Alias _)
    | NumericConstraint _, (NumericExpression _ | Alias _)
    | Alias _, (NumericExpression _ | NumericConstraint _) -> false

  let equal (abbreviation : t) (abbreviation' : t) : bool =
    Identifier.equal abbreviation.identifier abbreviation'.identifier
    && equal_type_abbreviation abbreviation.abbreviation abbreviation'.abbreviation
end


type t =
  | Abbreviation of Abbreviation.t
  | Variant      of Variant.t
  | Sum          of Sum.t
  | Enum         of Enum.t
  | Record       of Record.t


let identifier (type_definition : t) : Identifier.t =
  match type_definition with
  | Abbreviation definition -> definition.identifier
  | Variant definition      -> definition.identifier
  | Sum definition          -> definition.identifier
  | Enum definition         -> definition.identifier
  | Record definition       -> definition.identifier


let equal (type_definition : t) (type_definition' : t) : bool =
  match type_definition, type_definition' with
  | Abbreviation definition, Abbreviation definition' -> Abbreviation.equal definition definition'
  | Variant definition, Variant definition'           -> Variant.equal definition definition'
  | Sum definition, Sum definition'                   -> Sum.equal definition definition'
  | Enum definition, Enum definition'                 -> Enum.equal definition definition'
  | Record definition, Record definition'             -> Record.equal definition definition'
  | Abbreviation _, _ -> false
  | Variant _, _      -> false
  | Sum _, _          -> false
  | Enum _, _         -> false
  | Record _, _       -> false


(*
   The fields of a union constructor as one value (see Nanosail.Ast.ConstructorFields): unit, the field's type, a pair
   (ty.prod) or a tuple (ty.tuple)
*)
let packed_type (field_types : Ty.t list) : Ty.t =
  match Nanosail.Ast.ConstructorFields.of_fields field_types with
  | NoField               -> Unit
  | OneField field_type   -> field_type
  | Pair (first, second)  -> Prod (first, second)
  | Tuple field_types     -> Tuple field_types


(* The definitions of each kind, in order, with what each comes with ('source, such as its Sail definition) *)
let enums (definitions : ('source * t) list) : ('source * Enum.t) list =
  List.filter_map definitions ~f:(fun (source, definition) ->
      match definition with
      | Enum enum -> Some (source, enum)
      | Abbreviation _ | Variant _ | Sum _ | Record _ -> None
    )

let variants (definitions : ('source * t) list) : ('source * Variant.t) list =
  List.filter_map definitions ~f:(fun (source, definition) ->
      match definition with
      | Variant variant -> Some (source, variant)
      | Abbreviation _ | Enum _ | Sum _ | Record _ -> None
    )

let records (definitions : ('source * t) list) : ('source * Record.t) list =
  List.filter_map definitions ~f:(fun (source, definition) ->
      match definition with
      | Record record -> Some (source, record)
      | Abbreviation _ | Enum _ | Sum _ | Variant _ -> None
    )

(* The aliases (type word = bits(32)): their names, parameters and types *)
let aliases (definitions : ('source * t) list) : ('source * (Identifier.t * (TypeQuantifier.t * Ty.t))) list =
  List.filter_map definitions ~f:(fun (source, definition) ->
      match definition with
      | Abbreviation { identifier; abbreviation = Alias (type_quantifier, typ) } -> Some (source, (identifier, (type_quantifier, typ)))
      | Abbreviation { identifier = _; abbreviation = (NumericExpression _ | NumericConstraint _) }
      | Enum _ | Sum _ | Variant _ | Record _ -> None
    )

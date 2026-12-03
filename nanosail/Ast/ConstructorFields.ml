(*
   The fields of a union constructor as one value. muSail's unions have one field per constructor
   (exp_union U K e, and unionv_fold/unionv_unfold in the base module), so

     union U = { A : unit, B : bits(8), C : (bool, bits(8)), D : (bool, bool, bits(8)) }

   has the fields of A packed as unit (no field), of B as bits(8) (one field: itself), of C as the pair
   ty.prod bool (bits 8), and of D as the tuple ty.tuple [bool; bool; bits 8]. muSail tells a pair, whose
   value is (a, b), from a longer tuple, whose value is Katamaran's EnvRec (tt, a, b, c).
   The base module, the EqDec instances and the union expressions all pack the fields this way
   (NanosailToMicrosail.BaseModule, EqDec, Expressions.pp_variant).
*)
open ExtBase


type 'a t =
  | NoField
  | OneField   of 'a
  | Pair       of 'a * 'a
  | Tuple      of 'a list      (* three or more *)


let of_fields (fields : 'a list) : 'a t =
  match fields with
  | []                       -> NoField
  | [ field ]                -> OneField field
  | [ first; second ]        -> Pair (first, second)
  | (_ :: _ :: _ :: _) as fields -> Tuple fields


(* The type of the packed fields: unit, the field's type, or a tuple type (printed as ty.prod for two, ty.tuple for more) *)
let packed_type (field_types : Type.t list) : Type.t =
  match of_fields field_types with
  | NoField               -> Unit
  | OneField field_type   -> field_type
  | Pair (first, second)  -> Tuple [ first; second ]
  | Tuple field_types     -> Tuple field_types


let to_string (to_string_field : 'a -> string) (packed : 'a t) : string =
  match packed with
  | NoField               -> "NoField"
  | OneField field        -> Printf.sprintf "OneField %s" (to_string_field field)
  | Pair (first, second)  -> Printf.sprintf "Pair (%s, %s)" (to_string_field first) (to_string_field second)
  | Tuple fields          -> Printf.sprintf "Tuple [%s]" (String.concat ~sep:"; " (List.map ~f:to_string_field fields))


let equal (equal_field : 'a -> 'a -> bool) (packed_1 : 'a t) (packed_2 : 'a t) : bool =
  match packed_1, packed_2 with
  | NoField             , NoField               -> true
  | OneField field_1    , OneField field_2      -> equal_field field_1 field_2
  | Pair (a_1, b_1)     , Pair (a_2, b_2)       -> equal_field a_1 a_2 && equal_field b_1 b_2
  | Tuple fields_1      , Tuple fields_2        -> List.equal equal_field fields_1 fields_2
  | NoField             , (OneField _ | Pair _ | Tuple _)
  | OneField _          , (NoField | Pair _ | Tuple _)
  | Pair _              , (NoField | OneField _ | Tuple _)
  | Tuple _             , (NoField | OneField _ | Pair _)   -> false

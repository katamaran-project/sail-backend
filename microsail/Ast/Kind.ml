(*
   The kind of a type-level parameter, as the translation gives it to muSail: Int for a size ('n in
   bits('n), a nat in Rocq), Type for a type variable ('a, a Ty), Bool for a boolean.
*)

type t =
  | Type
  | Int
  | Bool


let equal (kind : t) (kind' : t) : bool =
  match kind, kind' with
  | Type, Type -> true
  | Int , Int  -> true
  | Bool, Bool -> true
  | Type, (Int | Bool)
  | Int , (Type | Bool)
  | Bool, (Type | Int) -> false


let to_string (kind : t) : string =
  match kind with
  | Type -> "Type"
  | Int  -> "Int"
  | Bool -> "Bool"

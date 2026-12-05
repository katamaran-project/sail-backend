(*
   The comparison of a comparison operator: <, <=, > or >=, on integers or on bitvectors (see Signedness).
*)

type t =
  | LessThanOrEqualTo
  | LessThan
  | GreaterThanOrEqualTo
  | GreaterThan


let equal (comparison : t) (comparison' : t) : bool =
  match comparison, comparison' with
  | LessThanOrEqualTo   , LessThanOrEqualTo    -> true
  | LessThan            , LessThan             -> true
  | GreaterThanOrEqualTo, GreaterThanOrEqualTo -> true
  | GreaterThan         , GreaterThan          -> true
  | LessThanOrEqualTo   , (LessThan | GreaterThanOrEqualTo | GreaterThan)
  | LessThan            , (LessThanOrEqualTo | GreaterThanOrEqualTo | GreaterThan)
  | GreaterThanOrEqualTo, (LessThanOrEqualTo | LessThan | GreaterThan)
  | GreaterThan         , (LessThanOrEqualTo | LessThan | GreaterThanOrEqualTo) -> false


let to_string (comparison : t) : string =
  match comparison with
  | LessThanOrEqualTo    -> "<="
  | LessThan             -> "<"
  | GreaterThanOrEqualTo -> ">="
  | GreaterThan          -> ">"

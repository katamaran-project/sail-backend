(*
   How a bitvector comparison reads its operands: as signed or as unsigned integers.
*)

type t =
  | Signed
  | Unsigned


let equal (signedness : t) (signedness' : t) : bool =
  match signedness, signedness' with
  | Signed  , Signed   -> true
  | Unsigned, Unsigned -> true
  | Signed  , Unsigned -> false
  | Unsigned, Signed   -> false


let to_string (signedness : t) : string =
  match signedness with
  | Signed   -> "signed"
  | Unsigned -> "unsigned"

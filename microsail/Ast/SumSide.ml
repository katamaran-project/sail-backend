(*
   One of the two sides of a sum type (muSail's ty.sum): Left is inl, Right is inr.
*)

type t =
  | Left
  | Right


let equal (side : t) (side' : t) : bool =
  match side, side' with
  | Left , Left  -> true
  | Right, Right -> true
  | Left , Right -> false
  | Right, Left  -> false


let to_string (side : t) : string =
  match side with
  | Left  -> "Left"
  | Right -> "Right"

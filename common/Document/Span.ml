(*

   Where an annotated part of a document ended up when the document was rendered as text.

   Positions are relative to the rendered document: line 0 is its first line, columns count bytes
   from 0, and the stop is exclusive (the position just after the part's last character).
   Whoever writes the text into a file adds the line at which the document starts.

*)
open ExtBase


module Position = struct
  type t = {
    line   : int;   (* from 0, relative to the document's first line *)
    column : int;   (* from 0, in bytes *)
  }

  let equal
      (position_1 : t)
      (position_2 : t) : bool
    =
    Int.equal position_1.line position_2.line
    && Int.equal position_1.column position_2.column

  let compare
      (position_1 : t)
      (position_2 : t) : int
    =
    match Int.compare position_1.line position_2.line with
    | 0     -> Int.compare position_1.column position_2.column
    | order -> order

  let to_string (position : t) : string =
    Printf.sprintf "%d:%d" position.line position.column
end


(* origin is what the annotation said the part comes from *)
type 'origin t = {
  origin : 'origin;
  start  : Position.t;
  stop   : Position.t;   (* exclusive *)
}


let equal
    (equal_origin : 'origin -> 'origin -> bool)
    (span_1       : 'origin t                 )
    (span_2       : 'origin t                 ) : bool
  =
  equal_origin span_1.origin span_2.origin
  && Position.equal span_1.start span_2.start
  && Position.equal span_1.stop span_2.stop


(* By start; of two spans with the same start, the one that ends later (the enclosing one) first *)
let compare_positions
    (span_1 : 'origin t)
    (span_2 : 'origin t) : int
  =
  match Position.compare span_1.start span_2.start with
  | 0     -> Position.compare span_2.stop span_1.stop
  | order -> order


let to_string
    (origin_to_string : 'origin -> string)
    (span             : 'origin t        ) : string
  =
  Printf.sprintf "%s: %s-%s" (origin_to_string span.origin) (Position.to_string span.start) (Position.to_string span.stop)

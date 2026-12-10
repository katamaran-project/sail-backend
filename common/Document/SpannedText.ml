(*

   Text with the spans of the annotated parts in it (see Span), as an output is put together from
   pieces: a template's own lines, the text of its blocks, the Require lines of a generated file.
   Concatenating texts moves the spans of each text by the text before it; this is the only place
   that computes where a piece ends up.

*)
open ExtBase


type 'origin t = {
  text  : string;
  spans : 'origin Span.t list;   (* positions relative to the start of text, sorted (see Span.compare_positions) *)
}


let equal
    (equal_origin : 'origin -> 'origin -> bool)
    (text_1       : 'origin t                 )
    (text_2       : 'origin t                 ) : bool
  =
  String.equal text_1.text text_2.text
  && List.equal (Span.equal equal_origin) text_1.spans text_2.spans


(* Text without spans, such as a template's own lines *)
let of_string (text : string) : 'origin t =
  { text; spans = [] }


(* The position just after the text: its number of line breaks, and the length in bytes of its last line *)
let end_position (text : string) : Span.Position.t =
  match String.rindex text '\n' with
  | Some index -> { line = String.count text ~f:(Char.equal '\n'); column = String.length text - index - 1 }
  | None       -> { line = 0; column = String.length text }


(*
   Where a position of a text ends up after text that ends at offset: on its first line, the columns
   move right by offset's column; the lines below keep their columns
*)
let shift_position
    ~(offset   : Span.Position.t)
     (position : Span.Position.t) : Span.Position.t
  =
  if Int.equal position.line 0
  then { line = offset.line; column = offset.column + position.column }
  else { line = offset.line + position.line; column = position.column }


let shift_span
    ~(offset : Span.Position.t)
     (span   : 'origin Span.t ) : 'origin Span.t
  =
  { span with start = shift_position ~offset span.start; stop = shift_position ~offset span.stop }


(* The texts one after the other, with the spans of each moved to where its text ends up *)
let concat (texts : 'origin t list) : 'origin t =
  let _, shifted_spans =
    List.fold texts ~init:(({ line = 0; column = 0 } : Span.Position.t), []) ~f:(fun (offset, spans) (text : 'origin t) ->
        let shifted =
          List.map text.spans ~f:(shift_span ~offset)
        in
        (shift_position ~offset (end_position text.text), List.rev_append shifted spans))
  in
  {
    text  = String.concat ~sep:"" @@ List.map texts ~f:(fun (text : 'origin t) -> text.text);
    spans = List.rev shifted_spans;
  }

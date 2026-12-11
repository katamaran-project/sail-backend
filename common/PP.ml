(*

   Pretty Printing Module

   See Document for functions provided by this module.

*)
open ExtBase


(*
   An annotation holds the OCaml locations of the code that printed a part (shown by the HTML output),
   and the origins of the part for the source map (see SourceOrigin and to_string_with_origins).
   Combining nested annotations concatenates them: the innermost come last.
*)
module Annotation = struct
  type t = {
    ocaml_locations : string list;
    origins         : SourceOrigin.t list;
  }

  let empty : t = { ocaml_locations = []; origins = [] }

  (* only the OCaml locations are shown: an annotation with only origins has no tooltip *)
  let has_tooltip (annotation : t) : bool =
    not @@ List.is_empty annotation.ocaml_locations

  let combine
      (annotation_1 : t)
      (annotation_2 : t) : t
    =
    {
      ocaml_locations = List.append annotation_1.ocaml_locations annotation_2.ocaml_locations;
      origins         = List.append annotation_1.origins annotation_2.origins;
    }

  let to_html (annotation : t) : Html.t =
    Html.unordered_list @@ List.map ~f:Html.escape_string @@ List.rev annotation.ocaml_locations
end


module Doc = Document.Make(Annotation)
include Doc

let annotate
    (ocaml_location : Lexing.position)
    ?(label         : string option  )
    (document       : t              ) : t
  =
  let { pos_fname; pos_lnum; _ } : Lexing.position = ocaml_location
  in
  let annotation =
    match label with
    | Some label -> Printf.sprintf "%s:%d %s" pos_fname pos_lnum label
    | None       -> Printf.sprintf "%s:%d"    pos_fname pos_lnum
  in
  annotate { ocaml_locations = [ annotation ]; origins = [] } document


(* The document comes from origin, for the source map *)
let annotate_origin
    (origin   : SourceOrigin.t)
    (document : t             ) : t
  =
  Doc.annotate { ocaml_locations = []; origins = [ origin ] } document


(* The text of to_string, and where each origin of the document ended up in it (see Document.Span) *)
let to_string_with_origins (document : t) : string * SourceOrigin.t Document.Span.t list =
  to_string_with_spans ~keep:(fun (annotation : Annotation.t) -> annotation.origins) document

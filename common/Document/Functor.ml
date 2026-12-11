open ExtBase


module type ANNOTATION = sig
  type t

  val empty       : t
  val has_tooltip : t -> bool     (* whether the HTML output shows it, with to_html, as a tooltip *)
  val combine     : t -> t -> t
  val to_html     : t -> Html.t
end

module type DOCUMENT = sig
  type t
  type annotation

  val is_empty       : t -> bool
  val is_single_line : t -> bool

  val measure        : t -> int * int
  val decorate       : AnsiColor.Decoration.t list -> t -> t
  val undecorate     : t -> t

  val to_string      : t -> string
  val to_strings     : t -> string list   (* the lines; to_string writes them joined with newlines *)

  (*
     The text of to_string, with a span for each origin of each annotated part: keep says which
     origins an annotation holds (none for most). A part that writes no text has no span.
     Only for undecorated documents, as the outputs write them (see render_undecorated);
     raises Invalid_argument for a decorated one or a horizontal one with a part without lines.
  *)
  val to_string_with_spans : keep:(annotation -> 'origin list) -> t -> string * 'origin Span.t list
  val to_html        : t -> Html.t

  val empty          : t
  val string         : string -> t
  val horizontal     : t list -> t
  val vertical       : t list -> t
  val annotate       : annotation -> t -> t
end


module Make(Annotation : ANNOTATION) : (DOCUMENT with type annotation = Annotation.t) = struct
  (*
     Should never be created directly by client.
     Factory functions are to be used instead.
  *)
  type t =
    | Empty
    | String     of string
    | Horizontal of t * t
    | Vertical   of t * t
    | Annotated  of t * Annotation.t
    | Decorated  of t * AnsiColor.Decoration.t list

  type annotation = Annotation.t


  let rec is_empty (document : t) : bool =
    (* relies on the fact that document values are always created using the factory functions and therefore normalized *)
    match document with
     | Empty              -> true
     | String _           -> false
     | Horizontal (_, _)  -> false
     | Vertical (_, _)    -> false
     | Annotated (doc, _) -> is_empty doc
     | Decorated (doc, _) -> is_empty doc


  let rec is_single_line (document : t) : bool =
    match document with
    | Empty               -> true
    | String _            -> true
    | Horizontal (d1, d2) -> is_single_line d1 && is_single_line d2
    | Vertical (_, _)     -> false
    | Annotated (doc, _)  -> is_single_line doc
    | Decorated (doc, _)  -> is_single_line doc


  type annotated_string =
    | AnnotatedString of { string : string; annotation : Annotation.t; undecorated_length : int }
    | Concatenation of annotated_string * annotated_string


  let rec length (annotated_string : annotated_string) : int =
    match annotated_string with
    | AnnotatedString { undecorated_length; _ } -> undecorated_length
    | Concatenation (s1, s2)                    -> length s1 + length s2


  let to_annotated_strings (document : t) : annotated_string list =
    let rec to_annotated_strings
        (accumulated_annotation : Annotation.t               )
        (current_decoration     : AnsiColor.Decoration.t list)
        (document               : t                          ) : annotated_string list
      =
      match document with
      | Empty -> []

      | String string -> begin
          [
            AnnotatedString {
              string;
              annotation=accumulated_annotation;
              undecorated_length = String.length string
            }
          ]
        end

      | Horizontal (left, right) -> begin
          let left'  = to_annotated_strings accumulated_annotation current_decoration left
          and right' = to_annotated_strings accumulated_annotation current_decoration right
          in
          match List.split_last left' with
          | Some (upper_left', last_left') -> begin
              match right' with
              | [] -> failwith "error"
              | first_right' :: bottom_right' -> begin
                  let indentation =
                    AnnotatedString {
                      string             = String.repeat " " (length last_left');
                      annotation         = Annotation.empty;
                      undecorated_length = length last_left';
                    }
                  in
                  List.concat [
                    upper_left';
                    [Concatenation (last_left', first_right')];
                    List.map ~f:(fun s -> Concatenation (indentation, s)) bottom_right'
                  ]
                end
            end
          | None -> failwith "TODO"
        end

      | Vertical (top, bottom) -> begin
          List.concat [
            to_annotated_strings accumulated_annotation current_decoration top;
            to_annotated_strings accumulated_annotation current_decoration bottom
          ]
        end

      | Decorated (subdocument, decorations) -> begin
          let subresults =
            to_annotated_strings accumulated_annotation decorations subdocument
          in
          let activate_decoration =
            AnsiColor.to_escape_sequence decorations
          and deactivate_decoration =
            AnsiColor.to_escape_sequence current_decoration
          in
          let decorate_string (string : string) : string
            =
            String.concat [
              activate_decoration;
              string;
              deactivate_decoration
            ]
          in
          let rec decorate_annotated_string (annotated_string : annotated_string) : annotated_string =
            match annotated_string with
             | AnnotatedString { string; annotation; undecorated_length } -> AnnotatedString { string = decorate_string string; annotation; undecorated_length }
             | Concatenation (child_1, child_2)                           -> Concatenation (decorate_annotated_string child_1, decorate_annotated_string child_2)
          in
          List.map ~f:decorate_annotated_string subresults
        end

      | Annotated (doc, annotation) -> begin
          to_annotated_strings
            (Annotation.combine accumulated_annotation annotation)
            current_decoration
            doc
        end
    in
    to_annotated_strings Annotation.empty [] document


  (*
     Appends the strings of an annotated string to a buffer.
     A line nested in many horizontal documents is a deep tree of concatenations:
     concatenating the strings at each level would copy the line once per level.
  *)
  let rec add_stripped_annotation
      (buffer : Buffer.t        )
      (s      : annotated_string) : unit
    =
    match s with
    | AnnotatedString {string; _} -> Buffer.add_string buffer string
    | Concatenation (s1, s2)      -> begin
        add_stripped_annotation buffer s1;
        add_stripped_annotation buffer s2
      end


  let strip_annotation (s : annotated_string) : string =
    match s with
    | AnnotatedString {string; _} -> string
    | Concatenation (_, _)        -> begin
        let buffer = Buffer.create (length s)
        in
        add_stripped_annotation buffer s;
        Buffer.contents buffer
      end


  let to_strings (document : t) : string list =
    List.map ~f:strip_annotation @@ to_annotated_strings document


  let measure_width (document : t) : int =
    let strings = to_strings document
    in
    Option.value ~default:0 begin
      List.max_elt ~compare:Int.compare @@ List.map ~f:String.length strings
    end


  let measure_height (document : t) : int =
    let strings = to_strings document
    in
    List.length strings


  (* todo improve implementation *)
  let measure (document : t) : int * int =
    (measure_width document, measure_height document)


  let decorate
      (decorations : AnsiColor.Decoration.t list)
      (document    : t                          ) : t
    =
    if
      is_empty document
    then
      Empty
    else
      Decorated (document, decorations)

  let rec undecorate (document : t) : t =
    match (document : t) with
    | Empty                               -> document
    | String _                            -> document
    | Horizontal (document_1, document_2) -> Horizontal (undecorate document_1, undecorate document_2)
    | Vertical (document_1, document_2)   -> Vertical (undecorate document_1, undecorate document_2)
    | Annotated (document, annotation)    -> Annotated (undecorate document, annotation)
    | Decorated (document, _)             -> document


  (*
     Joins the lines of to_strings with newlines, writing each line straight into one buffer.
     Used for documents that the faster render_undecorated below does not handle.
  *)
  let to_string_via_lines (document : t) : string =
    let buffer = Buffer.create 1024
    in
    let add_line (index : int) (line : annotated_string) : unit =
      if index > 0 then Buffer.add_char buffer '\n';
      add_stripped_annotation buffer line
    in
    List.iteri ~f:add_line @@ to_annotated_strings document;
    Buffer.contents buffer


  exception Unsupported_by_render_undecorated


  (*
     Writes the same text as to_string_via_lines, in time linear in the size of the document.
     to_annotated_strings lays out a horizontal document by indenting every line of its right part
     after its first by the width of the last line of its left part; the lines of a document nested
     in many horizontal documents are therefore rebuilt once per level.
     Here the text is written left to right instead: every line of a document starts at the column
     where its first line starts, so a new line is indented up to that column.

     A part of a vertical document can have no lines (Empty, or an annotated Empty), and then adds no
     line break. So the line break between the parts is only written when the bottom part writes its
     first string: pending_line_break holds the column its new line is indented to until then.

     Raises Unsupported_by_render_undecorated for decorated documents, where to_annotated_strings
     decorates the indentation inside the decorated part (but not outside it), and for the
     horizontal documents with a part that has no lines, on which to_annotated_strings fails.
  *)
  (*
     The spans of the annotated parts are recorded while the text is written, so they cannot disagree
     with it (see to_string_with_spans). A part's span starts where its first string is written (after
     a pending line break, at the start of the new line) and stops after its last string.
  *)
  let render_undecorated
      ~(keep     : Annotation.t -> 'origin list)
      (document  : t                           ) : string * 'origin Span.t list
    =
    let buffer             : Buffer.t       = Buffer.create 1024
    and line               : int ref        = ref 0
    and column             : int ref        = ref 0
    and pending_line_break : int option ref = ref None
    (* the starts of the annotated parts that have not written a string yet *)
    and awaiting_start     : Span.Position.t option ref list ref = ref []
    (* each span with the number of its part in the order the parts open, so that of two parts with the same extent the enclosing one comes first *)
    and spans              : (int * 'origin Span.t) list ref = ref []
    and opened_parts       : int ref = ref 0
    in
    let write (string : string) : unit =
      begin
        match !pending_line_break with
        | Some indentation -> begin
            Buffer.add_char buffer '\n';
            Buffer.add_string buffer (String.make indentation ' ');
            Int.incr line;
            column := indentation;
            pending_line_break := None
          end
        | None -> ()
      end;
      begin
        match !awaiting_start with
        | []      -> ()
        | waiting -> begin
            let position : Span.Position.t = { line = !line; column = !column }
            in
            List.iter waiting ~f:(fun start -> start := Some position);
            awaiting_start := []
          end
      end;
      Buffer.add_string buffer string;
      column := !column + String.length string
    in
    (* Writes the document, starting at start_column; returns whether it has lines *)
    let rec render
        (start_column : int)
        (document     : t  ) : bool
      =
      match document with
      | Empty -> false
      | String string -> begin
          write string;
          true
        end
      | Horizontal (left, right) -> begin
          let left_has_lines = render start_column left
          in
          let right_has_lines = left_has_lines && render !column right
          in
          if not right_has_lines then raise Unsupported_by_render_undecorated;
          true
        end
      | Vertical (top, bottom) -> begin
          let top_has_lines = render start_column top
          in
          if top_has_lines then pending_line_break := Some start_column;
          let bottom_has_lines = render start_column bottom
          in
          (* a bottom part without lines writes no line break *)
          if top_has_lines && not bottom_has_lines then pending_line_break := None;
          top_has_lines || bottom_has_lines
        end
      | Annotated (subdocument, annotation) -> begin
          match keep annotation with
          | []      -> render start_column subdocument
          | origins -> begin
              let start : Span.Position.t option ref = ref None
              and part  : int = !opened_parts
              in
              Int.incr opened_parts;
              awaiting_start := start :: !awaiting_start;
              let has_lines = render start_column subdocument
              in
              begin
                match !start with
                | Some start -> begin
                    let stop : Span.Position.t = { line = !line; column = !column }
                    in
                    spans := List.rev_append (List.map origins ~f:(fun origin -> (part, { Span.origin; start; stop }))) !spans
                  end
                | None -> ()   (* the part wrote nothing *)
              end;
              has_lines
            end
        end
      | Decorated (_, _) -> raise Unsupported_by_render_undecorated
    in
    let _has_lines : bool = render 0 document
    in
    let compare_spans ((part_1, span_1) : int * 'origin Span.t) ((part_2, span_2) : int * 'origin Span.t) : int =
      match Span.compare_positions span_1 span_2 with
      | 0     -> Int.compare part_1 part_2
      | order -> order
    in
    (Buffer.contents buffer, List.map ~f:snd @@ List.stable_sort (List.rev !spans) ~compare:compare_spans)


  let to_string (document : t) : string =
    try
      fst @@ render_undecorated ~keep:(fun (_ : Annotation.t) -> ([] : unit list)) document
    with Unsupported_by_render_undecorated ->
      to_string_via_lines document


  let to_string_with_spans
      ~(keep     : Annotation.t -> 'origin list)
      (document  : t                           ) : string * 'origin Span.t list
    =
    try
      render_undecorated ~keep document
    with Unsupported_by_render_undecorated ->
      invalid_arg "to_string_with_spans: a decorated document, or a horizontal one with a part without lines"


  let to_html (document : t) : Html.t =
    let rec html_of_annotated_string (s : annotated_string) : Html.t =
      match s with
      | AnnotatedString {string; annotation; undecorated_length = _} -> begin
          if
            not @@ Annotation.has_tooltip annotation
          then
            Html.escape_string string
          else
            Html.span
              ~class_name:"tooltipped"
              begin
                Html.concat [
                    Html.string string;
                    Html.div ~class_name:"tooltip" begin
                        Annotation.to_html annotation
                      end
                  ]
              end
        end
      | Concatenation (s1, s2) -> begin
          Html.concat [
            html_of_annotated_string s1;
            html_of_annotated_string s2
          ]
        end
    in
    let annotated_strings =
      to_annotated_strings document
    in
    let html_lines =
      List.map
        ~f:(fun s -> Html.concat [ html_of_annotated_string s; Html.break ])
        annotated_strings
    in
    Html.concat html_lines


  let empty      = Empty


  let rec horizontal (documents : t list) : t =
    let group d1 d2 =
      match d1, d2 with
      | Empty, _ -> d2
      | _, Empty -> d1
      | _, _     -> Horizontal (d1, d2)
    in
    match documents with
    | []       -> empty
    | [d]      -> d
    | [d1; d2] -> group d1 d2
    | d::ds    -> group d @@ horizontal ds


  let rec vertical (documents : t list) : t =
    let group d1 d2 =
      match d1, d2 with
      | Empty, _ -> d2
      | _, Empty -> d1
      | _, _     -> Vertical (d1, d2)
    in
    match documents with
    | []       -> String ""
    | [d]      -> d
    | [d1; d2] -> group d1 d2
    | d::ds    -> group d @@ vertical ds


  (*
     If given a multiline string, splits it up in lines and arranges them vertically.
  *)
  let string (string : string) : t =
    match String.split_lines string with
    | []    -> String ""
    | [ s ] -> String s
    | lines -> vertical @@ List.map ~f:(fun s -> String s) lines


  let annotate
      (annotation : Annotation.t)
      (document   : t           ) : t
    =
    Annotated (document, annotation)
end

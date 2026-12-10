open Base
open OUnit2


(*
   The spans that rendering reports for annotated parts (Document.to_string_with_spans).
   The tests use documents whose annotations are numbered labels, so that each part's span
   can be checked exactly; PP's own annotations hold origins (see the last tests).
*)
module Labels = struct
  type t = int list

  let empty : t = []

  let is_empty : t -> bool = List.is_empty

  let combine (labels_1 : t) (labels_2 : t) : t = List.append labels_1 labels_2

  let to_html (_ : t) : Html.t = Html.string ""
end

module D = Document.Make(Labels)

module Span = Document.Span


let label (number : int) (document : D.t) : D.t =
  D.annotate [ number ] document

let column (strings : string list) : D.t =
  D.vertical @@ List.map ~f:D.string strings

(* a part without lines *)
let nothing : D.t = label 0 D.empty


let render (document : D.t) : string * int Span.t list =
  D.to_string_with_spans ~keep:Fn.id document


let span (origin : int) ((start_line, start_column) : int * int) ((stop_line, stop_column) : int * int) : int Span.t =
  { origin; start = { line = start_line; column = start_column }; stop = { line = stop_line; column = stop_column } }


let spans_to_string (spans : int Span.t list) : string =
  String.concat ~sep:"; " @@ List.map spans ~f:(Span.to_string Int.to_string)


(*
   The text of a span: from its start to its stop, without the indentation up to the span's start
   column on the lines after its first. All the lines of a part start at the column of its first.
*)
let text_of_span (text : string) (span : 'origin Span.t) : string =
  let lines = Array.of_list @@ String.split text ~on:'\n'
  in
  List.range span.start.line span.stop.line ~stop:`inclusive
  |> List.map ~f:(fun index ->
      let line = lines.(index)
      in
      let from = span.start.column
      and upto = if Int.equal index span.stop.line then span.stop.column else String.length line
      in
      if Int.equal index span.start.line
      then String.sub line ~pos:from ~len:(upto - from)
      else begin
        let indentation = String.sub line ~pos:0 ~len:from
        in
        assert_bool (Printf.sprintf "line %d is indented to column %d" index from) (String.for_all indentation ~f:(Char.equal ' '));
        String.sub line ~pos:from ~len:(upto - from)
      end)
  |> String.concat ~sep:"\n"


let test_spans =
  let test (description : string) (document : D.t) ~(text : string) ~(spans : int Span.t list) : test =
    description >:: fun _ -> begin
        let actual_text, actual_spans = render document
        in
        assert_equal ~printer:Fn.id ~msg:"text" text actual_text;
        assert_equal ~printer:Fn.id ~msg:"text of to_string" (D.to_string document) actual_text;
        assert_equal ~printer:spans_to_string ~cmp:(List.equal (Span.equal Int.equal)) ~msg:"spans" spans actual_spans
      end
  in
  "to_string_with_spans" >::: [
    test "a string"
      (label 1 (D.string "abc"))
      ~text:"abc"
      ~spans:[ span 1 (0, 0) (0, 3) ];

    test "a part in a vertical document"
      (D.vertical [ D.string "a"; label 1 (D.string "bc"); D.string "d" ])
      ~text:"a\nbc\nd"
      ~spans:[ span 1 (1, 0) (1, 2) ];

    test "a right part: its later lines are indented by the width of the left part's last line"
      (D.horizontal [ D.string "ab"; label 1 (column [ "c"; "d" ]) ])
      ~text:"abc\n  d"
      ~spans:[ span 1 (0, 2) (1, 3) ];

    test "a left part with several lines"
      (D.horizontal [ label 1 (column [ "a"; "bcd" ]); label 2 (column [ "e"; "f" ]) ])
      ~text:"a\nbcde\n   f"
      ~spans:[ span 1 (0, 0) (1, 3); span 2 (1, 3) (2, 4) ];

    test "nested origins: the enclosing first"
      (label 1 (D.horizontal [ D.string "f("; label 2 (D.string "x"); D.string ")" ]))
      ~text:"f(x)"
      ~spans:[ span 1 (0, 0) (0, 4); span 2 (0, 2) (0, 3) ];

    test "nested origins with the same start"
      (label 1 (D.horizontal [ label 2 (D.string "ab"); D.string "c" ]))
      ~text:"abc"
      ~spans:[ span 1 (0, 0) (0, 3); span 2 (0, 0) (0, 2) ];

    test "two parts with the same origin next to each other are two spans"
      (D.horizontal [ label 1 (D.string "a"); label 1 (D.string "b") ])
      ~text:"ab"
      ~spans:[ span 1 (0, 0) (0, 1); span 1 (0, 1) (0, 2) ];

    test "an annotation with two origins"
      (D.annotate [ 1; 2 ] (D.string "x"))
      ~text:"x"
      ~spans:[ span 1 (0, 0) (0, 1); span 2 (0, 0) (0, 1) ];

    test "a part without lines has no span"
      (D.vertical [ D.string "a"; label 1 D.empty ])
      ~text:"a"
      ~spans:[];

    test "a part that starts with a part without lines starts on its own line"
      (D.vertical [ D.string "a"; label 1 (D.vertical [ nothing; D.string "b" ]) ])
      ~text:"a\nb"
      ~spans:[ span 1 (1, 0) (1, 1) ];

    test "a part that ends with a part without lines stops after its last string"
      (D.vertical [ label 1 (D.vertical [ D.string "ab"; nothing ]); D.string "c" ])
      ~text:"ab\nc"
      ~spans:[ span 1 (0, 0) (0, 2) ];

    test "an empty string"
      (D.horizontal [ D.string "ab"; label 1 (D.string "") ])
      ~text:"ab"
      ~spans:[ span 1 (0, 2) (0, 2) ];

    test "a part on an indented line of a vertical document inside a horizontal one"
      (D.horizontal [ D.string "- "; D.vertical [ D.string "a"; label 1 (D.horizontal [ D.string "b"; column [ "c"; "d" ] ]) ] ])
      ~text:"- a\n  bc\n   d"
      ~spans:[ span 1 (1, 2) (2, 4) ];
  ]


let test_unsupported =
  let test (description : string) (document : D.t) : test =
    description >:: fun _ -> begin
        match render document with
        | exception Invalid_argument _ -> ()
        | text, _                      -> assert_failure @@ "expected Invalid_argument, got " ^ text
      end
  in
  "to_string_with_spans refuses" >::: [
    test "a decorated document" (D.decorate [ AnsiColor.Decoration.Underlined ] (label 1 (D.string "a")));
    test "a horizontal part without lines" (D.horizontal [ D.string "a"; nothing ]);
  ]


(*
   Random documents: the text is that of to_string and of to_strings, each annotated part that writes
   text has exactly one span, the text of the span is that of the part rendered on its own, and a
   part's span lies inside the spans of the parts around it.
*)
type part = {
  number    : int;
  document  : D.t;
  has_lines : bool;
  enclosing : int list;   (* the numbers of the parts around it *)
}


let random_document (state : Random.State.t) : D.t * part list =
  let parts : part list ref = ref []
  and next  : int ref       = ref 1
  in
  let strings = [| ""; "a"; "bc"; "def"; "g h" |]
  in
  (* a document, and whether it has lines; without_lines allows a document without lines *)
  let rec generate ~(depth : int) ~(enclosing : int list) ~(without_lines : bool) : D.t * bool =
    let choice = Random.State.int state (if depth <= 0 then 2 else 6)
    in
    match choice with
    | 0 when without_lines -> (D.empty, false)
    | 0 | 1 -> (D.string strings.(Random.State.int state (Array.length strings)), true)
    | 2 -> begin
        let count = 2 + Random.State.int state 2
        in
        (D.horizontal @@ List.init count ~f:(fun _ -> fst @@ generate ~depth:(depth - 1) ~enclosing ~without_lines:false), true)
      end
    | 3 | 4 -> begin
        let count = 1 + Random.State.int state 3
        in
        let parts = List.init count ~f:(fun _ -> generate ~depth:(depth - 1) ~enclosing ~without_lines:true)
        in
        let has_lines = List.exists parts ~f:snd
        in
        if has_lines || without_lines
        then (D.vertical @@ List.map ~f:fst parts, has_lines)
        else (D.string "v", true)   (* a vertical document of parts without lines where lines are needed *)
      end
    | _ -> begin
        let number = !next
        in
        Int.incr next;
        let document, has_lines = generate ~depth:(depth - 1) ~enclosing:(number :: enclosing) ~without_lines
        in
        parts := { number; document; has_lines; enclosing } :: !parts;
        (label number document, has_lines)
      end
  in
  let document, _ = generate ~depth:5 ~enclosing:[] ~without_lines:false
  in
  (document, !parts)


let test_random_documents =
  "random documents" >:: fun _ -> begin
      let state = Random.State.make [| 20261210 |]
      in
      for _ = 1 to 2000 do
        let document, parts = random_document state
        in
        let text, spans = render document
        in
        let context = Printf.sprintf "in\n%s\n" text
        in
        assert_equal ~printer:Fn.id ~msg:("to_string " ^ context) (D.to_string document) text;
        assert_equal ~printer:Fn.id ~msg:("to_strings " ^ context) (String.concat ~sep:"\n" @@ D.to_strings document) text;
        let span_of (number : int) : int Span.t option =
          match List.filter spans ~f:(fun (span : int Span.t) -> Int.equal span.origin number) with
          | []       -> None
          | [ span ] -> Some span
          | several  -> assert_failure (Printf.sprintf "%d spans for part %d %s" (List.length several) number context)
        in
        List.iter parts ~f:(fun part ->
            match span_of part.number, part.has_lines with
            | None, false -> ()
            | None, true  -> assert_failure (Printf.sprintf "no span for part %d, which has lines %s" part.number context)
            | Some _, false -> assert_failure (Printf.sprintf "a span for part %d, which has no lines %s" part.number context)
            | Some span, true -> begin
                assert_equal ~printer:Fn.id ~msg:(Printf.sprintf "text of part %d %s" part.number context) (D.to_string part.document) (text_of_span text span);
                List.iter part.enclosing ~f:(fun enclosing ->
                    match span_of enclosing with
                    | Some outer -> assert_bool (Printf.sprintf "part %d inside part %d %s" part.number enclosing context)
                                      (Span.Position.compare outer.start span.start <= 0 && Span.Position.compare span.stop outer.stop <= 0)
                    | None -> assert_failure (Printf.sprintf "no span for part %d around part %d %s" enclosing part.number context))
              end)
      done
    end


(* PP's annotations: the OCaml locations give no spans, the origins do *)
let test_pp_origins =
  "PP.to_string_with_origins" >:: fun _ -> begin
      let origin : SourceOrigin.t = { role = Statement; location = Libsail.Parse_ast.Unknown }
      in
      let document =
        PP.annotate [%here] @@ PP.horizontal [ PP.string "let x := "; PP.annotate_origin origin (PP.annotate [%here] (PP.string "f a")); PP.string " in" ]
      in
      let text, spans = PP.to_string_with_origins document
      in
      assert_equal ~printer:Fn.id (PP.to_string document) text;
      match spans with
      | [ span ] -> begin
          assert_bool "the role" (SourceOrigin.Role.equal span.origin.role Statement);
          assert_equal ~printer:Fn.id "f a" (text_of_span text span)
        end
      | spans -> assert_failure (Printf.sprintf "expected one span, got %d" (List.length spans))
    end


let test_suite =
  "document spans" >::: [
    test_spans;
    test_unsupported;
    test_random_documents;
    test_pp_origins;
  ]

open Base
open OUnit2
open Nanosail


let test_to_string =
  let test (label : string) (document : PP.t) (expected : string) =
    label >:: fun _ -> assert_equal ~printer:Fn.id ~cmp:String.equal expected (PP.to_string document)
  in
  "to_string" >::: [
    test "empty document"
      PP.empty
      "";

    test "multiline string"
      (PP.string "a\nb")
      "a\nb";

    test "right part's lines are indented by the width of the left part's last line"
      (PP.horizontal [ PP.string "ab"; PP.vertical [ PP.string "c"; PP.string "d" ] ])
      "abc\n  d";

    test "left part with several lines"
      (PP.horizontal [
          PP.vertical [ PP.string "a"; PP.string "bcd" ];
          PP.vertical [ PP.string "e"; PP.string "f" ];
        ])
      "a\nbcde\n   f";

    test "nested horizontal documents"
      (PP.horizontal [
          PP.string "f(";
          PP.horizontal [ PP.string "g("; PP.vertical [ PP.string "x,"; PP.string "y" ] ];
          PP.string ")";
        ])
      "f(g(x,\n    y)";

    test "vertical document inside a horizontal one inside a vertical one"
      (PP.vertical [
          PP.string "first";
          PP.horizontal [ PP.string "- "; PP.vertical [ PP.string "a"; PP.string "b" ] ];
          PP.string "last";
        ])
      "first\n- a\n  b\nlast";

    test "annotated empty part of a vertical document adds no line"
      (PP.vertical [ PP.string "a"; PP.annotate [%here] PP.empty ])
      "a";

    test "annotations are not printed"
      (PP.horizontal [ PP.string "a"; PP.annotate [%here] (PP.vertical [ PP.string "b"; PP.string "c" ]) ])
      "ab\n c";

    (* the decoration surrounds each string inside the decorated part, indentation included *)
    begin
      let decorations = [ AnsiColor.Decoration.Underlined ]
      in
      let start = AnsiColor.to_escape_sequence decorations
      and stop  = AnsiColor.to_escape_sequence []
      in
      test "decorated document"
        (PP.horizontal [
            PP.string "xy";
            PP.decorate decorations (PP.horizontal [ PP.string "-"; PP.vertical [ PP.string "a"; PP.string "b" ] ]);
          ])
        (Printf.sprintf "xy%s-%s%sa%s\n  %s %s%sb%s" start stop start stop start stop start stop)
    end;
  ]


(*
   to_string writes the text left to right (render_undecorated), or else lays out its lines
   (to_annotated_strings, as to_strings does): both must give the same text. The shapes below mix
   parts without lines (an annotated empty document) into vertical and horizontal documents.
*)
let test_to_string_agrees_with_lines =
  let nothing : PP.t = PP.annotate [%here] PP.empty
  in
  let test (label : string) (document : PP.t) =
    label >:: fun _ -> begin
        assert_equal ~printer:Fn.id ~cmp:String.equal (String.concat ~sep:"\n" @@ PP.to_strings document) (PP.to_string document)
      end
  and column (strings : string list) : PP.t =
    PP.vertical @@ List.map ~f:PP.string strings
  in
  "to_string agrees with to_strings" >::: [
    test "a part without lines at the top, middle and bottom of a vertical document"
      (PP.vertical [ nothing; PP.string "a"; nothing; PP.string "b"; nothing ]);

    test "a vertical document of only parts without lines"
      (PP.vertical [ nothing; nothing ]);

    test "vertical documents nested as the first part"
      (PP.vertical [ PP.vertical [ PP.vertical [ PP.string "a"; nothing ]; PP.string "b" ]; PP.string "c" ]);

    test "a left part whose last vertical part has no lines"
      (PP.horizontal [ PP.vertical [ PP.string "ab"; nothing ]; column [ "c"; "d" ] ]);

    test "a right part that starts with a part without lines"
      (PP.horizontal [ PP.string "f("; PP.vertical [ nothing; column [ "x,"; "y" ] ]; PP.string ")" ]);

    test "horizontal documents in each part of a vertical one"
      (PP.vertical [
          PP.horizontal [ PP.string "let "; column [ "x ="; "  1" ] ];
          nothing;
          PP.horizontal [ PP.string "in "; column [ "f x"; "g x" ]; PP.string ";" ];
        ]);

    test "an empty string is a line"
      (PP.horizontal [ PP.string "ab"; column [ ""; "c" ] ]);
  ]


(* to_annotated_strings fails on a horizontal document with a part without lines; so does to_string *)
let test_to_string_fails_on_horizontal_part_without_lines =
  let nothing : PP.t = PP.annotate [%here] PP.empty
  in
  let test (label : string) (document : PP.t) =
    label >:: fun _ -> begin
        match PP.to_string document with
        | exception Failure _ -> ()
        | text                -> assert_failure @@ "expected a failure, got " ^ text
      end
  in
  "to_string fails on a horizontal part without lines" >::: [
    test "right part" (PP.horizontal [ PP.string "a"; nothing ]);
    test "left part"  (PP.horizontal [ nothing; PP.string "a" ]);
  ]


let test_repeat =
  let test (string : string) (n : int) (expected : string) =
    Printf.sprintf "repeat %S %d" string n >:: fun _ ->
      assert_equal ~printer:Fn.id ~cmp:String.equal expected (ExtBase.String.repeat string n)
  in
  "repeat" >::: [
    test "x"  0 "";
    test "x"  1 "x";
    test "ab" 3 "ababab";
    test ""   5 "";
  ]


let test_suite =
  "document" >::: [
    test_to_string;
    test_to_string_agrees_with_lines;
    test_to_string_fails_on_horizontal_part_without_lines;
    test_repeat;
  ]

open Base
open OUnit2

module AssertMessages = Sail_katamaran_rewrites.AssertMessages


(*
   Each test runs a function f through Sail's type checker, attach_effects and AssertMessages.rewrite,
   and compares f's body with that of the expected function (see RewriteTesting).
*)

let prelude : string list = [
  {| default Order dec |};
  {| register counter : int |};
  {| val concat_str : (string, string) -> string |};
  {| val dec_str : int -> string |};
  {| val describe : int -> string |};
  {| function describe(x) = "described" |};
  (* writes a register, so Sail considers a call to it effectful *)
  {| val count_and_describe : int -> string |};
  {| function count_and_describe(x) = { counter = x; "counted" } |};
  {| val f : (bool, int, string) -> unit |};
]

let rewrites = [ ("drop_run_time_assert_messages", AssertMessages.rewrite) ]

let test = RewriteTesting.test_rewrite rewrites ~prelude
let test_unchanged = RewriteTesting.test_unchanged rewrites ~prelude

(* An assert of b with the message that replaces the messages computed at run time *)
let dropped : string =
  Printf.sprintf {| function f(b, x, s) = assert(b, "%s") |} AssertMessages.dropped_assert_message


(* The locations of the effectful messages that drop_run_time_assert_messages reports for f's body, as line numbers *)
let reported_lines (source : string) : int list =
  let ast, env = RewriteTesting.type_check (prelude @ [ source ])
  in
  let ast, _ = RewriteTesting.run_rewrites (Libsail.Rewrites.instantiate_rewrites [ ("attach_effects", []) ]) ast env
  in
  let _, locations = AssertMessages.drop_run_time_assert_messages (RewriteTesting.body_of "f" ast)
  in
  List.filter_map locations ~f:(fun location ->
      match Libsail.Reporting.simp_loc location with
      | Some (start, _) -> Some start.pos_lnum
      | None            -> None)


let test_reported (name : string) ~(source : string) ~(expected : int list) : test =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    assert_equal ~printer:(fun lines -> String.concat ~sep:", " (List.map ~f:Int.to_string lines)) expected (reported_lines source)


let test_suite =
  "assert messages" >::: [
    "replaced" >::: [
      test "concatenation"
        ~source:{| function f(b, x, s) = assert(b, concat_str("at ", dec_str(x))) |}
        ~expected:dropped;

      test "variable"
        ~source:{| function f(b, x, s) = assert(b, s) |}
        ~expected:dropped;

      test "call to a pure function"
        ~source:{| function f(b, x, s) = assert(b, describe(x)) |}
        ~expected:dropped;

      test "call to an effectful function"
        ~source:{| function f(b, x, s) = assert(b, count_and_describe(x)) |}
        ~expected:dropped;

      test "each assert in the body"
        ~source:{| function f(b, x, s) = { assert(b, s); assert(b, "kept"); assert(b, dec_str(x)) } |}
        ~expected:(Printf.sprintf {| function f(b, x, s) = { assert(b, "%s"); assert(b, "kept"); assert(b, "%s") } |}
                     AssertMessages.dropped_assert_message AssertMessages.dropped_assert_message);
    ];

    "left as they are" >::: [
      test_unchanged "literal"
        ~source:{| function f(b, x, s) = assert(b, "a literal") |};
    ];

    "reported as effectful" >::: [
      test_reported "pure message"
        ~source:{| function f(b, x, s) = assert(b, describe(x)) |}
        ~expected:[];

      test_reported "effectful message"
        ~source:{|
          function f(b, x, s) =
            assert(b, count_and_describe(x)) |}
        ~expected:[ 3 ];

      test_reported "only the effectful ones, in order"
        ~source:{|
          function f(b, x, s) = {
            assert(b, count_and_describe(x));
            assert(b, describe(x));
            assert(b, count_and_describe(x))
          } |}
        ~expected:[ 3; 5 ];
    ];
  ]

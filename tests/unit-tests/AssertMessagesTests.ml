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
  (* top-level values, whose value the message can be *)
  {| let unaligned : string = "unaligned access" |};
  {| let prefix : string = "at " |};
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

    (* a message known at compile time becomes its value *)
    "made literals" >::: [
      test "top-level value"
        ~source:  {| function f(b, x, s) = assert(b, unaligned) |}
        ~expected:{| function f(b, x, s) = assert(b, "unaligned access") |};

      test "concatenation of a literal and a top-level value"
        ~source:  {| function f(b, x, s) = assert(b, concat_str("misaligned: ", unaligned)) |}
        ~expected:{| function f(b, x, s) = assert(b, "misaligned: unaligned access") |};

      test "nested concatenation of top-level values"
        ~source:  {| function f(b, x, s) = assert(b, concat_str(prefix, concat_str(unaligned, "!"))) |}
        ~expected:{| function f(b, x, s) = assert(b, "at unaligned access!") |};
    ];

    (* the name of a top-level value that a local variable or parameter hides is the local *)
    "hidden top-level values" >::: [
      test "a local variable of the same name"
        ~source:  {| function f(b, x, s) = { let unaligned : string = s; assert(b, unaligned) } |}
        ~expected:(Printf.sprintf {| function f(b, x, s) = { let unaligned : string = s; assert(b, "%s") } |} AssertMessages.dropped_assert_message);

      test "a parameter of the same name"
        ~source:  {| function f(b, x, unaligned) = assert(b, unaligned) |}
        ~expected:(Printf.sprintf {| function f(b, x, unaligned) = assert(b, "%s") |} AssertMessages.dropped_assert_message);

      test "a concatenation with a hidden one"
        ~source:  {| function f(b, x, prefix) = assert(b, concat_str(prefix, unaligned)) |}
        ~expected:(Printf.sprintf {| function f(b, x, prefix) = assert(b, "%s") |} AssertMessages.dropped_assert_message);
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

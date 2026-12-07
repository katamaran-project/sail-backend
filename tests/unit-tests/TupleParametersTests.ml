open Base
open OUnit2

module U               = Libsail.Ast_util
module TupleParameters = Sail_katamaran_rewrites.TupleParameters


(*
   Each test runs a function f through Sail's type checker and TupleParameters.rewrite, and compares
   f's parameters and body, as Sail prints them, with the expected ones (the fresh names args#N cannot
   be written in Sail source). A function whose single parameter is bound to the tuple of its arguments
   is what Sail's merge_function_clauses makes of a scattered function.
*)

let prelude : string list = [
  {| default Order dec |};
  {| val internal_pick : forall ('a : Type). list('a) -> 'a |};
  {| enum letter = { A, B } |};
]

let test
    (name        : string)
    ~(signature  : string)
    ~(source     : string)
    ~(parameters : string)
    ~(body       : string) : test
  =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    let ast, env = RewriteTesting.type_check (prelude @ [ signature; source ])
    in
    let ast, _ = RewriteTesting.run_rewrites [ ("split_tuple_parameters", TupleParameters.rewrite) ] ast env
    in
    assert_equal ~printer:Fn.id ~msg:"parameters" parameters (RewriteTesting.one_line @@ U.string_of_pat (RewriteTesting.parameters_of "f" ast));
    assert_equal ~printer:Fn.id ~msg:"body" body (RewriteTesting.to_string (RewriteTesting.body_of "f" ast))


let test_suite =
  "tuple parameters" >::: [
    "split" >::: [
      test "two parameters"
        ~signature: {| val f : (letter, int) -> int |}
        ~source:    {| function f args = match args { (A, x) => x, (B, x) => x } |}
        ~parameters:"(args#1, args#2)"
        ~body:      "let args = (args#1, args#2) in match args { (A, x) => x, (B, x) => x }";

      test "three parameters"
        ~signature: {| val f : (letter, int, bool) -> int |}
        ~source:    {| function f args = match args { (_, x, _) => x } |}
        ~parameters:"(args#1, args#2, args#3)"
        ~body:      "let args = (args#1, args#2, args#3) in match args { (_, x, _) => x }";

      test "annotated parameter"
        ~signature: {| val f : (letter, int) -> int |}
        ~source:    {| function f (args : (letter, int)) = match args { (_, x) => x } |}
        ~parameters:"(args#1, args#2)"
        ~body:      "let args : (letter, int) = (args#1, args#2) in match args { (_, x) => x }";

      test "wildcard"
        ~signature: {| val f : (letter, int) -> int |}
        ~source:    {| function f _ = 0 |}
        ~parameters:"(_, _)"
        ~body:      "0";
    ];

    "left as they are" >::: [
      test "parameters already separate"
        ~signature: {| val f : (letter, int) -> int |}
        ~source:    {| function f(l, x) = x |}
        ~parameters:"(l, x)"
        ~body:      "x";

      test "a single parameter that is a tuple"
        ~signature: {| val f : ((letter, int)) -> int |}
        ~source:    {| function f args = match args { (_, x) => x } |}
        ~parameters:"args"
        ~body:      "match args { (_, x) => x }";

      test "a single parameter"
        ~signature: {| val f : int -> int |}
        ~source:    {| function f x = x |}
        ~parameters:"x"
        ~body:      "x";
    ];
  ]

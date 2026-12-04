open Base
open OUnit2

module ForeignCalls        = Nanosail.Ast.ForeignCalls
module CompileTimeIntegers = Nanosail.Ast.CompileTimeIntegers
module Extern              = Nanosail.Ast.Extern
module Ast                 = Nanosail.Ast
module Expression          = Nanosail.Ast.Expression
module Statement           = Nanosail.Ast.Statement
module Identifier          = Nanosail.Ast.Identifier


(*
   Ast.ForeignCalls: the externs that function bodies call as foreign functions. The program declares

     val gcd_int = pure {_: "gcd_int"} : (int, int) -> int          always a foreign call
     val access  = pure {_: "vector_access"} : (bitvector(4), int) -> bitvector(1)
                                                                    a slice if the index is known

   and the function bodies use

     v : bits(4)        a bitvector
     n : int            an integer not known at compile time
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

let v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
let n : Expression.t = Variable (id "n", Int None)

let call (name : string) (arguments : Expression.t list) : Statement.t = Call (id name, arguments)

let let_in (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
  Let { binder = id binder; binding_statement_type = Int None; binding_statement; body_statement }

let gcd_int = ExternTests.Val ({| val gcd_int = pure {_: "gcd_int"} : (int, int) -> int |}, "gcd_int", [ Int None; Int None ], Int None)
let access  = ExternTests.Val ({| val access = pure {_: "vector_access"} : (bitvector(4), int) -> bitvector(1) |}, "access", [ Bitvector (Constant (Z.of_int 4)); Int None ], Bitvector (Constant Z.one))

(* function name() = body *)
let mk_function ?(monomorphs : Ast.Definition.Function.t list = []) (name : string) (body : Statement.t) : Ast.Definition.Function.t =
  {
    function_name    = id name;
    function_type    = { parameters = []; return_type = Unit };
    function_body    = body;
    polymorphic      = not (List.is_empty monomorphs);
    monomorphs;
    type_constraints = [];
  }


let test_of_function_definitions =
  let test (description : string) (bodies : Ast.Definition.Function.t list) (expected : string list) =
    description >:: fun _ -> begin
        (* built inside the test: type-checking the declarations needs the test runner's SMT handler *)
        let program = ExternTests.program [ gcd_int; access ]
        in
        let externs = ForeignCalls.of_function_definitions
            ~externs:(Extern.table_of_program program)
            ~top_level_integers:(CompileTimeIntegers.top_level_of_program program)
            ~top_level_strings:Identifier.Map.empty
            bodies
        in
        assert_equal ~printer:Fn.id (String.concat ~sep:", " expected) (ExternTests.names externs)
      end
  in
  "of_function_definitions" >::: [
    test "gcd_int(n, 2) is a foreign call" [ mk_function "f" (call "gcd_int" [ n; int 2 ]) ] [ "gcd_int" ];

    test "access(v, 2) is a slice, no foreign call" [ mk_function "f" (call "access" [ v; int 2 ]) ] [];

    test "let i = 2 in access(v, i) is a slice: i is known where access is called"
      [ mk_function "f" (let_in "i" (Expression (int 2)) (call "access" [ v; Variable (id "i", Int None) ])) ] [];

    test "access(v, n) is a foreign call: n is not known" [ mk_function "f" (call "access" [ v; n ]) ] [ "access" ];

    test "access(v, i) after let i = 2 in another function is a foreign call: i is not in scope"
      [
        mk_function "f" (let_in "i" (Expression (int 2)) (call "g" []));
        mk_function "h" (call "access" [ v; Variable (id "i", Int None) ]);
      ]
      [ "access" ];

    test "a call to a function that is no extern is no foreign call" [ mk_function "f" (call "g" [ n ]) ] [];

    test "the externs come in the order of their declarations, not of their calls"
      [ mk_function "f" (Seq (call "access" [ v; n ], call "gcd_int" [ n; n ])) ] [ "gcd_int"; "access" ];

    test "a function with monomorphs has their bodies, not its own"
      [ mk_function "f" (call "gcd_int" [ n; n ]) ~monomorphs:[ mk_function "f_4" (call "access" [ v; n ]) ] ] [ "access" ];

    test "an extern called in one branch of a match is used"
      [ mk_function "f" (Match (MatchBool { condition = id "c"; when_true = call "g" []; when_false = call "gcd_int" [ n; n ] })) ] [ "gcd_int" ];
  ]


let test_suite =
  "ForeignCalls" >::: [
    test_of_function_definitions;
  ]

open Base
open OUnit2
open Nanosail
include Shared


let evar (id : string) : Ast.Expression.t = Variable (mkid id, Int None)
let eval (n  : int   ) : Ast.Expression.t = Value (Ast.Value.mk_int n)

let call (function_name : string) (arguments : Ast.Expression.t list) : Ast.Statement.t =
  Call (mkid function_name, arguments)


let test_equal_calls =
  let test _ =
    assert_bool "f(1, x) should equal f(1, x)" @@
      Ast.Statement.equal (call "f" [eval 1; evar "x"]) (call "f" [eval 1; evar "x"])
  in
  "f(1, x) = f(1, x)" >:: test


let test_calls_to_different_functions =
  let test _ =
    assert_bool "f(1) should not equal g(1)" @@
      not @@ Ast.Statement.equal (call "f" [eval 1]) (call "g" [eval 1])
  in
  "f(1) <> g(1)" >:: test


let test_calls_with_different_arguments =
  let test _ =
    assert_bool "f(1) should not equal f(2)" @@
      not @@ Ast.Statement.equal (call "f" [eval 1]) (call "f" [eval 2])
  in
  "f(1) <> f(2)" >:: test


let test_calls_with_different_numbers_of_arguments =
  let test _ =
    assert_bool "f(1) should not equal f(1, 2)" @@
      not @@ Ast.Statement.equal (call "f" [eval 1]) (call "f" [eval 1; eval 2])
  in
  "f(1) <> f(1, 2)" >:: test


let test_call_and_other_statement =
  let test _ =
    assert_bool "f(1) should not equal the expression 1" @@
      not @@ Ast.Statement.equal (call "f" [eval 1]) (Expression (eval 1))
  in
  "f(1) <> 1" >:: test


let test_suite =
  "statement equality" >::: [
    test_equal_calls;
    test_calls_to_different_functions;
    test_calls_with_different_arguments;
    test_calls_with_different_numbers_of_arguments;
    test_call_and_other_statement;
  ]

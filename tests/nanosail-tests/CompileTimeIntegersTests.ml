open Base
open OUnit2

module CompileTimeIntegers = Nanosail.Ast.CompileTimeIntegers
module Ast                 = Nanosail.Ast
module Expression          = Nanosail.Ast.Expression
module Statement           = Nanosail.Ast.Statement
module Identifier          = Nanosail.Ast.Identifier


(*
   Ast.CompileTimeIntegers: the value of an integer expression or statement, if it is known at compile
   time. The top-level values in these tests are

     let width = 32
     let name  = "core"
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

(* the local variable or top-level value x, of type int *)
let variable (name : string) : Expression.t = Variable (id name, Int None)

let plus  (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Plus , left, right)
let minus (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Minus, left, right)
let times (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Times, left, right)

(* let x = 4, as one scope binding; let x = f(), whose value is unknown, as x bound to None *)
let known   (name : string) (value : int) : Identifier.t * Z.t option = (id name, Some (Z.of_int value))
let unknown (name : string)               : Identifier.t * Z.t option = (id name, None)

let scope (bindings : (Identifier.t * Z.t option) list) : CompileTimeIntegers.scope =
  Identifier.Map.of_alist_exn bindings

(*
   The top-level values of the program let width = 32; let name = "core". The Sail definition paired
   with each is a dummy, which CompileTimeIntegers ignores. Built inside a test: type-checking the dummy
   needs the test runner's SMT handler.
*)
let top_level () : CompileTimeIntegers.top_level =
  let dummy =
    let ast, _ = EarlyReturnsTests.type_check [ {| val dummy : unit -> unit |} ]
    in
    List.last_exn ast.defs
  in
  let definitions : Ast.Definition.t list = [
    ValueDefinition { identifier = id "width"; value = Int (Z.of_int 32) };
    ValueDefinition { identifier = id "name" ; value = String "core" };
  ]
  in
  CompileTimeIntegers.top_level_of_program { Ast.Program.empty with definitions = List.map definitions ~f:(fun definition -> (dummy, definition)) }

let to_string (value : Z.t option) : string =
  Option.value_map value ~default:"unknown" ~f:Z.to_string

let expected (value : int) : Z.t option = Some (Z.of_int value)


let test_of_expression =
  let test (description : string) ?(bindings : (Identifier.t * Z.t option) list = []) (expression : Expression.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_expression ~scope:(scope bindings) ~top_level:(top_level ()) expression)
      end
  in
  "of_expression" >::: [
    test "a literal" (int 4) (expected 4);

    test "(2 + 3) * 4 - 1" (minus (times (plus (int 2) (int 3)) (int 4)) (int 1)) (expected 19);

    test "-(4)" (UnaryOperation (Neg, int 4)) (expected (-4));

    test "a local variable bound to 8" ~bindings:[ known "n" 8 ] (plus (variable "n") (int 1)) (expected 9);

    test "an unknown local in the left operand: unknown" ~bindings:[ unknown "n" ] (plus (variable "n") (int 1)) None;

    test "an unknown local in the right operand: unknown" ~bindings:[ unknown "n" ] (plus (int 1) (variable "n")) None;

    test "a variable that is no local falls back on the top-level value width" (variable "width") (expected 32);

    test "a top-level value" (TopLevelValue (id "width", Int None)) (expected 32);

    test "a local width bound to 8 hides the top-level width" ~bindings:[ known "width" 8 ] (variable "width") (expected 8);

    test "a local width of unknown value hides the top-level width too" ~bindings:[ unknown "width" ] (variable "width") None;

    test "a top-level value that is no integer is unknown" (variable "name") None;

    test "a variable neither local nor top-level is unknown" (variable "m") None;

    test "a comparison is not evaluated" (BinaryOperation (EqualTo, int 1, int 1)) None;
  ]


let test_of_statement =
  let test (description : string) ?(bindings : (Identifier.t * Z.t option) list = []) (statement : Statement.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_statement ~scope:(scope bindings) ~top_level:(top_level ()) statement)
      end
  in
  let let_in (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
    Let { binder = id binder; binding_statement_type = Int None; binding_statement; body_statement }
  in
  "of_statement" >::: [
    test "an expression" (Expression (int 4)) (expected 4);

    test "through a location and a cast" (Located (Shared.dummy_location, Cast (Expression (int 4), Int None))) (expected 4);

    test "make_the_value(4) is 4" (Call (id "make_the_value", [ int 4 ])) (expected 4);

    test "size_itself_int(4) is 4" (Call (id "size_itself_int", [ int 4 ])) (expected 4);

    test "another call is unknown" (Call (id "f", [ int 4 ])) None;

    test "let x = 4 in make_the_value(x + 4) is 8"
      (let_in "x" (Expression (int 4)) (Call (id "make_the_value", [ plus (variable "x") (int 4) ]))) (expected 8);

    test "let x = x + 1 in x sees the outer x in its bound value"
      ~bindings:[ known "x" 1 ]
      (let_in "x" (Expression (plus (variable "x") (int 1))) (Expression (variable "x"))) (expected 2);

    test "let width = f() in width hides the top-level width"
      (let_in "width" (Call (id "f", [])) (Expression (variable "width"))) None;
  ]


let let_in ?(typ : Ast.Type.t = Int None) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
  Let { binder = id binder; binding_statement_type = typ; binding_statement; body_statement }

let call (name : string) (arguments : Expression.t list) : Statement.t = Call (id name, arguments)

(* x = value, the assignment to a mutable variable *)
let assign (name : string) (value : int) : Statement.t = AssignVariable { variable_identifier = id name; assigned_value = Expression (int value) }


let test_of_let_binder =
  let test (description : string) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) (value : Z.t option) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:(Option.equal Z.equal) value
          (CompileTimeIntegers.of_let_binder ~scope:(scope []) ~top_level:(top_level ()) ~binder:(id binder) ~binding_statement ~body_statement)
      end
  in
  "of_let_binder" >::: [
    test "let x = 4 in f(x) binds x to 4" "x" (Expression (int 4)) (call "f" [ variable "x" ]) (expected 4);

    test "let x = 4 in { x = 5; f(x) } binds x to nothing known: the body assigns to it"
      "x" (Expression (int 4)) (Seq (assign "x" 5, call "f" [ variable "x" ])) None;

    test "let x = 4 in { y = 5; f(x) } binds x to 4: the body assigns to another variable"
      "x" (Expression (int 4)) (Seq (assign "y" 5, call "f" [ variable "x" ])) (expected 4);
  ]


let test_calls_of_body =
  (* a call as f(n = 8, a = ?): the name, and the scope, in order of the names *)
  let call_to_string (call : CompileTimeIntegers.call) : string =
    let bindings =
      List.map (Identifier.Map.to_alist call.scope) ~f:(fun (name, value) -> Printf.sprintf "%s = %s" (Identifier.to_string name) (Option.value_map value ~default:"?" ~f:Z.to_string))
    in
    Printf.sprintf "%s(%s)" (Identifier.to_string call.identifier) (String.concat ~sep:", " bindings)
  in
  let test (description : string) (body : Statement.t) (expected : string list) =
    description >:: fun _ -> begin
        assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) expected
          (List.map ~f:call_to_string @@ CompileTimeIntegers.calls_of_body body ~top_level:(top_level ()))
      end
  in
  let bool (name : string) : Expression.t = Variable (id name, Bool)
  in
  "calls_of_body" >::: [
    test "let n = 8 in f(n): f sees n = 8" (let_in "n" (Expression (int 8)) (call "f" [ variable "n" ])) [ "f(n = 8)" ];

    test "let n = g() in f(n): g sees nothing, f sees n unknown"
      (let_in "n" (call "g" []) (call "f" [ variable "n" ])) [ "g()"; "f(n = ?)" ];

    test "let n = 8 in let n = n + 1 in f(n): f sees the inner n = 9"
      (let_in "n" (Expression (int 8)) (let_in "n" (Expression (plus (variable "n") (int 1))) (call "f" [ variable "n" ]))) [ "f(n = 9)" ];

    test "let n = 8 in { n = 9; f(n) }: n is mutable, so unknown"
      (let_in "n" (Expression (int 8)) (Seq (assign "n" 9, call "f" [ variable "n" ]))) [ "f(n = ?)" ];

    test "let a = 1 in match p { (a, b) => f(a) }: the pattern variables are unknown"
      (let_in "a" (Expression (int 1))
         (Match (MatchProduct { matched = id "p"; type_fst = Int None; type_snd = Int None; id_fst = id "a"; id_snd = id "b"; body = call "f" [ variable "a" ] })))
      [ "f(a = ?, b = ?)" ];

    test "let c = g() in match c { true => f(), false => h() }: the let only names the scrutinee, so c is not in scope"
      (let_in ~typ:Bool "c" (call "g" [])
         (Match (MatchBool { condition = id "c"; when_true = call "f" []; when_false = call "h" [] })))
      [ "g()"; "f()"; "h()" ];

    test "let c = g() in match c { true => f(c), false => h() }: the cases use c, so the let stays"
      (let_in ~typ:Bool "c" (call "g" [])
         (Match (MatchBool { condition = id "c"; when_true = call "f" [ bool "c" ]; when_false = call "h" [] })))
      [ "g()"; "f(c = ?)"; "h(c = ?)" ];

    test "a record destructuring makes its variables unknown"
      (let_in "x" (Expression (int 1))
         (DestructureRecord { record_type_identifier = id "r"; field_identifiers = [ id "field" ]; binders = [ id "x" ]; destructured_record = call "g" []; body = call "f" [] }))
      [ "g(x = 1)"; "f(x = ?)" ];
  ]


let test_suite =
  "CompileTimeIntegers" >::: [
    test_of_expression;
    test_of_statement;
    test_of_let_binder;
    test_calls_of_body;
  ]

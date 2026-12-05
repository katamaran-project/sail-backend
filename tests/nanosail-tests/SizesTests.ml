open Base
open OUnit2

module Sizes      = Nanosail.NanosailToMicrosail.Sizes
module Ast        = Nanosail.Ast
module Identifier = Nanosail.Ast.Identifier
module Numeric    = Nanosail.Ast.Numeric


(*
   Nanosail.NanosailToMicrosail.Sizes: what a size (a bitvector width, a vector length, ...) becomes before it is printed. inline
   replaces numeric type abbreviations (type xlen : Int = 32) by their definitions; check decides which
   sizes Rocq cannot express inside a function definition. The pure printer Microsail.Rocq.Numeric.Expression.to_pp prints the result.
*)

let id = Identifier.mk

let kid (name : string) : Identifier.t = id ("kid__" ^ name)

let var (name : string) : Numeric.Expression.t = Var (kid name)

let abbreviation (name : string) : Numeric.Expression.t = Id (id name)

let constant (value : int) : Numeric.Expression.t = Constant (Z.of_int value)

let times (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Numeric.Expression.t = BinaryOperation (Mul, left, right)
let plus  (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Numeric.Expression.t = BinaryOperation (Add, left, right)
let over  (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Numeric.Expression.t = BinaryOperation (Div, left, right)

let unquantified : Ast.TypeQuantifier.t = TypeQuantifier []

(* type name : Int = definition, as a definition of a program *)
let numeric_abbreviation ?(quantifier : Ast.TypeQuantifier.t = unquantified) (name : string) (definition : Numeric.Expression.t) : Ast.Definition.t =
  TypeDefinition (Abbreviation { identifier = id name; abbreviation = NumericExpression (quantifier, definition) })

(*
   A program with the definitions; the Sail definition paired with each is a dummy, which Sizes ignores.
   Built inside a test: type-checking the dummy needs the test runner's SMT handler.
*)
let program (definitions : Ast.Definition.t list) : Ast.Program.t =
  let dummy =
    let ast, _ = EarlyReturnsTests.type_check [ {| val dummy : unit -> unit |} ]
    in
    List.last_exn ast.defs
  in
  { Ast.Program.empty with definitions = List.map definitions ~f:(fun definition -> (dummy, definition)) }

(* type xlen : Int = 32, type xlen_bytes : Int = xlen / 8, type wide('n) : Int = 2 * 'n *)
let definitions : Ast.Definition.t list = [
  numeric_abbreviation "xlen" (constant 32);
  numeric_abbreviation "xlen_bytes" (over (abbreviation "xlen") (constant 8));
  numeric_abbreviation "wide" (times (constant 2) (var "n")) ~quantifier:(TypeQuantifier [ (kid "n", Int) ]);
  numeric_abbreviation "twice" (constant 1);
  numeric_abbreviation "twice" (constant 2);
]

let inline_result_to_string (result : (Numeric.Expression.t, Sizes.inline_error) Result.t) : string =
  match result with
  | Ok numeric_expression       -> Numeric.Expression.to_string numeric_expression
  | Error (Quantified name)     -> "quantified " ^ Identifier.to_string name
  | Error (Ambiguous name)      -> "ambiguous " ^ Identifier.to_string name


let test_inline =
  let test (description : string) (input : Numeric.Expression.t) (expected : (Numeric.Expression.t, Sizes.inline_error) Result.t) =
    description >:: fun _ -> begin
        let abbreviations = Sizes.abbreviations_of_program (program definitions)
        in
        assert_equal
          ~printer:inline_result_to_string
          ~cmp:(Result.equal Numeric.Expression.equal Sizes.equal_inline_error)
          expected
          (Sizes.inline abbreviations input)
      end
  in
  "inline" >::: [
    test "xlen * 2 becomes 32 * 2"
      (times (abbreviation "xlen") (constant 2)) (Ok (times (constant 32) (constant 2)));

    test "a size variable of the same name as an abbreviation is not inlined"
      (Var (id "xlen")) (Ok (Var (id "xlen")));

    test "an identifier that is no abbreviation is kept"
      (plus (abbreviation "other") (var "n")) (Ok (plus (abbreviation "other") (var "n")));

    test "an abbreviation defined by another is inlined one level only"
      (abbreviation "xlen_bytes") (Ok (over (abbreviation "xlen") (constant 8)));

    test "an abbreviation with a type quantifier is an error"
      (abbreviation "wide") (Error (Quantified (id "wide")));

    test "two abbreviations of the same name are an error"
      (abbreviation "twice") (Error (Ambiguous (id "twice")));

    test "the first identifier in order that cannot be inlined is the error"
      (plus (abbreviation "wide") (abbreviation "twice")) (Error (Ambiguous (id "twice")));
  ]


let test_check =
  let test (description : string) ~(bound : string list option) (input : Numeric.Expression.t) (expected : (unit, Sizes.problem) Result.t) =
    description >:: fun _ -> begin
        let bound = Option.map bound ~f:(fun names -> Identifier.Set.of_list (List.map names ~f:kid))
        in
        assert_equal
          ~printer:(function Ok () -> "ok" | Error (Unbound name) -> "unbound " ^ Identifier.to_string name | Error DividesVariable -> "divides a variable")
          ~cmp:(Result.equal (fun () () -> true) Sizes.equal_problem)
          expected
          (Sizes.check ~bound input)
      end
  in
  "check" >::: [
    test "a bound size variable is fine"
      ~bound:(Some [ "n" ]) (times (constant 8) (var "n")) (Ok ());

    test "an unbound size variable is a problem"
      ~bound:(Some [ "n" ]) (plus (var "n") (var "m")) (Error (Unbound (kid "m")));

    test "a division of a size variable is a problem"
      ~bound:(Some [ "p" ]) (times (constant 8) (over (var "p") (constant 8))) (Error DividesVariable);

    test "an unbound variable is reported before a division"
      ~bound:(Some []) (over (var "p") (constant 8)) (Error (Unbound (kid "p")));

    test "a division of constants is fine"
      ~bound:(Some []) (over (constant 64) (constant 8)) (Ok ());

    test "outside a function definition every size is fine"
      ~bound:None (over (var "p") (var "q")) (Ok ());
  ]


let test_to_pp =
  let test (input : Numeric.Expression.t) ~(level : int) (expected : string) =
    expected >:: fun _ -> begin
        assert_equal ~printer:Fn.id expected (PP.to_string @@ Microsail.Rocq.Numeric.Expression.to_pp ~level @@ Nanosail.NanosailToMicrosail.Vocabulary.numeric_expression input)
      end
  in
  "to_pp" >::: [
    test (times (constant 8) (over (var "p") (constant 8))) ~level:0 "8 * (kid__p / 8)";
    test (times (constant 8) (var "n")) ~level:4 "(8 * kid__n)";
    test (var "n") ~level:4 "kid__n";
  ]


let test_suite =
  "Sizes" >::: [
    test_inline;
    test_check;
    test_to_pp;
  ]

open Base
open OUnit2

module BuiltinCalls        = Nanosail.Ast.BuiltinCalls
module CompileTimeIntegers = Nanosail.Ast.CompileTimeIntegers
module Expression          = Nanosail.Ast.Expression
module Identifier          = Nanosail.Ast.Identifier
module Type                = Nanosail.Ast.Type


(*
   Ast.BuiltinCalls: what sail_zeros, sail_ones, sail_zero_extend, sail_sign_extend and truncate become.
   In these tests,

     v : bits(4)        a bitvector of constant width
     w : bits('n)       a bitvector whose width is a size variable
     n : int            an integer not known at compile time

   and an integer literal is known. Whether a builtin is an extern is given per test.
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

let v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
let w : Expression.t = Variable (id "w", Bitvector (Var (id "kid__n")))
let n : Expression.t = Variable (id "n", Int None)

(* only literals are known: n is a local variable of unknown value *)
let known_integer (expression : Expression.t) : Z.t option =
  CompileTimeIntegers.of_expression ~scope:(Identifier.Map.of_alist_exn [ (id "n", None) ]) ~top_level:Identifier.Map.empty expression

let externs (names : string list) (identifier : Identifier.t) : bool =
  List.mem names (Identifier.to_string identifier) ~equal:String.equal

let to_string (result : (BuiltinCalls.t, string) Result.t) : string =
  match result with
  | Ok builtin_call -> BuiltinCalls.to_string builtin_call
  | Error message   -> "Error: " ^ message

let equal (result : (BuiltinCalls.t, string) Result.t) (result' : (BuiltinCalls.t, string) Result.t) : bool =
  Result.equal BuiltinCalls.equal String.equal result result'

let test
    (description : string                                                                                                               )
    ?(extern     : string list = []                                                                                                     )
    (classify    : known_integer:(Expression.t -> Z.t option) -> is_extern:(Identifier.t -> bool) -> Expression.t list -> (BuiltinCalls.t, string) Result.t)
    (arguments   : Expression.t list                                                                                                    )
    (expected    : (BuiltinCalls.t, string) Result.t                                                                                    ) =
  description >:: fun _ -> begin
      assert_equal ~printer:to_string ~cmp:equal expected (classify ~known_integer ~is_extern:(externs extern) arguments)
    end


let test_zeros =
  "zeros" >::: [
    test "sail_zeros(8) is 8 zeros" BuiltinCalls.zeros [ int 8 ] (Ok (Zeros (Z.of_int 8)));

    test "sail_zeros(n) is a foreign call if sail_zeros is an extern"
      ~extern:[ "sail_zeros" ] BuiltinCalls.zeros [ n ] (Ok (ForeignCall (id "sail_zeros", [ n ])));

    test "sail_zeros(n) is unsupported if sail_zeros is no extern"
      BuiltinCalls.zeros [ n ] (Ok (Unsupported { message = "sail_zeros with a width not known at compile time" }));

    test "sail_zeros() is an error"
      BuiltinCalls.zeros [] (Error "expected sail_zeros to receive exactly one argument; instead got 0");
  ]


let test_ones =
  "ones" >::: [
    test "sail_ones(8) is 8 ones" BuiltinCalls.ones [ int 8 ] (Ok (Ones (Z.of_int 8)));

    test "sail_ones(n) is a call to the Sail function sail_ones"
      BuiltinCalls.ones [ n ] (Ok (Call (id "sail_ones", [ n ])));

    test "sail_ones(n) is a foreign call if the model declares sail_ones as an extern"
      ~extern:[ "sail_ones" ] BuiltinCalls.ones [ n ] (Ok (ForeignCall (id "sail_ones", [ n ])));

    test "sail_ones(8, 8) is an error"
      BuiltinCalls.ones [ int 8; int 8 ] (Error "expected sail_ones to receive exactly one argument; instead got 2");
  ]


let test_extend =
  let zero_extend = BuiltinCalls.extend ~signed:false
  and sign_extend = BuiltinCalls.extend ~signed:true
  in
  "extend" >::: [
    test "sail_zero_extend(v, 8) is uop.zext to 8"
      zero_extend [ v; int 8 ] (Ok (Extend { signed = false; width = Z.of_int 8; bitvector = v }));

    test "sail_sign_extend(v, 8) is uop.sext to 8"
      sign_extend [ v; int 8 ] (Ok (Extend { signed = true; width = Z.of_int 8; bitvector = v }));

    test "sail_zero_extend(w, 8) with w : bits('n) is a foreign call if it is an extern"
      ~extern:[ "sail_zero_extend" ] zero_extend [ w; int 8 ] (Ok (ForeignCall (id "sail_zero_extend", [ w; int 8 ])));

    test "sail_zero_extend(w, 8) with w : bits('n) is uop.zext if it is no extern"
      zero_extend [ w; int 8 ] (Ok (Extend { signed = false; width = Z.of_int 8; bitvector = w }));

    test "sail_sign_extend(v, n) is a foreign call if it is an extern"
      ~extern:[ "sail_sign_extend" ] sign_extend [ v; n ] (Ok (ForeignCall (id "sail_sign_extend", [ v; n ])));

    test "sail_sign_extend(v, n) is the extension with a hole as its width if it is no extern"
      sign_extend [ v; n ]
      (Ok (ExtendToUnknownWidth {
           signed    = true;
           bitvector = v;
           message   = "only calls to sail_sign_extend supported where second argument's value is known at compile time; was given "
                       ^ Nanosail.FExpr.to_string (Expression.to_fexpr n) ^ " instead";
         }));

    test "sail_zero_extend(v) is an error"
      zero_extend [ v ] (Error "wrong number of parameters for sail_zero_extend; should never occur");
  ]


let test_truncate =
  "truncate" >::: [
    test "truncate(v, 2) is uop.truncate 2"
      BuiltinCalls.truncate [ v; int 2 ] (Ok (Truncate { width = Z.of_int 2; bitvector = v }));

    test "truncate(w, 2) with w : bits('n) is a call, foreign if truncate is an extern"
      ~extern:[ "truncate" ] BuiltinCalls.truncate [ w; int 2 ] (Ok (ForeignCall (id "truncate", [ w; int 2 ])));

    test "truncate(v, n) is a call to truncate if it is no extern"
      BuiltinCalls.truncate [ v; n ] (Ok (Call (id "truncate", [ v; n ])));

    test "truncate(v) is an error"
      BuiltinCalls.truncate [ v ] (Error "wrong number of parameters for truncate; should never occur");
  ]


let test_widths =
  "widths" >::: [
    "bits(4) has the constant width 4" >:: (fun _ ->
        assert_equal ~printer:(Option.value_map ~default:"none" ~f:Z.to_string) ~cmp:(Option.equal Z.equal)
          (Some (Z.of_int 4)) (BuiltinCalls.constant_bitvector_width v));

    "bits('n) has no constant width, and depends on a size variable" >:: (fun _ ->
        assert_bool "constant width" (Option.is_none @@ BuiltinCalls.constant_bitvector_width w);
        assert_bool "independent" (BuiltinCalls.width_depends_on_size_variable w));

    "bits(4) does not depend on a size variable" >:: (fun _ ->
        assert_bool "dependent" (not @@ BuiltinCalls.width_depends_on_size_variable v));
  ]


let test_suite =
  "BuiltinCalls" >::: [
    test_zeros;
    test_ones;
    test_extend;
    test_truncate;
    test_widths;
  ]

open Base
open OUnit2

module BuiltinCalls        = Nanosail.MuSailIR.Translation.BuiltinCalls
module CompileTimeIntegers = Nanosail.MuSailIR.Translation.CompileTimeIntegers
module CompileTimeStrings  = Nanosail.MuSailIR.Translation.CompileTimeStrings
module Expression          = Nanosail.Ast.Expression
module Identifier          = Nanosail.Ast.Identifier
module Type                = Nanosail.Ast.Type


(*
   MuSailIR.Translation.BuiltinCalls: what calls to Sail builtins become: sail_zeros, sail_ones, the extensions and truncate,
   the operators (add_bits, not_bool, ...), the shifts, add_bits_int and sub_vec_int, the slices,
   bitvector_concat, make_the_value and sail_assert. In these tests,

     v : bits(4)        a bitvector of constant width
     w : bits('n)       a bitvector whose width is a size variable
     n : int            an integer not known at compile time

   an integer literal is known, and so is a string literal and the top-level value
   let unaligned = "unaligned access". Whether a builtin is an extern is given per test.
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

let v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
let w : Expression.t = Variable (id "w", Bitvector (Var (id "kid__n")))
let n : Expression.t = Variable (id "n", Int None)

(* only literals are known: n is a local variable of unknown value *)
let known_integer (expression : Expression.t) : Z.t option =
  CompileTimeIntegers.of_expression ~scope:(Identifier.Map.of_alist_exn [ (id "n", None) ]) ~top_level:Identifier.Map.empty expression

(* only literals and the top-level value unaligned are known *)
let known_string (expression : Expression.t) : string option =
  CompileTimeStrings.of_expression ~top_level:(Identifier.Map.of_alist_exn [ (id "unaligned", "unaligned access") ]) expression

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


(* Classifies a call to the builtin with the given Sail name (of_sail_name) or extern binding (of_extern_binding) *)
let test_call
    (description : string                                      )
    ?(extern     : string list = []                            )
    (classifier  : BuiltinCalls.classifier option               )
    (name        : string                                      )
    (arguments   : Expression.t list                           )
    (expected    : (BuiltinCalls.t, string) Result.t           ) =
  description >:: fun _ -> begin
      match classifier with
      | None          -> assert_failure (Printf.sprintf "%s is not classified" name)
      | Some classify -> assert_equal ~printer:to_string ~cmp:equal expected (classify ~known_integer ~known_string ~is_extern:(externs extern) (id name) arguments)
    end

(* b : bool, c : bit, x : bits(4) *)
let b : Expression.t = Variable (id "b", Bool)
let c : Expression.t = Variable (id "c", Bit)
let x : Expression.t = Variable (id "x", Bitvector (Constant (Z.of_int 4)))

(* xlenbits, an alias of bits(32) *)
let xlenbits : Type.t = Alias (id "xlenbits", Bitvector (Constant (Z.of_int 32)))
let r : Expression.t = Variable (id "r", xlenbits)


let test_operators =
  let sail (name : string) = BuiltinCalls.of_sail_name name
  and binding (name : string) = BuiltinCalls.of_extern_binding name
  in
  let binary (operator : BuiltinCalls.binary_operator) (left : Expression.t) (right : Expression.t) : (BuiltinCalls.t, string) Result.t =
    Ok (BinaryOperation { operator; left; right })
  and unary (operator : BuiltinCalls.unary_operator) (operand : Expression.t) : (BuiltinCalls.t, string) Result.t =
    Ok (UnaryOperation { operator; operand })
  in
  "operators" >::: [
    test_call "eq_bit"   (sail "eq_bit")   "eq_bit"   [ c; c ] (binary BitEquality c c);
    test_call "eq_bits"  (sail "eq_bits")  "eq_bits"  [ v; x ] (binary BitvectorEquality v x);
    test_call "add_bits" (sail "add_bits") "add_bits" [ v; x ] (binary BitvectorAddition v x);
    test_call "sub_bits" (sail "sub_bits") "sub_bits" [ v; x ] (binary BitvectorSubtraction v x);
    test_call "and_vec"  (sail "and_vec")  "and_vec"  [ v; x ] (binary BitvectorAnd v x);
    test_call "or_vec"   (sail "or_vec")   "or_vec"   [ v; x ] (binary BitvectorOr v x);
    test_call "xor_vec"  (sail "xor_vec")  "xor_vec"  [ v; x ] (binary BitvectorXor v x);
    test_call "eq_bool"  (sail "eq_bool")  "eq_bool"  [ b; b ] (binary Equality b b);
    test_call "neq_bool" (sail "neq_bool") "neq_bool" [ b; b ] (binary Inequality b b);
    test_call "not_bool" (sail "not_bool") "not_bool" [ b ]    (unary Not b);
    test_call "not_vec"  (sail "not_vec")  "not_vec"  [ v ]    (unary BitvectorNot v);
    test_call "signed"   (sail "signed")   "signed"   [ v ]    (unary Signed v);
    test_call "unsigned" (sail "unsigned") "unsigned" [ v ]    (unary Unsigned v);
    test_call "eq_unit"  (sail "eq_unit")  "eq_unit"  []       (Ok UnitEquality);

    test_call "an extern bound to sub_vec, named minus in the model" (binding "sub_vec") "minus" [ v; x ] (binary BitvectorSubtraction v x);
    test_call "an extern bound to eq_anything" (binding "eq_anything") "eq" [ b; b ] (binary Equality b b);
    test_call "an extern bound to shift_bits_left" (binding "shift_bits_left") "shl" [ v; x ] (binary ShiftLeft v x);
    test_call "an extern bound to shift_bits_right" (binding "shift_bits_right") "shr" [ v; x ] (binary ShiftRight v x);

    test_call "add_bits(v) has the wrong number of arguments: a call with an annotation"
      (sail "add_bits") "add_bits" [ v ] (Ok (WrongArgumentCount { identifier = id "add_bits"; expected = 2 }));

    test_call "not_bool(b, b) has the wrong number of arguments"
      (sail "not_bool") "not_bool" [ b; b ] (Ok (WrongArgumentCount { identifier = id "not_bool"; expected = 1 }));

    "a name that is no builtin is not classified" >:: (fun _ ->
        assert_bool "f classified" (Option.is_none @@ BuiltinCalls.of_sail_name "f");
        assert_bool "binding classified" (Option.is_none @@ BuiltinCalls.of_extern_binding "read_ram"));
  ]


let test_shifts =
  let shift_left (bitvector : Expression.t) (amount : BuiltinCalls.shift_amount) : (BuiltinCalls.t, string) Result.t =
    Ok (Shift { operator = ShiftLeft; identifier = id "sail_shiftleft"; bitvector; amount })
  in
  let sail_shiftleft = BuiltinCalls.of_sail_name "sail_shiftleft"
  in
  "shifts" >::: [
    test_call "sail_shiftleft(v, 3) shifts by [bv 3] of width 2"
      sail_shiftleft "sail_shiftleft" [ v; int 3 ] (shift_left v (Known { value = Z.of_int 3; width = 2 }));

    test_call "sail_shiftleft(v, 4) shifts by [bv 4] of width 3"
      sail_shiftleft "sail_shiftleft" [ v; int 4 ] (shift_left v (Known { value = Z.of_int 4; width = 3 }));

    test_call "sail_shiftleft(v, 0) shifts by [bv 0] of width 1, the least width"
      sail_shiftleft "sail_shiftleft" [ v; int 0 ] (shift_left v (Known { value = Z.zero; width = 1 }));

    test_call "sail_shiftleft(v, n) converts n to the width 4 of v"
      sail_shiftleft "sail_shiftleft" [ v; n ] (shift_left v (Converted { amount = n; width = Constant (Z.of_int 4) }));

    test_call "sail_shiftleft(w, n) with w : bits('n) converts n to the width 'n"
      sail_shiftleft "sail_shiftleft" [ w; n ] (shift_left w (Converted { amount = n; width = Var (id "kid__n") }));

    test_call "sail_shiftright(v, 3)"
      (BuiltinCalls.of_sail_name "sail_shiftright") "sail_shiftright" [ v; int 3 ]
      (Ok (Shift { operator = ShiftRight; identifier = id "sail_shiftright"; bitvector = v; amount = Known { value = Z.of_int 3; width = 2 } }));

    test_call "an extern bound to shiftl, named shl in the model, keeps its name"
      (BuiltinCalls.of_extern_binding "shiftl") "shl" [ v; int 3 ]
      (Ok (Shift { operator = ShiftLeft; identifier = id "shl"; bitvector = v; amount = Known { value = Z.of_int 3; width = 2 } }));

    test_call "shl(b, n) on a value whose type is no bitvector is a foreign call if it is an extern"
      ~extern:[ "shl" ] (BuiltinCalls.of_extern_binding "shiftl") "shl" [ b; n ] (Ok (ForeignCall (id "shl", [ b; n ])));

    test_call "sail_shiftleft(b, n) on a value whose type is no bitvector is unsupported if it is no extern"
      sail_shiftleft "sail_shiftleft" [ b; n ]
      (Ok (Unsupported { message = "sail_shiftleft with a shift amount not known at compile time needs the width of the shifted bitvector" }));

    test_call "sail_shiftleft(v) is an error"
      sail_shiftleft "sail_shiftleft" [ v ] (Error "wrong number of parameters for sail_shiftleft; should never occur");
  ]


let test_bits_int =
  let add_bits_int = BuiltinCalls.of_sail_name "add_bits_int"
  in
  let addition (bitvector : Expression.t) (integer : BuiltinCalls.integer_operand) : (BuiltinCalls.t, string) Result.t =
    Ok (BitsIntOperation { operator = BitvectorAddition; bitvector; integer })
  in
  "bits_int" >::: [
    test_call "add_bits_int(v, 1) adds the literal 1 of width 4"
      add_bits_int "add_bits_int" [ v; int 1 ] (addition v (KnownLiteral { value = Z.one; width = 4 }));

    test_call "add_bits_int(r, 1) with r : xlenbits adds a literal of width 32: the alias is removed"
      add_bits_int "add_bits_int" [ r; int 1 ] (addition r (KnownLiteral { value = Z.one; width = 32 }));

    test_call "add_bits_int(w, 1) with w : bits('n) adds 1 converted at run time"
      add_bits_int "add_bits_int" [ w; int 1 ] (addition w (KnownConverted Z.one));

    test_call "add_bits_int(v, n) adds n converted at run time"
      add_bits_int "add_bits_int" [ v; n ] (addition v (Converted n));

    test_call "an extern bound to sub_vec_int subtracts"
      (BuiltinCalls.of_extern_binding "sub_vec_int") "sub_bits_int" [ v; int 1 ]
      (Ok (BitsIntOperation { operator = BitvectorSubtraction; bitvector = v; integer = KnownLiteral { value = Z.one; width = 4 } }));

    test_call "add_bits_int(v) is an error"
      add_bits_int "add_bits_int" [ v ] (Error "wrong number of parameters for add_bits_int; should never occur");
  ]


let test_make_the_value =
  let make_the_value = BuiltinCalls.of_sail_name "make_the_value"
  in
  "make_the_value" >::: [
    test_call "make_the_value(4) is the integer 4"
      make_the_value "make_the_value" [ int 4 ] (Ok (KnownInteger (Z.of_int 4)));

    test_call "size_itself_int(4) is the integer 4"
      (BuiltinCalls.of_sail_name "size_itself_int") "size_itself_int" [ int 4 ] (Ok (KnownInteger (Z.of_int 4)));

    test_call "make_the_value(n) is n itself"
      make_the_value "make_the_value" [ n ] (Ok (Identity n));

    test_call "make_the_value() is an error"
      make_the_value "make_the_value" []
      (Error "expected make_the_value or size_itself_int to receive exactly one argument; instead got 0");
  ]


let test_assert =
  let sail_assert = BuiltinCalls.of_sail_name "sail_assert"
  and string (value : string) : Expression.t = Value (String value)
  in
  "assert" >::: [
    test_call "sail_assert(b, \"too large\") is an assertion"
      sail_assert "sail_assert" [ b; string "too large" ] (Ok (Assert { condition = b; message = "too large" }));

    test_call "sail_assert(b, unaligned) takes its message from the top-level value"
      sail_assert "sail_assert" [ b; Variable (id "unaligned", String) ] (Ok (Assert { condition = b; message = "unaligned access" }));

    test_call "sail_assert(b, m) with m not known is an error"
      sail_assert "sail_assert" [ b; Variable (id "m", String) ] (Error "sail_assert should have its second argument known at compile time");

    test_call "sail_assert(b) is an error"
      sail_assert "sail_assert" [ b ] (Error "expected sail_assert to receive two arguments");
  ]


let test_slices =
  let subrange_bits = BuiltinCalls.of_sail_name "subrange_bits"
  and update_subrange_bits = BuiltinCalls.of_sail_name "update_subrange_bits"
  and slice (bitvector : Expression.t) (low : int) (length : int) : (BuiltinCalls.t, string) Result.t =
    Ok (Slice { bitvector; low = Z.of_int low; length = Z.of_int length })
  in
  (* y : bits(2) *)
  let y : Expression.t = Variable (id "y", Bitvector (Constant (Z.of_int 2)))
  (* z : bits(('n - 1) - (0 - 1)), the width Sail gives the new bits in [w with ('n - 1) .. 0 = z] *)
  and z : Expression.t =
    Variable (id "z", Bitvector (BinaryOperation (Sub, BinaryOperation (Sub, Var (id "kid__n"), Constant Z.one), BinaryOperation (Sub, Constant Z.zero, Constant Z.one))))
  in
  let unknown_indices (name : string) : (BuiltinCalls.t, string) Result.t =
    Ok (Unsupported { message = name ^ "'s indices should be known at compile time" })
  in
  "slices" >::: [
    test_call "subrange_bits(v, 2, 1), v[2 .. 1], is the slice from 1 of length 2"
      subrange_bits "subrange_bits" [ v; int 2; int 1 ] (slice v 1 2);

    test_call "subrange_bits(v, 1, 2), with the indices the other way round, is the same slice"
      subrange_bits "subrange_bits" [ v; int 1; int 2 ] (slice v 1 2);

    test_call "subrange_bits(v, n, 0) is unsupported if subrange_bits is no extern"
      subrange_bits "subrange_bits" [ v; n; int 0 ] (unknown_indices "subrange_bits");

    test_call "subrange_bits(v, n, 0) is a foreign call if subrange_bits is an extern"
      ~extern:[ "subrange_bits" ] subrange_bits "subrange_bits" [ v; n; int 0 ] (Ok (ForeignCall (id "subrange_bits", [ v; n; int 0 ])));

    test_call "subrange_bits(v, 2) is an error"
      subrange_bits "subrange_bits" [ v; int 2 ] (Error "subrange_bits should receive three arguments");

    test_call "update_subrange_bits(v, 2, 1, y), [v with 2 .. 1 = y], overwrites the slice from 1 of length 2"
      update_subrange_bits "update_subrange_bits" [ v; int 2; int 1; y ]
      (Ok (UpdateSlice { bitvector = v; low = Z.one; length = KnownLength (Z.of_int 2); new_bitvector = y }));

    test_call "update_subrange_bits(w, n, 0, z) overwrites the slice from 0 of the width of z, made linear: 'n"
      update_subrange_bits "update_subrange_bits" [ w; n; int 0; z ]
      (Ok (UpdateSlice { bitvector = w; low = Z.zero; length = WidthOf (Var (id "kid__n")); new_bitvector = z }));

    test_call "update_subrange_bits(v, 3, n, y), with the low index not known, is unsupported if it is no extern"
      update_subrange_bits "update_subrange_bits" [ v; int 3; n; y ] (unknown_indices "update_subrange_bits");

    test_call "update_subrange_bits(v, n, 0, b), with b no bitvector, is unsupported if it is no extern"
      update_subrange_bits "update_subrange_bits" [ v; n; int 0; b ] (unknown_indices "update_subrange_bits");

    test_call "update_subrange_bits(v, 2, 1) is an error"
      update_subrange_bits "update_subrange_bits" [ v; int 2; int 1 ] (Error "update_subrange_bits should receive three arguments");
  ]


let test_slicing_externs =
  let vector_access = BuiltinCalls.of_extern_binding "vector_access"
  and get_slice_int = BuiltinCalls.of_extern_binding "get_slice_int"
  and truncate_lsb  = BuiltinCalls.of_extern_binding "sail_truncateLSB"
  in
  "slicing externs" >::: [
    test_call "access(v, 2), with access bound to vector_access, is the slice from 2 of length 1"
      vector_access "access" [ v; int 2 ] (Ok (Slice { bitvector = v; low = Z.of_int 2; length = Z.one }));

    test_call "access(v, n) is a foreign call: the index is not known"
      vector_access "access" [ v; n ] (Ok (ForeignCall (id "access", [ v; n ])));

    test_call "access(w, 2) is a foreign call: the width is no constant"
      vector_access "access" [ w; int 2 ] (Ok (ForeignCall (id "access", [ w; int 2 ])));

    test_call "get_slice_int(8, n, 0) is n as a bitvector of width 8"
      get_slice_int "get_slice_int" [ int 8; n; int 0 ] (Ok (GetSliceInt { width = Z.of_int 8; integer = n }));

    test_call "get_slice_int(8, n, 1) is a foreign call: the start is not 0"
      get_slice_int "get_slice_int" [ int 8; n; int 1 ] (Ok (ForeignCall (id "get_slice_int", [ int 8; n; int 1 ])));

    test_call "sail_truncateLSB(v, 3) keeps the 3 most significant bits: the slice from 1 of length 3"
      truncate_lsb "sail_truncateLSB" [ v; int 3 ] (Ok (Slice { bitvector = v; low = Z.one; length = Z.of_int 3 }));

    test_call "sail_truncateLSB(v, 5) is a foreign call: v has only 4 bits"
      truncate_lsb "sail_truncateLSB" [ v; int 5 ] (Ok (ForeignCall (id "sail_truncateLSB", [ v; int 5 ])));
  ]


let test_concatenation =
  let bitvector_concat = BuiltinCalls.of_sail_name "bitvector_concat"
  in
  "concatenation" >::: [
    test_call "bitvector_concat(v, w) has the operand widths 4 and 'n"
      bitvector_concat "bitvector_concat" [ v; w ]
      (Ok (Concatenation { left = v; right = w; left_width = ConstantWidth (Z.of_int 4); right_width = SymbolicWidth (Var (id "kid__n")) }));

    test_call "bitvector_concat(r, v) with r : xlenbits has the operand widths 32 and 4: the alias is removed"
      bitvector_concat "bitvector_concat" [ r; v ]
      (Ok (Concatenation { left = r; right = v; left_width = ConstantWidth (Z.of_int 32); right_width = ConstantWidth (Z.of_int 4) }));

    test_call "bitvector_concat(v, b) with b no bitvector has no width for b"
      bitvector_concat "bitvector_concat" [ v; b ]
      (Ok (Concatenation { left = v; right = b; left_width = ConstantWidth (Z.of_int 4); right_width = NotABitvector }));

    test_call "bitvector_concat(v) is an error"
      bitvector_concat "bitvector_concat" [ v ] (Error "bitvector_concat should receive two bitvector arguments");
  ]


let test_suite =
  "BuiltinCalls" >::: [
    test_make_the_value;
    test_assert;
    test_slices;
    test_slicing_externs;
    test_concatenation;
    test_operators;
    test_shifts;
    test_bits_int;
    test_zeros;
    test_ones;
    test_extend;
    test_truncate;
    test_widths;
  ]

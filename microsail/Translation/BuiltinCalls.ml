(*
   What a call to a Sail builtin becomes in muSail: an operation, a literal, a call, or a hole.
   This module decides; Translation turns the result into muSail operators.

   It covers
   - the builtins that make a bitvector or change its width: sail_zeros, sail_ones, sail_zero_extend,
     sail_sign_extend and truncate;
   - the builtins that are one muSail operator: not_bool, add_bits, eq_bool, ... (see of_sail_name and
     of_extern_binding for the full list), the shifts, and the operations on a bitvector and an integer
     (add_bits_int, sub_vec_int);
   - slices: subrange_bits, update_subrange_bits, and the externs bound to vector_access, get_slice_int
     and sail_truncateLSB;
   - bitvector_concat, make_the_value and size_itself_int, and sail_assert.
   A width argument must usually be known at compile time: in

     let n = 8 in sail_zero_extend(v, n)        with v : bits(4)

   n is 8, so the call becomes exp_unop (uop.zext (n := 8)) v. What is known is passed in as
   known_integer (see CompileTimeIntegers) and known_string (see CompileTimeStrings), and which
   functions are externs as is_extern (see Extern).
*)
open ExtBase

module Expression          = Nanosail.Ast.Expression
module Numeric             = Nanosail.Ast.Numeric
module Type                = Nanosail.Ast.Type
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters


(* muSail's unary operators that builtins become: exp_unop uop.not e *)
type unary_operator =
  | Not            (* uop.not, of a bool *)
  | BitvectorNot   (* uop.bvnot *)
  | Signed         (* uop.signed: the bitvector as a signed integer *)
  | Unsigned       (* uop.unsigned *)

let equal_unary_operator (operator : unary_operator) (operator' : unary_operator) : bool =
  match operator, operator' with
  | Not         , Not          -> true
  | BitvectorNot, BitvectorNot -> true
  | Signed      , Signed       -> true
  | Unsigned    , Unsigned     -> true
  | Not         , _            -> false
  | BitvectorNot, _            -> false
  | Signed      , _            -> false
  | Unsigned    , _            -> false

let unary_operator_to_string (operator : unary_operator) : string =
  match operator with
  | Not          -> "Not"
  | BitvectorNot -> "BitvectorNot"
  | Signed       -> "Signed"
  | Unsigned     -> "Unsigned"


(* muSail's binary operators that builtins become: exp_binop bop.bvadd e1 e2, or e1 +ᵇ e2 *)
type binary_operator =
  | BitEquality            (* of two bits *)
  | BitvectorEquality      (* of two bitvectors *)
  | Equality               (* bop.relop bop.eq, of any two values of the same type *)
  | Inequality             (* bop.relop bop.neq *)
  | BitvectorAddition      (* bop.bvadd *)
  | BitvectorSubtraction   (* bop.bvsub *)
  | BitvectorAnd           (* bop.bvand *)
  | BitvectorOr            (* bop.bvor *)
  | BitvectorXor           (* bop.bvxor *)
  | ShiftLeft              (* bop.shiftl: a bitvector shifted by a bitvector *)
  | ShiftRight             (* bop.shiftr *)

let equal_binary_operator (operator : binary_operator) (operator' : binary_operator) : bool =
  match operator, operator' with
  | BitEquality         , BitEquality          -> true
  | BitvectorEquality   , BitvectorEquality    -> true
  | Equality            , Equality             -> true
  | Inequality          , Inequality           -> true
  | BitvectorAddition   , BitvectorAddition    -> true
  | BitvectorSubtraction, BitvectorSubtraction -> true
  | BitvectorAnd        , BitvectorAnd         -> true
  | BitvectorOr         , BitvectorOr          -> true
  | BitvectorXor        , BitvectorXor         -> true
  | ShiftLeft           , ShiftLeft            -> true
  | ShiftRight          , ShiftRight           -> true
  | BitEquality         , _                    -> false
  | BitvectorEquality   , _                    -> false
  | Equality            , _                    -> false
  | Inequality          , _                    -> false
  | BitvectorAddition   , _                    -> false
  | BitvectorSubtraction, _                    -> false
  | BitvectorAnd        , _                    -> false
  | BitvectorOr         , _                    -> false
  | BitvectorXor        , _                    -> false
  | ShiftLeft           , _                    -> false
  | ShiftRight          , _                    -> false

let binary_operator_to_string (operator : binary_operator) : string =
  match operator with
  | BitEquality          -> "BitEquality"
  | BitvectorEquality    -> "BitvectorEquality"
  | Equality             -> "Equality"
  | Inequality           -> "Inequality"
  | BitvectorAddition    -> "BitvectorAddition"
  | BitvectorSubtraction -> "BitvectorSubtraction"
  | BitvectorAnd         -> "BitvectorAnd"
  | BitvectorOr          -> "BitvectorOr"
  | BitvectorXor         -> "BitvectorXor"
  | ShiftLeft            -> "ShiftLeft"
  | ShiftRight           -> "ShiftRight"


(*
   The amount a bitvector is shifted by (Sail shifts by an integer, muSail by a bitvector):
   sail_shiftleft(v, 3) shifts by the literal [bv 3] of width 2, the smallest width that holds 3 (at least 1);
   sail_shiftleft(v, n) with v : bits(32) shifts by n converted at run time to a bitvector of width 32,
   exp_unop (uop.get_slice_int (n := 32)) n, which is exact for every amount that does not shift out all bits.
*)
type shift_amount =
  | Known     of { value : Z.t; width : int }
  | Converted of { amount : Expression.t; width : Numeric.Expression.t }

let equal_shift_amount (amount : shift_amount) (amount' : shift_amount) : bool =
  match amount, amount' with
  | Known { value; width }, Known { value = value'; width = width' } -> Z.equal value value' && Int.equal width width'
  | Converted { amount; width }, Converted { amount = amount'; width = width' } -> Expression.equal amount amount' && Numeric.Expression.equal width width'
  | Known _    , _ -> false
  | Converted _, _ -> false

let shift_amount_to_string (amount : shift_amount) : string =
  match amount with
  | Known { value; width }      -> Printf.sprintf "%s of width %d" (Z.to_string value) width
  | Converted { amount; width } -> Printf.sprintf "%s converted to width %s" (FExpr.to_string @@ Expression.to_fexpr amount) (Numeric.Expression.to_string width)


(*
   The integer operand of add_bits_int(v, n) or sub_vec_int(v, n), which muSail needs as a bitvector of the
   width of v (n modulo 2^width, as in Sail):
   - n known and the width of v a constant: a literal of that width (KnownLiteral);
   - n known, the width not a constant: uop.get_slice_int of the integer literal, whose width Rocq infers (KnownConverted);
   - n not known: uop.get_slice_int of n (Converted).
*)
type integer_operand =
  | KnownLiteral   of { value : Z.t; width : int }
  | KnownConverted of Z.t
  | Converted      of Expression.t

let equal_integer_operand (operand : integer_operand) (operand' : integer_operand) : bool =
  match operand, operand' with
  | KnownLiteral { value; width }, KnownLiteral { value = value'; width = width' } -> Z.equal value value' && Int.equal width width'
  | KnownConverted value, KnownConverted value' -> Z.equal value value'
  | Converted integer   , Converted integer'    -> Expression.equal integer integer'
  | KnownLiteral _  , _ -> false
  | KnownConverted _, _ -> false
  | Converted _     , _ -> false

let integer_operand_to_string (operand : integer_operand) : string =
  match operand with
  | KnownLiteral { value; width } -> Printf.sprintf "%s of width %d" (Z.to_string value) width
  | KnownConverted value          -> Printf.sprintf "%s converted" (Z.to_string value)
  | Converted integer             -> Printf.sprintf "%s converted" (FExpr.to_string @@ Expression.to_fexpr integer)


(*
   The length of the slice update_subrange_bits overwrites: in [v with 7 .. 4 = x] both indices are known,
   and the length is 4 (KnownLength). In [v with ('n - 1) .. 0 = x], with x : bits('n), only the low index is,
   and the length is the width of x, 'n (WidthOf).
*)
type slice_length =
  | KnownLength of Z.t
  | WidthOf     of Numeric.Expression.t

let equal_slice_length (length : slice_length) (length' : slice_length) : bool =
  match length, length' with
  | KnownLength length, KnownLength length' -> Z.equal length length'
  | WidthOf width     , WidthOf width'      -> Numeric.Expression.equal width width'
  | KnownLength _, _ -> false
  | WidthOf _    , _ -> false

let slice_length_to_string (length : slice_length) : string =
  match length with
  | KnownLength length -> Z.to_string length
  | WidthOf width      -> Printf.sprintf "the width %s" (Numeric.Expression.to_string width)


(*
   The width of an operand of bitvector_concat, which muSail's bop.bvapp takes explicitly: 4 for a bits(4),
   'n for a bits('n), and none (a hole) for an operand whose type is no bitvector.
*)
type operand_width =
  | ConstantWidth of Z.t
  | SymbolicWidth of Numeric.Expression.t
  | NotABitvector

let equal_operand_width (width : operand_width) (width' : operand_width) : bool =
  match width, width' with
  | ConstantWidth width, ConstantWidth width' -> Z.equal width width'
  | SymbolicWidth width, SymbolicWidth width' -> Numeric.Expression.equal width width'
  | NotABitvector      , NotABitvector        -> true
  | ConstantWidth _, _ -> false
  | SymbolicWidth _, _ -> false
  | NotABitvector  , _ -> false

let operand_width_to_string (width : operand_width) : string =
  match width with
  | ConstantWidth width -> Z.to_string width
  | SymbolicWidth width -> Numeric.Expression.to_string width
  | NotABitvector       -> "no bitvector"


type t =
  | Zeros       of Z.t                                   (* sail_zeros(8): a bitvector of 8 zeros *)
  | Ones        of Z.t                                   (* sail_ones(8): a bitvector of 8 ones *)
  | Extend      of { signed    : bool         ;          (* sail_sign_extend (true) or sail_zero_extend (false) *)
                     width     : Z.t          ;          (* the new width *)
                     bitvector : Expression.t }
  | Truncate    of { width     : Z.t          ;          (* truncate(v, 8): the 8 least significant bits of v *)
                     bitvector : Expression.t }
  | ForeignCall of Identifier.t * Expression.t list      (* a call to an extern, which becomes a foreign function *)
  | Call        of Identifier.t * Expression.t list      (* a call, as to any function *)
  (* a call that cannot be translated: a hole with the message *)
  | Unsupported of { message : string }
  (*
     An extension to a width that is not known at compile time, of a builtin that is no extern:
     the extension is kept, with a hole with the message as its width.
  *)
  | ExtendToUnknownWidth of { signed    : bool         ;
                              bitvector : Expression.t ;
                              message   : string       }
  | UnaryOperation  of { operator : unary_operator ; operand : Expression.t }
  | BinaryOperation of { operator : binary_operator; left : Expression.t; right : Expression.t }
  (* eq_unit(x, y): always true *)
  | UnitEquality
  (* sail_shiftleft(v, n) or sail_shiftright(v, n), under its name in the model (identifier) *)
  | Shift           of { operator   : binary_operator ;   (* ShiftLeft or ShiftRight *)
                         identifier : Identifier.t    ;
                         bitvector  : Expression.t    ;
                         amount     : shift_amount    }
  (* add_bits_int(v, n) or sub_vec_int(v, n) *)
  | BitsIntOperation of { operator  : binary_operator ;   (* BitvectorAddition or BitvectorSubtraction *)
                          bitvector : Expression.t    ;
                          integer   : integer_operand }
  (*
     An operator builtin called with the wrong number of arguments: the translation does not stop, but
     falls back on a call to the builtin, with an annotation.
  *)
  | WrongArgumentCount of { identifier : Identifier.t; expected : int }
  (* make_the_value(n) or size_itself_int(n) with n known: n, as an integer literal *)
  | KnownInteger of Z.t
  (* make_the_value(n) or size_itself_int(n) with n not known: n itself *)
  | Identity of Expression.t
  (* sail_assert(c, "message"), with the message known at compile time *)
  | Assert of { condition : Expression.t; message : string }
  (*
     uop.vector_subrange low length: the length bits of the bitvector from index low up.
     v[7 .. 4] (subrange_bits(v, 7, 4)) is the slice of v from 4 of length 4.
  *)
  | Slice of { bitvector : Expression.t; low : Z.t; length : Z.t }
  (* bop.update_vector_subrange low length: [v with 7 .. 4 = x] (update_subrange_bits(v, 7, 4, x)) *)
  | UpdateSlice of { bitvector     : Expression.t ;
                     low           : Z.t          ;
                     length        : slice_length ;
                     new_bitvector : Expression.t }
  (* uop.get_slice_int (n := width): the integer as a bitvector of the width, modulo 2^width *)
  | GetSliceInt of { width : Z.t; integer : Expression.t }
  (* bitvector_concat(left, right): bop.bvapp, which needs the width of each operand *)
  | Concatenation of { left        : Expression.t  ;
                       right       : Expression.t  ;
                       left_width  : operand_width ;
                       right_width : operand_width }


let equal (builtin_call : t) (builtin_call' : t) : bool =
  match builtin_call, builtin_call' with
  | Zeros width, Zeros width' -> Z.equal width width'
  | Ones width , Ones width'  -> Z.equal width width'
  | Extend { signed; width; bitvector }, Extend { signed = signed'; width = width'; bitvector = bitvector' } -> begin
      Bool.equal signed signed' && Z.equal width width' && Expression.equal bitvector bitvector'
    end
  | Truncate { width; bitvector }, Truncate { width = width'; bitvector = bitvector' } -> begin
      Z.equal width width' && Expression.equal bitvector bitvector'
    end
  | ForeignCall (identifier, arguments), ForeignCall (identifier', arguments') -> begin
      Identifier.equal identifier identifier' && List.equal Expression.equal arguments arguments'
    end
  | Call (identifier, arguments), Call (identifier', arguments') -> begin
      Identifier.equal identifier identifier' && List.equal Expression.equal arguments arguments'
    end
  | Unsupported { message }, Unsupported { message = message' } -> String.equal message message'
  | ExtendToUnknownWidth { signed; bitvector; message }, ExtendToUnknownWidth { signed = signed'; bitvector = bitvector'; message = message' } -> begin
      Bool.equal signed signed' && Expression.equal bitvector bitvector' && String.equal message message'
    end
  | UnaryOperation { operator; operand }, UnaryOperation { operator = operator'; operand = operand' } -> begin
      equal_unary_operator operator operator' && Expression.equal operand operand'
    end
  | BinaryOperation { operator; left; right }, BinaryOperation { operator = operator'; left = left'; right = right' } -> begin
      equal_binary_operator operator operator' && Expression.equal left left' && Expression.equal right right'
    end
  | UnitEquality, UnitEquality -> true
  | Shift { operator; identifier; bitvector; amount }, Shift { operator = operator'; identifier = identifier'; bitvector = bitvector'; amount = amount' } -> begin
      equal_binary_operator operator operator' && Identifier.equal identifier identifier'
      && Expression.equal bitvector bitvector' && equal_shift_amount amount amount'
    end
  | BitsIntOperation { operator; bitvector; integer }, BitsIntOperation { operator = operator'; bitvector = bitvector'; integer = integer' } -> begin
      equal_binary_operator operator operator' && Expression.equal bitvector bitvector' && equal_integer_operand integer integer'
    end
  | WrongArgumentCount { identifier; expected }, WrongArgumentCount { identifier = identifier'; expected = expected' } -> begin
      Identifier.equal identifier identifier' && Int.equal expected expected'
    end
  | KnownInteger value, KnownInteger value' -> Z.equal value value'
  | Identity argument , Identity argument'  -> Expression.equal argument argument'
  | Assert { condition; message }, Assert { condition = condition'; message = message' } -> begin
      Expression.equal condition condition' && String.equal message message'
    end
  | Slice { bitvector; low; length }, Slice { bitvector = bitvector'; low = low'; length = length' } -> begin
      Expression.equal bitvector bitvector' && Z.equal low low' && Z.equal length length'
    end
  | UpdateSlice { bitvector; low; length; new_bitvector },
    UpdateSlice { bitvector = bitvector'; low = low'; length = length'; new_bitvector = new_bitvector' } -> begin
      Expression.equal bitvector bitvector' && Z.equal low low' && equal_slice_length length length'
      && Expression.equal new_bitvector new_bitvector'
    end
  | GetSliceInt { width; integer }, GetSliceInt { width = width'; integer = integer' } -> begin
      Z.equal width width' && Expression.equal integer integer'
    end
  | Concatenation { left; right; left_width; right_width },
    Concatenation { left = left'; right = right'; left_width = left_width'; right_width = right_width' } -> begin
      Expression.equal left left' && Expression.equal right right'
      && equal_operand_width left_width left_width' && equal_operand_width right_width right_width'
    end
  | Zeros _               , _ -> false
  | Ones _                , _ -> false
  | Extend _              , _ -> false
  | Truncate _            , _ -> false
  | ForeignCall _         , _ -> false
  | Call _                , _ -> false
  | Unsupported _         , _ -> false
  | ExtendToUnknownWidth _, _ -> false
  | UnaryOperation _      , _ -> false
  | BinaryOperation _     , _ -> false
  | UnitEquality          , _ -> false
  | Shift _               , _ -> false
  | BitsIntOperation _    , _ -> false
  | WrongArgumentCount _  , _ -> false
  | KnownInteger _        , _ -> false
  | Identity _            , _ -> false
  | Assert _              , _ -> false
  | Slice _               , _ -> false
  | UpdateSlice _         , _ -> false
  | GetSliceInt _         , _ -> false
  | Concatenation _       , _ -> false


let to_string (builtin_call : t) : string =
  let expression_to_string (expression : Expression.t) : string =
    FExpr.to_string @@ Expression.to_fexpr expression
  in
  let call_to_string (identifier : Identifier.t) (arguments : Expression.t list) : string =
    Printf.sprintf "%s(%s)" (Identifier.to_string identifier) (String.concat ~sep:", " @@ List.map arguments ~f:expression_to_string)
  in
  let extension (signed : bool) : string =
    if signed then "sign" else "zero"
  in
  match builtin_call with
  | Zeros width                                     -> Printf.sprintf "Zeros %s" (Z.to_string width)
  | Ones width                                      -> Printf.sprintf "Ones %s" (Z.to_string width)
  | Extend { signed; width; bitvector }             -> Printf.sprintf "Extend (%s) to %s: %s" (extension signed) (Z.to_string width) (expression_to_string bitvector)
  | Truncate { width; bitvector }                   -> Printf.sprintf "Truncate to %s: %s" (Z.to_string width) (expression_to_string bitvector)
  | ForeignCall (identifier, arguments)             -> Printf.sprintf "ForeignCall %s" (call_to_string identifier arguments)
  | Call (identifier, arguments)                    -> Printf.sprintf "Call %s" (call_to_string identifier arguments)
  | Unsupported { message }                         -> Printf.sprintf "Unsupported: %s" message
  | ExtendToUnknownWidth { signed; bitvector; message } -> Printf.sprintf "ExtendToUnknownWidth (%s): %s; %s" (extension signed) (expression_to_string bitvector) message
  | UnaryOperation { operator; operand }            -> Printf.sprintf "%s %s" (unary_operator_to_string operator) (expression_to_string operand)
  | BinaryOperation { operator; left; right }       -> Printf.sprintf "%s %s %s" (binary_operator_to_string operator) (expression_to_string left) (expression_to_string right)
  | UnitEquality                                    -> "UnitEquality"
  | Shift { operator; identifier; bitvector; amount } -> begin
      Printf.sprintf "%s (%s) %s by %s" (binary_operator_to_string operator) (Identifier.to_string identifier) (expression_to_string bitvector) (shift_amount_to_string amount)
    end
  | BitsIntOperation { operator; bitvector; integer } -> begin
      Printf.sprintf "%s %s %s" (binary_operator_to_string operator) (expression_to_string bitvector) (integer_operand_to_string integer)
    end
  | WrongArgumentCount { identifier; expected }     -> Printf.sprintf "WrongArgumentCount %s expects %d" (Identifier.to_string identifier) expected
  | KnownInteger value                              -> Printf.sprintf "KnownInteger %s" (Z.to_string value)
  | Identity argument                               -> Printf.sprintf "Identity %s" (expression_to_string argument)
  | Assert { condition; message }                   -> Printf.sprintf "Assert %s %S" (expression_to_string condition) message
  | Slice { bitvector; low; length }                -> Printf.sprintf "Slice of %s from %s of length %s" (expression_to_string bitvector) (Z.to_string low) (Z.to_string length)
  | UpdateSlice { bitvector; low; length; new_bitvector } -> begin
      Printf.sprintf "UpdateSlice of %s from %s of length %s to %s"
        (expression_to_string bitvector) (Z.to_string low) (slice_length_to_string length) (expression_to_string new_bitvector)
    end
  | GetSliceInt { width; integer }                  -> Printf.sprintf "GetSliceInt %s of width %s" (expression_to_string integer) (Z.to_string width)
  | Concatenation { left; right; left_width; right_width } -> begin
      Printf.sprintf "Concatenation %s (width %s) %s (width %s)"
        (expression_to_string left) (operand_width_to_string left_width) (expression_to_string right) (operand_width_to_string right_width)
    end


(* The width of a bitvector expression, if its type gives it as a constant (looking through aliases): 32 for bits(32) *)
let constant_bitvector_width (expression : Expression.t) : Z.t option =
  match Type.simplify @@ Type.strip_aliases @@ Expression.infer_type expression with
  | Bitvector (Constant width) -> Some width
  | Bitvector (BinaryOperation _ | Neg _ | PowerOf2 _ | Id _ | Var _)
  | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
  | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> None


(*
   Whether the width of a bitvector expression mentions a size variable (kid__n), such as the width
   parameter of a size-polymorphic function (see TypeLevelParameters). muSail operations whose
   side conditions mention the width (IsTrue (n <=? m)) cannot be proved for it without Sail's constraints.
*)
let width_depends_on_size_variable (expression : Expression.t) : bool =
  match Type.simplify @@ Type.strip_aliases @@ Expression.infer_type expression with
  | Bitvector width -> not (List.is_empty (TypeLevelParameters.numeric_variables width))
  | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
  | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> false


(* A call to the builtin as to any function: a foreign call if it is an extern *)
let call_or_foreign_call
    ~(is_extern : Identifier.t -> bool)
    (identifier : Identifier.t        )
    (arguments  : Expression.t list   ) : t
  =
  if is_extern identifier
  then ForeignCall (identifier, arguments)
  else Call (identifier, arguments)


(*
   sail_zeros(n): a bitvector of n zeros if n is known; otherwise a foreign call (sail_zeros is an extern,
   whose semantics is bv.zero), or a hole if the model does not declare it as one.
   Error: the number of arguments is wrong.
*)
let zeros
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  let identifier = Identifier.mk "sail_zeros"
  in
  match arguments with
  | [ width ] -> begin
      match known_integer width with
      | Some width                           -> Ok (Zeros width)
      | None when is_extern identifier       -> Ok (ForeignCall (identifier, arguments))
      | None                                 -> Ok (Unsupported { message = "sail_zeros with a width not known at compile time" })
    end
  | [] | _ :: _ :: _ -> Error (Printf.sprintf "expected sail_zeros to receive exactly one argument; instead got %d" (List.length arguments))


(*
   sail_ones(n): a bitvector of n ones if n is known; otherwise a call to sail_ones, a Sail function
   (not_vec(sail_zeros(n))), or a foreign call if the model declares it as an extern.
*)
let ones
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  match arguments with
  | [ width ] -> begin
      match known_integer width with
      | Some width -> Ok (Ones width)
      | None       -> Ok (call_or_foreign_call ~is_extern (Identifier.mk "sail_ones") arguments)
    end
  | [] | _ :: _ :: _ -> Error (Printf.sprintf "expected sail_ones to receive exactly one argument; instead got %d" (List.length arguments))


(*
   sail_zero_extend(v, n) and sail_sign_extend(v, n): uop.zext or uop.sext to width n, if n is known.
   If the width of v mentions a size variable (bits('n)), muSail's operation needs a proof that it is at
   most n, which only Sail's constraints give: a foreign call to the extern has the same value and needs
   none. If n is not known: a foreign call, or the extension with a hole as its width if the builtin is
   no extern.
*)
let extend
    ~(signed        : bool                      )
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  let sail_name = if signed then "sail_sign_extend" else "sail_zero_extend"
  in
  let identifier = Identifier.mk sail_name
  in
  match arguments with
  | [ bitvector; width_argument ] -> begin
      match known_integer width_argument with
      | Some width -> begin
          if width_depends_on_size_variable bitvector && is_extern identifier
          then Ok (ForeignCall (identifier, arguments))
          else Ok (Extend { signed; width; bitvector })
        end
      | None when is_extern identifier -> Ok (ForeignCall (identifier, arguments))
      | None -> begin
          let message =
            Printf.sprintf
              "only calls to %s supported where second argument's value is known at compile time; was given %s instead"
              sail_name
              (FExpr.to_string @@ Expression.to_fexpr width_argument)
          in
          Ok (ExtendToUnknownWidth { signed; bitvector; message })
        end
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error (Printf.sprintf "wrong number of parameters for %s; should never occur" sail_name)


(*
   truncate(v, n), with val truncate : forall 'm 'n, 'm >= 0 & 'm <= 'n. (bits('n), int('m)) -> bits('m):
   uop.truncate n, which keeps the n least significant bits, if n is known and the width of v mentions
   no size variable (as for sail_zero_extend); otherwise a call (a foreign call, as truncate is an extern).
*)
let truncate
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  match arguments with
  | [ bitvector; width_argument ] -> begin
      match known_integer width_argument with
      | Some width when not (width_depends_on_size_variable bitvector) -> Ok (Truncate { width; bitvector })
      | Some _
      | None                                                           -> Ok (call_or_foreign_call ~is_extern (Identifier.mk "truncate") arguments)
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error "wrong number of parameters for truncate; should never occur"


(* not_bool(b): uop.not b; with another number of arguments, a call with an annotation *)
let unary_operation
    (operator   : unary_operator   )
    (identifier : Identifier.t     )
    (arguments  : Expression.t list) : t
  =
  match arguments with
  | [ operand ]              -> UnaryOperation { operator; operand }
  | [] | _ :: _ :: _         -> WrongArgumentCount { identifier; expected = 1 }


(* add_bits(v, w): bop.bvadd v w; with another number of arguments, a call with an annotation *)
let binary_operation
    (operator   : binary_operator  )
    (identifier : Identifier.t     )
    (arguments  : Expression.t list) : t
  =
  match arguments with
  | [ left; right ]                   -> BinaryOperation { operator; left; right }
  | [] | [ _ ] | _ :: _ :: _ :: _     -> WrongArgumentCount { identifier; expected = 2 }


(*
   sail_shiftleft(v, n) and sail_shiftright(v, n), or an extern bound to shiftl or shiftr under another name
   (identifier). The amount becomes a bitvector (see shift_amount); converting an unknown amount needs the
   width of v, so if the type of v is no bitvector, the call stays a call: a foreign call, or a hole if it is
   no extern.
*)
let shift
    ~(left          : bool                      )
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (identifier     : Identifier.t              )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  let operator = if left then ShiftLeft else ShiftRight
  and sail_name = Identifier.to_string identifier
  in
  match arguments with
  | [ bitvector; amount ] -> begin
      match known_integer amount with
      | Some value -> Ok (Shift { operator; identifier; bitvector; amount = Known { value; width = Int.max 1 (Z.numbits value) } })
      | None       -> begin
          match Type.simplify @@ Type.strip_aliases @@ Expression.infer_type bitvector with
          | Bitvector width -> Ok (Shift { operator; identifier; bitvector; amount = Converted { amount; width } })
          | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
          | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> begin
              if is_extern identifier
              then Ok (ForeignCall (identifier, arguments))
              else Ok (Unsupported { message = Printf.sprintf "%s with a shift amount not known at compile time needs the width of the shifted bitvector" sail_name })
            end
        end
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error (Printf.sprintf "wrong number of parameters for %s; should never occur" sail_name)


(*
   add_bits_int(v, n) (BitvectorAddition) or sub_vec_int(v, n) (BitvectorSubtraction): v + n or v - n, with n
   as a bitvector of the width of v (see integer_operand). The width is the one the type of v gives once
   aliases are removed (xlenbits is bits(32)), without simplifying it.
*)
let bits_int_operation
    ~(operator      : binary_operator           )
    ~(known_integer : Expression.t -> Z.t option)
    (identifier     : Identifier.t              )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  match arguments with
  | [ bitvector; integer ] -> begin
      let integer : integer_operand =
        match known_integer integer with
        | Some value -> begin
            match Type.strip_aliases @@ Expression.infer_type bitvector with
            | Bitvector (Constant width) -> KnownLiteral { value; width = Z.to_int width }
            | Bitvector (BinaryOperation _ | Neg _ | PowerOf2 _ | Id _ | Var _)
            | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
            | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> KnownConverted value
          end
        | None -> Converted integer
      in
      Ok (BitsIntOperation { operator; bitvector; integer })
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error (Printf.sprintf "wrong number of parameters for %s; should never occur" (Identifier.to_string identifier))


(*
   A call that cannot become a muSail operation: a foreign call if the builtin is an extern, a hole with
   the message otherwise.
*)
let foreign_call_or_hole
    ~(is_extern : Identifier.t -> bool)
    ~(message   : string              )
    (identifier : Identifier.t        )
    (arguments  : Expression.t list   ) : t
  =
  if is_extern identifier
  then ForeignCall (identifier, arguments)
  else Unsupported { message }


(*
   The low index and the length of the slice between two indices, in either order: 7 .. 4 and 4 .. 7
   both start at 4 and have length 4.
*)
let low_and_length (first_index : Z.t) (second_index : Z.t) : Z.t * Z.t =
  let low  = Z.min first_index second_index
  and high = Z.max first_index second_index
  in
  (low, Z.succ (Z.sub high low))


(*
   make_the_value(n) and size_itself_int(n), which Sail's rewrites wrap around an integer (make_the_value
   turns an int('n) into an itself('n), size_itself_int turns it back), and which do not change its
   value: n itself, as a literal if it is known (n may be a top-level value, which has no muSail
   counterpart to refer to).
*)
let make_the_value
    ~(known_integer : Expression.t -> Z.t option)
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  match arguments with
  | [ argument ] -> begin
      match known_integer argument with
      | Some value -> Ok (KnownInteger value)
      | None       -> Ok (Identity argument)
    end
  | [] | _ :: _ :: _ -> begin
      Error (Printf.sprintf "expected make_the_value or size_itself_int to receive exactly one argument; instead got %d" (List.length arguments))
    end


(* sail_assert(c, message): an assertion, if the message is known at compile time *)
let assertion
    ~(known_string : Expression.t -> string option)
    (arguments     : Expression.t list           ) : (t, string) Result.t
  =
  match arguments with
  | [ condition; message ] -> begin
      match known_string message with
      | Some message -> Ok (Assert { condition; message })
      | None         -> Error "sail_assert should have its second argument known at compile time"
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error "expected sail_assert to receive two arguments"


(*
   subrange_bits(v, i, j), v[i .. j]: the slice between the indices, if both are known; otherwise a
   foreign call (in a loop, v[i + 7 .. i] has indices known only at run time), or a hole.
*)
let subrange
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  let sail_name = "subrange_bits"
  in
  match arguments with
  | [ bitvector; first_index; second_index ] -> begin
      match known_integer first_index, known_integer second_index with
      | Some first_index, Some second_index -> begin
          let low, length = low_and_length first_index second_index
          in
          Ok (Slice { bitvector; low; length })
        end
      | Some _, None
      | None  , Some _
      | None  , None -> begin
          let message = Printf.sprintf "%s's indices should be known at compile time" sail_name
          in
          Ok (foreign_call_or_hole ~is_extern ~message (Identifier.mk sail_name) arguments)
        end
    end
  | [] | [ _ ] | [ _; _ ] | _ :: _ :: _ :: _ :: _ -> Error (Printf.sprintf "%s should receive three arguments" sail_name)


(*
   update_subrange_bits(v, i, j, x), [v with i .. j = x]: v with the slice between the indices replaced by x.
   The length of the slice (see slice_length) is known if both indices are. If only the low index is (the
   second, as Sail's order is dec), it is the width of x, bits('m - 'o + 1) in update_subrange_bits's
   signature, made linear: in

     [v with ('n - 1) .. 0 = sail_zeros('n)]

   x has width ('n - 1) - 0 + 1, which is 'n. Otherwise: a foreign call (in a loop, [v with i + 7 .. i = x])
   or a hole.
*)
let update_subrange
    ~(known_integer : Expression.t -> Z.t option)
    ~(is_extern     : Identifier.t -> bool      )
    (arguments      : Expression.t list         ) : (t, string) Result.t
  =
  let sail_name = "update_subrange_bits"
  in
  match arguments with
  | [ bitvector; first_index; second_index; new_bitvector ] -> begin
      let new_bitvector_width : Numeric.Expression.t option =
        match Type.simplify @@ Type.strip_aliases @@ Expression.infer_type new_bitvector with
        | Bitvector width -> Some (Option.value (Numeric.Expression.normalise_linear width) ~default:width)
        | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
        | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> None
      in
      match known_integer first_index, known_integer second_index, new_bitvector_width with
      | Some first_index, Some second_index, _ -> begin
          let low, length = low_and_length first_index second_index
          in
          Ok (UpdateSlice { bitvector; low; length = KnownLength length; new_bitvector })
        end
      | None, Some low, Some width -> Ok (UpdateSlice { bitvector; low; length = WidthOf width; new_bitvector })
      | Some _, None, _
      | None  , None, _
      | None  , Some _, None -> begin
          let message = Printf.sprintf "%s's indices should be known at compile time" sail_name
          in
          Ok (foreign_call_or_hole ~is_extern ~message (Identifier.mk sail_name) arguments)
        end
    end
  | [] | [ _ ] | [ _; _ ] | [ _; _; _ ] | _ :: _ :: _ :: _ :: _ :: _ -> begin
      Error (Printf.sprintf "%s should receive three arguments" sail_name)
    end


(*
   An extern bound to vector_access, v[i] with v : bits(4) (identifier is its name in the model): the slice
   of length 1 at i (a bit is a bitvector(1)), if i is known and the width of v a constant; otherwise a
   foreign call.
*)
let vector_access
    ~(known_integer : Expression.t -> Z.t option)
    (identifier     : Identifier.t              )
    (arguments      : Expression.t list         ) : t
  =
  match arguments with
  | [ bitvector; index ] -> begin
      match known_integer index, constant_bitvector_width bitvector with
      | Some low, Some _ -> Slice { bitvector; low; length = Z.one }
      | Some _, None
      | None  , Some _
      | None  , None     -> ForeignCall (identifier, arguments)
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> ForeignCall (identifier, arguments)


(*
   An extern bound to get_slice_int(w, n, 0): n as a bitvector of width w, if w is known and the start 0;
   otherwise a foreign call.
*)
let get_slice_int
    ~(known_integer : Expression.t -> Z.t option)
    (identifier     : Identifier.t              )
    (arguments      : Expression.t list         ) : t
  =
  match arguments with
  | [ width; integer; start ] -> begin
      match known_integer width, known_integer start with
      | Some width, Some start when Z.equal start Z.zero -> GetSliceInt { width; integer }
      | Some _, Some _
      | Some _, None
      | None  , Some _
      | None  , None -> ForeignCall (identifier, arguments)
    end
  | [] | [ _ ] | [ _; _ ] | _ :: _ :: _ :: _ :: _ -> ForeignCall (identifier, arguments)


(*
   An extern bound to sail_truncateLSB(v, m): the m most significant bits of v, the slice of length m from
   |v| - m, if m is known and at most the width of v, a constant; otherwise a foreign call.
*)
let truncate_lsb
    ~(known_integer : Expression.t -> Z.t option)
    (identifier     : Identifier.t              )
    (arguments      : Expression.t list         ) : t
  =
  match arguments with
  | [ bitvector; kept ] -> begin
      match known_integer kept, constant_bitvector_width bitvector with
      | Some kept, Some width when Z.leq kept width -> Slice { bitvector; low = Z.sub width kept; length = kept }
      | Some _, Some _
      | Some _, None
      | None  , Some _
      | None  , None -> ForeignCall (identifier, arguments)
    end
  | [] | [ _ ] | _ :: _ :: _ :: _ -> ForeignCall (identifier, arguments)


(*
   The width of an operand of bitvector_concat (see operand_width), as Rocq should see it: behind type
   abbreviations and simplified (bits(32 - 3) is bits(29)).
*)
let operand_width (operand : Expression.t) : operand_width =
  match Type.simplify @@ Type.strip_aliases @@ Expression.infer_type operand with
  | Bitvector (Constant width) -> ConstantWidth width
  | Bitvector (BinaryOperation _ | Neg _ | PowerOf2 _ | Id _ | Var _ as width) -> SymbolicWidth width
  | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Tuple _ | Sum (_, _)
  | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> NotABitvector


(* bitvector_concat(left, right): bop.bvapp, with the width of each operand *)
let concatenation (arguments : Expression.t list) : (t, string) Result.t =
  match arguments with
  | [ left; right ] -> Ok (Concatenation { left; right; left_width = operand_width left; right_width = operand_width right })
  | [] | [ _ ] | _ :: _ :: _ :: _ -> Error "bitvector_concat should receive two bitvector arguments"


(*
   How a builtin call is classified, given what is known at compile time and which functions are externs.
   The identifier is the builtin's name in the model.
*)
type classifier =
  known_integer:(Expression.t -> Z.t option) ->
  known_string:(Expression.t -> string option) ->
  is_extern:(Identifier.t -> bool) ->
  Identifier.t ->
  Expression.t list ->
  (t, string) Result.t


(* A classifier that needs to know nothing *)
let always (classify : Identifier.t -> Expression.t list -> t) : classifier =
  fun ~known_integer:_ ~known_string:_ ~is_extern:_ identifier arguments -> Ok (classify identifier arguments)


(* A classifier that needs to know only which integers are known, and that always succeeds *)
let with_known_integer (classify : known_integer:(Expression.t -> Z.t option) -> Identifier.t -> Expression.t list -> t) : classifier =
  fun ~known_integer ~known_string:_ ~is_extern:_ identifier arguments -> Ok (classify ~known_integer identifier arguments)


(*
   The builtins this module classifies, by their Sail name: sail_zeros(8), add_bits(v, w), ...
   None for any other name.
*)
let of_sail_name (name : string) : classifier option =
  match name with
  | "make_the_value"       -> Some (fun ~known_integer ~known_string:_ ~is_extern:_ _ -> make_the_value ~known_integer)
  | "size_itself_int"      -> Some (fun ~known_integer ~known_string:_ ~is_extern:_ _ -> make_the_value ~known_integer)
  | "sail_assert"          -> Some (fun ~known_integer:_ ~known_string ~is_extern:_ _ -> assertion ~known_string)
  | "bitvector_concat"     -> Some (fun ~known_integer:_ ~known_string:_ ~is_extern:_ _ -> concatenation)
  | "subrange_bits"        -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> subrange ~known_integer ~is_extern)
  | "update_subrange_bits" -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> update_subrange ~known_integer ~is_extern)
  | "eq_bit"           -> Some (always @@ binary_operation BitEquality)
  | "eq_bits"          -> Some (always @@ binary_operation BitvectorEquality)
  | "add_bits"         -> Some (always @@ binary_operation BitvectorAddition)
  | "sub_bits"         -> Some (always @@ binary_operation BitvectorSubtraction)
  | "and_vec"          -> Some (always @@ binary_operation BitvectorAnd)
  | "or_vec"           -> Some (always @@ binary_operation BitvectorOr)
  | "xor_vec"          -> Some (always @@ binary_operation BitvectorXor)
  | "eq_bool"          -> Some (always @@ binary_operation Equality)
  | "neq_bool"         -> Some (always @@ binary_operation Inequality)
  | "not_bool"         -> Some (always @@ unary_operation Not)
  | "not_vec"          -> Some (always @@ unary_operation BitvectorNot)
  | "signed"           -> Some (always @@ unary_operation Signed)
  | "unsigned"         -> Some (always @@ unary_operation Unsigned)
  | "eq_unit"          -> Some (always @@ fun _ _ -> UnitEquality)
  | "add_bits_int"     -> Some (fun ~known_integer ~known_string:_ ~is_extern:_ -> bits_int_operation ~operator:BitvectorAddition ~known_integer)
  | "sail_zeros"       -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> zeros ~known_integer ~is_extern)
  | "sail_ones"        -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> ones ~known_integer ~is_extern)
  | "sail_shiftleft"   -> Some (fun ~known_integer ~known_string:_ ~is_extern -> shift ~left:true ~known_integer ~is_extern)
  | "sail_shiftright"  -> Some (fun ~known_integer ~known_string:_ ~is_extern -> shift ~left:false ~known_integer ~is_extern)
  | "sail_zero_extend" -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> extend ~signed:false ~known_integer ~is_extern)
  | "sail_sign_extend" -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> extend ~signed:true ~known_integer ~is_extern)
  | "truncate"         -> Some (fun ~known_integer ~known_string:_ ~is_extern _ -> truncate ~known_integer ~is_extern)
  | _                  -> None


(*
   The externs this module classifies, by their binding (see Extern.binding_key), whatever their
   name in the model: a model may declare val shiftl = pure "shiftl" : ...
   None for any other binding: such an extern is a foreign call.
*)
let of_extern_binding (binding : string) : classifier option =
  match binding with
  | "shiftl"           -> Some (fun ~known_integer ~known_string:_ ~is_extern -> shift ~left:true ~known_integer ~is_extern)
  | "shiftr"           -> Some (fun ~known_integer ~known_string:_ ~is_extern -> shift ~left:false ~known_integer ~is_extern)
  | "shift_bits_left"  -> Some (always @@ binary_operation ShiftLeft)
  | "shift_bits_right" -> Some (always @@ binary_operation ShiftRight)
  | "sub_vec"          -> Some (always @@ binary_operation BitvectorSubtraction)
  | "sub_vec_int"      -> Some (fun ~known_integer ~known_string:_ ~is_extern:_ -> bits_int_operation ~operator:BitvectorSubtraction ~known_integer)
  | "eq_anything"      -> Some (always @@ binary_operation Equality)
  | "vector_access"    -> Some (with_known_integer vector_access)
  | "get_slice_int"    -> Some (with_known_integer get_slice_int)
  | "sail_truncateLSB" -> Some (with_known_integer truncate_lsb)
  | _                  -> None

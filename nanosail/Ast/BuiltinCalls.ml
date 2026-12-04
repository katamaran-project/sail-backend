(*
   What a call to a Sail builtin becomes in muSail: an operation, a literal, a call, or a hole.
   This module decides; NanosailToMicrosail.FunctionCalls prints.

   For now it covers the builtins that make a bitvector or change its width: sail_zeros, sail_ones,
   sail_zero_extend, sail_sign_extend and truncate. The width argument must usually be known at
   compile time: in

     let n = 8 in sail_zero_extend(v, n)        with v : bits(4)

   n is 8, so the call becomes exp_unop (uop.zext (n := 8)) v. What is known is passed in as
   known_integer (see CompileTimeIntegers), and which functions are externs as is_extern (see Extern).
*)
open ExtBase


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
  | Zeros _, (Ones _ | Extend _ | Truncate _ | ForeignCall _ | Call _ | Unsupported _ | ExtendToUnknownWidth _)
  | Ones _, (Zeros _ | Extend _ | Truncate _ | ForeignCall _ | Call _ | Unsupported _ | ExtendToUnknownWidth _)
  | Extend _, (Zeros _ | Ones _ | Truncate _ | ForeignCall _ | Call _ | Unsupported _ | ExtendToUnknownWidth _)
  | Truncate _, (Zeros _ | Ones _ | Extend _ | ForeignCall _ | Call _ | Unsupported _ | ExtendToUnknownWidth _)
  | ForeignCall _, (Zeros _ | Ones _ | Extend _ | Truncate _ | Call _ | Unsupported _ | ExtendToUnknownWidth _)
  | Call _, (Zeros _ | Ones _ | Extend _ | Truncate _ | ForeignCall _ | Unsupported _ | ExtendToUnknownWidth _)
  | Unsupported _, (Zeros _ | Ones _ | Extend _ | Truncate _ | ForeignCall _ | Call _ | ExtendToUnknownWidth _)
  | ExtendToUnknownWidth _, (Zeros _ | Ones _ | Extend _ | Truncate _ | ForeignCall _ | Call _ | Unsupported _) -> false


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

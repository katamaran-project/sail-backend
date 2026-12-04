(*
   The translation of nanosail into the muSail IR. For now: expressions (see Exp) and statements (see Stm).

   It decides what muSail construct each expression and statement becomes; NanosailToMicrosail.Expressions
   and NanosailToMicrosail.Statements print the result. What it needs to know about the program is passed
   in (see context).
*)
open ExtBase

module Identifier = Ast.Identifier


(* What the translation needs to know about the program *)
type context = {
  (* the Rocq names of the top-level values (see Ast.ValueNames) *)
  value_names      : Ast.ValueNames.t;
  (*
     The parameters of a union that is a width family (see Ast.TypeFamily), [] for any other union.
     Error if the program defines the union more than once.
  *)
  union_parameters : Identifier.t -> (Identifier.t list, string) Result.t;
  (* the same for records *)
  record_parameters : Identifier.t -> (Identifier.t list, string) Result.t;
  (*
     Whether the function's result type mentions a type variable that its parameter types do not (see
     Ast.TypeLevelParameters.result_only_parameters). Error if the program defines the function more than once.
  *)
  result_type_is_ambiguous : Identifier.t -> (bool, string) Result.t;
  (* the program's top-level integer values (see Ast.CompileTimeIntegers) *)
  top_level_integers : Ast.CompileTimeIntegers.top_level;
  (* the program's top-level string values (see Ast.CompileTimeStrings) *)
  top_level_strings : Ast.CompileTimeStrings.top_level;
  (* the program's externs that can become foreign functions (see Ast.Extern) *)
  externs : Ast.Extern.table;
  (*
     The size variables that a call to the function passes by name (see Ast.NamedSizeArguments), given the
     type-level variables that the signature of the calling function binds; [] for a function without a
     definition. Error if the program defines the function more than once.
  *)
  named_size_arguments : bound:Identifier.Set.t option -> Identifier.t -> Ast.Expression.t list -> (Ast.NamedSizeArguments.t list, string) Result.t;
  (* the type-level variables that the signature of the function being translated binds; None outside a function *)
  bound_type_level_identifiers : Identifier.Set.t option;
  (* the numeric type abbreviations to inline into sizes (see Ast.Sizes.inline); None if they are not inlined *)
  inline_abbreviations : Ast.Sizes.abbreviations option;
}


(* The one definition the selector selects, None if there is none *)
let unique_definition
    (program  : Ast.Program.t                                                         )
    (selector : (Sail.sail_definition * Ast.Definition.t, 'a) Ast.Definition.Select.selector) : ('a option, string) Result.t
  =
  match Ast.Definition.Select.select selector program.definitions with
  | [ definition ] -> Ok (Some definition)
  | []             -> Ok None
  | _ :: _ :: _    -> Error "expected exactly one matching definition"


(* The union_parameters of a program: those of its one definition of the union *)
let union_parameters_of_program (program : Ast.Program.t) (identifier : Identifier.t) : (Identifier.t list, string) Result.t =
  match unique_definition program Ast.Definition.Select.(without_sail_definition @@ type_definition @@ of_variant_named identifier) with
  | Ok (Some definition) -> Ok (Ast.TypeFamily.parameters definition.type_quantifier)
  | Ok None              -> Ok []
  | Error message        -> Error message


(* The record_parameters of a program: those of its one definition of the record *)
let record_parameters_of_program (program : Ast.Program.t) (identifier : Identifier.t) : (Identifier.t list, string) Result.t =
  match unique_definition program Ast.Definition.Select.(without_sail_definition @@ type_definition @@ of_record_named identifier) with
  | Ok (Some definition) -> Ok (Ast.TypeFamily.parameters definition.type_quantifier)
  | Ok None              -> Ok []
  | Error message        -> Error message


(* The signature of the function definition: the one in the table, or else computed afresh *)
let signature_of_definition (signatures : Ast.Signatures.t) (definition : Ast.Definition.Function.t) : Ast.TypeLevelParameters.signature =
  match Ast.Signatures.lookup signatures definition with
  | Some signature -> signature
  | None           -> Ast.TypeLevelParameters.of_function definition


(* The named_size_arguments of a program, with the signatures of its functions (see Ast.Signatures) *)
let named_size_arguments_of_program
    (program    : Ast.Program.t        )
    (signatures : Ast.Signatures.t     )
    ~(bound     : Identifier.Set.t option)
    (identifier : Identifier.t         )
    (arguments  : Ast.Expression.t list) : (Ast.NamedSizeArguments.t list, string) Result.t
  =
  match unique_definition program Ast.Definition.Select.(without_sail_definition @@ function_definition_named identifier) with
  | Ok (Some definition) -> Ok (Ast.NamedSizeArguments.of_call definition (signature_of_definition signatures definition) arguments ~bound)
  | Ok None              -> Ok []
  | Error message        -> Error message


(* The result_type_is_ambiguous of a program, with the signatures of its functions (see Ast.Signatures) *)
let result_type_is_ambiguous_of_program
    (program    : Ast.Program.t   )
    (signatures : Ast.Signatures.t)
    (identifier : Identifier.t    ) : (bool, string) Result.t
  =
  match unique_definition program Ast.Definition.Select.(without_sail_definition @@ function_definition_named identifier) with
  | Ok (Some definition) -> begin
      let signature = signature_of_definition signatures definition
      in
      Ok (not (List.is_empty (Ast.TypeLevelParameters.result_only_parameters definition signature)))
    end
  | Ok None              -> Ok false
  | Error message        -> Error message


(*
   What a size becomes in Rocq (see Ty.size): with the abbreviations inlined if there are any to inline,
   and a hole if Rocq cannot express it inside the function whose signature binds bound (see Ast.Sizes).
   With type xlen : Int = 32 inlined, xlen * 2 is the size 32 * 2; in a function that does not bind 'n,
   bits('n) has a hole for its width.
*)
let decide_size
    ~(inline_abbreviations : Ast.Sizes.abbreviations option)
    ~(bound                : Identifier.Set.t option        )
    (size                  : Ast.Numeric.Expression.t       ) : Ty.size
  =
  let inlined : (Ast.Numeric.Expression.t, string) Result.t =
    match inline_abbreviations with
    | None               -> Ok size
    | Some abbreviations -> begin
        match Ast.Sizes.inline abbreviations size with
        | Ok size              -> Ok size
        | Error (Quantified _) -> Error "no support for type quantifiers yet"
        | Error (Ambiguous _)  -> Error "expected exactly one matching definition"
      end
  in
  match inlined with
  | Error message -> Failure message
  | Ok size       -> begin
      match Ast.Sizes.check ~bound size with
      | Ok ()                   -> Size size
      | Error DividesVariable   -> Hole { message = "the width divides a size variable, which needs Sail's constraints" }
      | Error (Unbound unbound) -> begin
          let message =
            Printf.sprintf "the width depends on %s, which the function's signature does not bind (a value-dependent or existential size)" (Identifier.to_string unbound)
          in
          Hole { message }
        end
    end


(*
   A size inside a type of the function being translated. A bitvector's width and a family's index are
   simplified first, so that Rocq sees the width Sail means: bits(8 * 'n / 8) must be ty.bvec n, since
   (8 * n) / 8 is not convertible to n for a variable n.
*)
let of_size ~(context : context) ~(simplify : bool) (size : Ast.Numeric.Expression.t) : Ty.size =
  let size =
    if simplify then Ast.Numeric.Expression.simplify size else size
  in
  decide_size ~inline_abbreviations:context.inline_abbreviations ~bound:context.bound_type_level_identifiers size


(* A type: muSail's types are coarser than Sail's (a range is an int) and know only pairs and tuples of three or more *)
let rec of_type ~(context : context) (typ : Ast.Type.t) : Ty.t =
  let translate (typ : Ast.Type.t) : Ty.t =
    of_type ~context typ
  in
  match typ with
  | Unit                                                    -> Unit
  | Bool                                                    -> Bool
  | Int _                                                   -> Int
  | Range (_, _)                                            -> Int
  | Nat                                                     -> Int
  | String                                                  -> String
  | Bit                                                     -> Bit
  | Bitvector width                                         -> Bitvector (of_size ~context ~simplify:true width)
  | Enum identifier                                         -> Enum identifier
  | Record identifier                                       -> Record { identifier; index = None }
  | Variant identifier                                      -> Union { identifier; index = None }
  (* a width family (see Ast.TypeFamily) *)
  | Application (Record identifier, [ NumericExpression index ]) -> Record { identifier; index = Some (of_size ~context ~simplify:true index) }
  | Application (Variant identifier, [ NumericExpression index ]) -> Union { identifier; index = Some (of_size ~context ~simplify:true index) }
  | Application (constructor, arguments) -> begin
      let of_argument (argument : Ast.TypeArgument.t) : Ty.argument =
        match argument with
        | Type typ                     -> Type (translate typ)
        | NumericExpression expression -> Numeric (of_size ~context ~simplify:false expression)
        | Bool constraint_             -> Constraint constraint_
      in
      Application { constructor = translate constructor; arguments = List.map arguments ~f:of_argument }
    end
  | List element                                            -> List (translate element)
  | Tuple []
  | Tuple [ _ ]                                             -> Failure "should not occur"
  | Tuple [ first; second ]                                 -> Prod (translate first, translate second)
  | Tuple (_ :: _ :: _ :: _ as elements)                    -> Tuple (List.map elements ~f:translate)
  | Sum (left, right)                                       -> Sum (translate left, translate right)
  | Alias (identifier, _)                                   -> Alias identifier
  | TypeVariable identifier                                 -> Variable identifier
  | Vector _
  | Implicit _
  | Function _                                              -> Hole


let binary_operator (operator : Ast.BinaryOperator.t) : Exp.binary_operator =
  match operator with
  | Plus                                  -> Plus
  | Minus                                 -> Minus
  | Times                                 -> Times
  | And                                   -> And
  | Or                                    -> Or
  | EqualTo                               -> EqualTo
  | NotEqualTo                            -> NotEqualTo
  | StandardComparison comparison         -> Comparison comparison
  | BitvectorComparison (signedness, comparison) -> BitvectorComparison (signedness, comparison)
  | Pair                                  -> Pair
  | Cons                                  -> Cons
  | Append                                -> Append


(*
   A value: the literals of muSail (exp_true, exp_int 4%Z, ...), or exp_val with the value's type for the
   others. A bitvector value cannot occur (a bitvector literal is an Expression.Bitvector): a hole.
*)
let of_value ~(context : context) (value : Ast.Value.t) : Exp.t =
  let with_type (value : Ast.Value.t) : Exp.t =
    Value { typ = of_type ~context @@ Ast.Value.type_of_value value; value }
  in
  match value with
  | Bool value   -> Bool value
  | Int value    -> Int value
  | String value -> String value
  | Unit         -> Unit
  | Bit value    -> Bit value
  | Bitvector _  -> Hole { message = None }
  | Prod _
  | Record _
  | Enum _
  | Union _
  | Sum _        -> with_type value


let rec of_expression ~(context : context) (expression : Ast.Expression.t) : Exp.t =
  let translate (expression : Ast.Expression.t) : Exp.t =
    of_expression ~context expression
  in
  match expression with
  | Variable (identifier, _typ) -> Variable identifier
  | TopLevelValue (identifier, typ) -> begin
      match Ast.ValueNames.rocq_name context.value_names identifier with
      | Ok rocq_name            -> TopLevelValue { typ = of_type ~context typ; rocq_name }
      | Error (AmbiguousName _) -> Failure "expected exactly one matching definition"
    end
  | Value value                      -> of_value ~context value
  | UnaryOperation (Neg, operand)    -> Negation (translate operand)
  | UnaryOperation (Not, operand)    -> Not (translate operand)
  | BinaryOperation (operator, left, right) -> BinaryOperation { operator = binary_operator operator; left = translate left; right = translate right }
  | List elements                    -> List (List.map elements ~f:translate)
  | Tuple elements                   -> Tuple (List.map elements ~f:translate)
  (* a record family's indices are simplified: (Rs 8), not (Rs (2 * 4)) *)
  | Record { type_identifier; indices; fields } -> Record { type_identifier; indices = List.map indices ~f:(of_size ~context ~simplify:true); fields }
  | Enum { type_identifier; constructor_identifier } -> Enum { type_identifier; constructor_identifier }
  | Variant { type_identifier; constructor_identifier; fields } -> begin
      match context.union_parameters type_identifier with
      | Error message   -> Failure message
      | Ok parameters   -> begin
          (* the fields as one value (see Ast.ConstructorFields): tt, x, the pair of x and y, or the tuple of x, y, ... *)
          let field : Exp.t =
            match Ast.ConstructorFields.of_fields fields with
            | NoField     -> Unit
            | OneField x  -> translate x
            | Pair (x, y) -> BinaryOperation { operator = Pair; left = translate x; right = translate y }
            | Tuple xs    -> Tuple (List.map xs ~f:translate)
          in
          Union { tag = { type_identifier; parameters }; constructor_identifier; field }
        end
    end
  | Injection { side; left_type; right_type; value } -> begin
      let other_type =
        match side with
        | Left  -> right_type
        | Right -> left_type
      in
      Injection { side; other_type = of_type ~context other_type; value = translate value }
    end
  | Bitvector elements -> of_bitvector ~context elements


(* The bitvector literal of the bits, most significant first *)
and bitvector_literal (bits : bool list) : Exp.t =
  BitvectorLiteral { size = List.length bits; value = Util.convert_bits_to_z bits }


(*
   A bitvector built from single bits, most significant bit first (Sail's [e1, ..., en]).

   If all bits are known at compile time, it is a bitvector literal. Otherwise, each element that is not
   known is a bitvector of length 1 (in Sail, bit is bitvector(1)), and the whole is the concatenation of
   the elements, where runs of known bits form one literal:

     [b, 0b1, 0b0, c]   becomes   (b @ 0b10) @ c

   Concatenation is bop.bvapp, whose first operand holds the least significant bits (see
   Exp.BitvectorAppend), so the chunks are appended from the least significant one.
*)
and of_bitvector ~(context : context) (elements : Ast.Expression.t list) : Exp.t =
  match Ast.Bitvector.of_elements elements with
  | Literal bits         -> bitvector_literal bits
  | Concatenation chunks -> begin
      (* the chunks, most significant first, with their width *)
      let chunks : (Exp.t * int) list =
        List.map chunks ~f:(fun (chunk : Ast.Bitvector.chunk) ->
            match chunk with
            | Known bits      -> (bitvector_literal bits, List.length bits)
            | Element element -> (of_expression ~context element, 1)
          )
      in
      let append ((low, low_width) : Exp.t * int) ((high, high_width) : Exp.t * int) : Exp.t * int =
        let operator : Exp.binary_operator =
          BitvectorAppend { low_width = Constant (Z.of_int low_width); high_width = Constant (Z.of_int high_width) }
        in
        (BinaryOperation { operator; left = low; right = high }, low_width + high_width)
      in
      match List.rev chunks with
      | []            -> Failure "empty bitvector"
      | least :: more -> fst @@ List.fold more ~init:least ~f:append
    end


(*
   A call that is a call, not an operation: a foreign call if the function is an extern that can be a
   foreign function (see Ast.Extern), a stm_call with the callee's named size arguments otherwise.
*)
let of_plain_call ~(context : context) (function_identifier : Identifier.t) (arguments : Ast.Expression.t list) : Stm.t =
  let translated_arguments = List.map arguments ~f:(of_expression ~context)
  in
  match Ast.Extern.find context.externs function_identifier with
  | Some extern -> ForeignCall { foreign_function = extern.identifier; arguments = translated_arguments }
  | None        -> begin
      match context.named_size_arguments ~bound:context.bound_type_level_identifiers function_identifier arguments with
      | Ok named_size_arguments -> begin
          let named_size_arguments : Stm.named_size_argument list =
            List.map named_size_arguments ~f:(fun ({ parameter; size; divided_by } : Ast.NamedSizeArguments.t) : Stm.named_size_argument ->
                { parameter; size = of_size ~context ~simplify:false size; divided_by }
              )
          in
          Call { callee = { name = function_identifier; named_size_arguments }; arguments = translated_arguments }
        end
      | Error message           -> Failure message
    end


(* The muSail operators of the builtins' operators *)
let unary_operator (operator : Ast.BuiltinCalls.unary_operator) : Exp.unary_operator =
  match operator with
  | Not          -> Not
  | BitvectorNot -> BitvectorNot
  | Signed       -> Signed
  | Unsigned     -> Unsigned


let builtin_binary_operator (operator : Ast.BuiltinCalls.binary_operator) : Exp.binary_operator =
  match operator with
  | BitEquality          -> BitEquality
  | BitvectorEquality    -> BitvectorEquality
  | Equality             -> Equality
  | Inequality           -> Inequality
  | BitvectorAddition    -> BitvectorAddition
  | BitvectorSubtraction -> BitvectorSubtraction
  | BitvectorAnd         -> BitvectorAnd
  | BitvectorOr          -> BitvectorOr
  | BitvectorXor         -> BitvectorXor
  | ShiftLeft            -> ShiftLeft
  | ShiftRight           -> ShiftRight


(*
   A call to a builtin, as Ast.BuiltinCalls classified it, with the call's arguments: muSail's operators,
   a literal, an assertion, a call or a hole. For example,

     sail_zero_extend(v, 32)       is   exp_unop (uop.zext (n := 32)) v
     sail_shiftleft(v, 3)          is   exp_binop bop.shiftl v [bv 2 3]
     bitvector_concat(x, y)        is   exp_binop (bop.bvapp _ <width of y> <width of x>) y x
*)
let of_builtin ~(context : context) (arguments : Ast.Expression.t list) (builtin : Ast.BuiltinCalls.t) : Stm.t =
  let translate (expression : Ast.Expression.t) : Exp.t =
    of_expression ~context expression
  in
  let unary (operator : Exp.unary_operator) (operand : Ast.Expression.t) : Stm.t =
    Expression (UnaryOperation { operator; operand = translate operand })
  and binary (operator : Exp.binary_operator) (left : Exp.t) (right : Exp.t) : Stm.t =
    Expression (BinaryOperation { operator; left; right })
  in
  match builtin with
  | Zeros width                                   -> Expression (Zeros width)
  | Ones width                                    -> Expression (Ones width)
  | Extend { signed; width; bitvector }           -> unary (Extend { signed; width = Constant width }) bitvector
  | ExtendToUnknownWidth { signed; bitvector; message } -> unary (Extend { signed; width = Unknown { message } }) bitvector
  | Truncate { width; bitvector }                 -> unary (Truncate width) bitvector
  | ForeignCall (identifier, arguments)
  | Call (identifier, arguments)                  -> of_plain_call ~context identifier arguments
  | Unsupported { message }                       -> Hole { message }
  | UnaryOperation { operator; operand }          -> unary (unary_operator operator) operand
  | BinaryOperation { operator; left; right }     -> binary (builtin_binary_operator operator) (translate left) (translate right)
  | UnitEquality                                  -> Expression (Bool true)
  (* muSail shifts by a bitvector: the literal amount, or the amount converted to the width of the shifted bitvector *)
  | Shift { operator; bitvector; amount = Known { value; width }; _ } -> begin
      binary (builtin_binary_operator operator) (translate bitvector) (BitvectorLiteral { size = width; value })
    end
  | Shift { operator; bitvector; amount = Converted { amount; width }; _ } -> begin
      binary (builtin_binary_operator operator) (translate bitvector) (UnaryOperation { operator = GetSliceInt (Some (Size (of_size ~context ~simplify:false width))); operand = translate amount })
    end
  (* the integer as a bitvector of the width of the bitvector (see Ast.BuiltinCalls.integer_operand) *)
  | BitsIntOperation { operator; bitvector; integer } -> begin
      let operand : Exp.t =
        match integer with
        | KnownLiteral { value; width } -> BitvectorLiteral { size = width; value }
        | KnownConverted value          -> UnaryOperation { operator = GetSliceInt None; operand = Int value }
        | Converted integer             -> UnaryOperation { operator = GetSliceInt None; operand = translate integer }
      in
      binary (builtin_binary_operator operator) (translate bitvector) operand
    end
  | WrongArgumentCount { identifier; expected } -> begin
      CallWithWrongArgumentCount { callee = { name = identifier; named_size_arguments = [] }; arguments = List.map arguments ~f:translate; expected }
    end
  | KnownInteger value                            -> Expression (Int value)
  | Identity argument                             -> Expression (translate argument)
  | Assert { condition; message }                 -> Assert { condition = translate condition; message }
  | Slice { bitvector; low; length }              -> unary (VectorSubrange { low; length }) bitvector
  | UpdateSlice { bitvector; low; length; new_bitvector } -> begin
      let length : Exp.width =
        match length with
        | KnownLength length -> Constant length
        | WidthOf width      -> Size (of_size ~context ~simplify:false width)
      in
      binary (UpdateVectorSubrange { low; length }) (translate bitvector) (translate new_bitvector)
    end
  | GetSliceInt { width; integer }                -> unary (GetSliceInt (Some (Constant width))) integer
  (* bop.bvapp takes the least significant bits first: Sail's right operand *)
  | Concatenation { left; right; left_width; right_width } -> begin
      let width (width : Ast.BuiltinCalls.operand_width) : Exp.width =
        match width with
        | ConstantWidth width -> Constant width
        | SymbolicWidth width -> Size (of_size ~context ~simplify:false width)
        | NotABitvector       -> Unknown { message = "expected a bitvector type" }
      in
      binary (BitvectorAppend { low_width = width right_width; high_width = width left_width }) (translate right) (translate left)
    end


(*
   A call, with the compile-time integers in scope where it is: a builtin that Ast.BuiltinCalls classifies
   given what is known at compile time (see Ast.ForeignCalls.classify), or a call. With

     val sail_zero_extend = pure "zero_extend" : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m)

   the call in

     let m = 8 in sail_zero_extend(v, m)       is a builtin, uop.zext, and in
     sail_zero_extend(v, m)                    with m a parameter, a foreign call.
*)
let of_call
    ~(context            : context                      )
    ~(scope              : Ast.CompileTimeIntegers.scope)
    (function_identifier : Identifier.t                 )
    (arguments           : Ast.Expression.t list        ) : Stm.t
  =
  let known_integer (expression : Ast.Expression.t) : Z.t option =
    Ast.CompileTimeIntegers.of_expression ~scope ~top_level:context.top_level_integers expression
  and known_string (expression : Ast.Expression.t) : string option =
    Ast.CompileTimeStrings.of_expression ~top_level:context.top_level_strings expression
  in
  match Ast.ForeignCalls.classify ~externs:context.externs ~known_integer ~known_string function_identifier arguments with
  | Error message     -> Failure message
  | Ok None           -> of_plain_call ~context function_identifier arguments
  | Ok (Some builtin) -> of_builtin ~context arguments builtin


(*
   Whether the value of the statement, which a sequence discards, has a type that nothing determines: a call
   to a function whose result type is ambiguous (see context), possibly after lets that compute its
   arguments, as in

     internal_error(__FILE__, __LINE__, "..." ^ BitStr(s)); ...
*)
let rec discards_ambiguous_type ~(context : context) (statement : Ast.Statement.t) : (bool, string) Result.t =
  match statement with
  | Located (_, inner)              -> discards_ambiguous_type ~context inner
  | Let { body_statement; _ }       -> discards_ambiguous_type ~context body_statement
  | Call (function_identifier, _)   -> context.result_type_is_ambiguous function_identifier
  | Expression _ | Match _ | Seq _ | ReadRegister _ | WriteRegister _ | AssignVariable _
  | DestructureRecord _ | Cast _ | Fail _ | Unconstrained _ | Specialize _ | Throw _ | Try _ -> Ok false


(*
   A statement, with the compile-time integers in scope (see Ast.CompileTimeIntegers): a function body
   starts with none. Each call is classified with the scope where it is (see of_call); a let binds its binder in its body (see
   Ast.CompileTimeIntegers.of_let_binder), and pattern variables are unknown (bind_unknown). The same rules
   as Ast.CompileTimeIntegers.calls_of_body.

   It also decides:
   - a let that only names the value a match matches on disappears: the match is on the bound statement
     (see Ast.InlinedScrutinee);
   - a match on unit is its only case;
   - a sequence whose discarded value has a type that nothing determines gives it the type unit;
   - a cast is left out, with a warning.
*)
(*
   A branch that Sail's flow typing specialises, with what Rocq decides and casts there (see
   Ast.Specialization). For f(n : int('n), v : bits('n)) -> bits('n), the then-branch of if n == 8 becomes

     match PeanoNat.Nat.eq_dec kid__n 8 with
     | left Heq_kid__n => let v : bits(8) = cast v in              the variables cast to the substituted type
                          let ж_specialized : bits(8) = <body> in
                          cast back ж_specialized                  the result cast back to the result type
     | right _         => fail "unreachable: ..."
     end

   with the facts, if any, decided inside the equalities. The body is already translated.
*)
let of_specialization
    ~(context        : context              )
    ~(result_type    : Ast.Type.t           )
    (specialization  : Ast.Specialization.t )
    (body            : Stm.t                ) : Stm.t
  =
  let cast ~(backwards : bool) (cast : Ast.Specialization.cast) (variable : Identifier.t) : Exp.t =
    let steps : Exp.cast_step list =
      List.map cast.steps ~f:(fun (step : Ast.Specialization.step) : Exp.cast_step -> { variable = step.variable; family = of_type ~context step.family })
    in
    Cast { steps; backwards; operand = Variable variable }
  in
  let body : Stm.t =
    match specialization.result with
    | None             -> body
    | Some result_cast -> begin
        let binder = Identifier.mk "ж_specialized"
        in
        Let { binder; typ = of_type ~context result_cast.substituted; bound = body; body = Expression (cast ~backwards:true result_cast binder) }
      end
  in
  let body : Stm.t =
    List.fold_right specialization.rebinds ~init:body ~f:(fun (identifier, rebind_cast) body : Stm.t ->
        Let { binder = identifier; typ = of_type ~context rebind_cast.substituted; bound = Expression (cast ~backwards:false rebind_cast identifier); body }
      )
  in
  let otherwise : Stm.t =
    Fail { typ = of_type ~context result_type; message = specialization.failure_message }
  in
  let body : Stm.t =
    match specialization.facts with
    | []     -> body
    | _ :: _ -> DecideFacts { facts = specialization.facts; when_true = body; otherwise }
  in
  List.fold_right specialization.equalities ~init:body ~f:(fun (variable, value) when_equal : Stm.t ->
      DecideEquality { variable; value; when_equal; otherwise }
    )


let rec of_statement
    ~(context   : context                         )
    ~(scope     : Ast.CompileTimeIntegers.scope   )
    (statement  : Ast.Statement.t                 ) : Stm.t
  =
  let translate ?(scope : Ast.CompileTimeIntegers.scope = scope) (statement : Ast.Statement.t) : Stm.t =
    of_statement ~context ~scope statement
  in
  match statement with
  | Expression expression -> Expression (of_expression ~context expression)
  | Call (function_identifier, arguments) -> of_call ~context ~scope function_identifier arguments
  | Let { binder; binding_statement_type; binding_statement; body_statement } -> begin
      (* the bound statement is in the enclosing scope *)
      let bound = translate binding_statement
      in
      match Ast.InlinedScrutinee.of_let ~binder ~binding_statement_type ~body_statement with
      | Some match_pattern -> of_match ~context ~scope ~matched:(Some bound) match_pattern
      | None -> begin
          let value = Ast.CompileTimeIntegers.of_let_binder ~scope ~top_level:context.top_level_integers ~binder ~binding_statement ~body_statement
          in
          (* the body sees the binder, even when its value is unknown: it hides an outer binding of the same name *)
          let body = translate ~scope:(Identifier.Map.set scope ~key:binder ~data:value) body_statement
          in
          Let { binder; typ = of_type ~context binding_statement_type; bound; body }
        end
    end
  | Match match_pattern -> of_match ~context ~scope ~matched:None match_pattern
  | Seq (left_statement, right_statement) -> begin
      let left  = translate left_statement
      and right = translate right_statement
      in
      match discards_ambiguous_type ~context left_statement with
      | Ok true       -> Sequence { left; right; discarded_type = Some Unit }
      | Ok false      -> Sequence { left; right; discarded_type = None }
      | Error message -> Failure message
    end
  | ReadRegister register_identifier -> ReadRegister register_identifier
  | WriteRegister { register_identifier; written_value } -> WriteRegister { register_identifier; written_value }
  | AssignVariable { variable_identifier; assigned_value } -> Assign { variable_identifier; assigned_value = translate assigned_value }
  | DestructureRecord { record_type_identifier; field_identifiers; binders; destructured_record; body } -> begin
      match context.record_parameters record_type_identifier with
      | Error message   -> Failure message
      | Ok parameters   -> begin
          let record = translate destructured_record
          and body   = translate ~scope:(Ast.CompileTimeIntegers.bind_unknown scope binders) body
          in
          MatchRecord { record; tag = { type_identifier = record_type_identifier; parameters }; bindings = List.zip_exn field_identifiers binders; body }
        end
    end
  | Cast (inner, _target_type) -> begin
      Logging.warning [%here] @@ lazy (PP.string "Ignored cast");
      translate inner
    end
  | Fail (typ, message) -> Fail { typ = of_type ~context typ; message }
  | Unconstrained typ -> Unconstrained (of_type ~context typ)
  | Specialize { equalities; facts; rebinds; result_type; body } -> begin
      (* a size variable is decided in Rocq only if it is a parameter of the function (see Ast.TypeLevelParameters) *)
      let is_parameter (identifier : Identifier.t) : bool =
        match context.bound_type_level_identifiers with
        | None       -> false
        | Some bound -> Identifier.Set.mem bound identifier
      in
      let specialization : Ast.Specialization.t =
        Ast.Specialization.of_branch ~is_parameter ~equalities ~facts ~rebinds ~result_type
      in
      of_specialization ~context ~result_type specialization (translate body)
    end
  | Located (location, inner) -> Located { location; statement = translate inner }
  (* SailToNanosail.Exceptions replaces them before the translation *)
  | Throw _ -> Failure "throw left in a translated function"
  | Try _   -> Failure "try left in a translated function"


(* A match, on the given statement (see Ast.InlinedScrutinee), or on its matched variable if None *)
and of_match
    ~(context       : context                      )
    ~(scope         : Ast.CompileTimeIntegers.scope)
    ~(matched       : Stm.t option                 )
    (match_pattern  : Ast.Statement.match_pattern  ) : Stm.t
  =
  let translate ?(binders : Identifier.t list = []) (statement : Ast.Statement.t) : Stm.t =
    of_statement ~context ~scope:(Ast.CompileTimeIntegers.bind_unknown scope binders) statement
  in
  let matched : Stm.t =
    match matched with
    | Some statement -> statement
    | None           -> Expression (Variable (Ast.InlinedScrutinee.matched_variable match_pattern))
  in
  match match_pattern with
  | MatchList { when_nil; when_cons = (head, tail, when_cons); _ } -> begin
      MatchList { matched; when_nil = translate when_nil; head; tail; when_cons = translate ~binders:[ head; tail ] when_cons }
    end
  | MatchProduct { id_fst; id_snd; body; _ } -> MatchProduct { matched; first = id_fst; second = id_snd; body = translate ~binders:[ id_fst; id_snd ] body }
  | MatchTuple { binders; body; _ } -> begin
      let binders = List.map binders ~f:fst
      in
      MatchTuple { matched; binders; body = translate ~binders body }
    end
  | MatchBool { when_true; when_false; _ } -> If { condition = matched; when_true = translate when_true; when_false = translate when_false }
  | MatchEnum { matched_type; cases; _ } -> begin
      if
        Identifier.equal matched_type (Identifier.mk "unit")
      then
        (* a match on unit is its only case; Ast.InlinedScrutinee never gives it a statement to match on *)
        match Identifier.Map.data cases with
        | [ clause ] -> translate clause
        | _          -> Failure "expected exactly one case for unit-typed matches"
      else
        MatchEnum { matched; enum_identifier = matched_type; cases = List.map (Identifier.Map.to_alist cases) ~f:(fun (constructor, clause) -> (constructor, translate clause)) }
    end
  | MatchVariant { matched_type; cases; _ } -> begin
      match context.union_parameters matched_type with
      | Error message -> Failure message
      | Ok parameters -> begin
          let cases =
            List.map (Identifier.Map.to_alist cases) ~f:(fun (constructor, (binders, clause)) -> (constructor, binders, translate ~binders clause))
          in
          MatchUnion { matched; tag = { type_identifier = matched_type; parameters }; cases }
        end
    end
  | MatchSum { when_left = (left_binder, when_left); when_right = (right_binder, when_right); _ } -> begin
      MatchSum {
        matched;
        left_binder;
        when_left  = translate ~binders:[ left_binder ] when_left;
        right_binder;
        when_right = translate ~binders:[ right_binder ] when_right;
      }
    end

(*
   The translation of a nanosail program into the muSail IR (of_program): its types, values, registers,
   type definitions, functions and foreign functions.

   It decides what muSail construct each part becomes; Rocq prints the result. What it needs
   to know about the program is passed in (see context, computed once by context_of_program); the modules
   beside this one (BuiltinCalls, Sizes, ...) decide for it, each about one kind of construct.
*)
open ExtBase


(* The muSail IR that the translation builds *)
module Ty        = Ast.Ty
module Val       = Ast.Val
module Exp       = Ast.Exp
module Stm       = Ast.Stm
module Fun       = Ast.Fun
module Foreign   = Ast.Foreign
module Reg       = Ast.Reg
module TypeDef   = Ast.TypeDef
module EqDecPlan = Ast.EqDecPlan
module Program   = Ast.Program

(* The modules that decide for the translation, exported for the unit tests *)
module Bitvector           = Bitvector
module BuiltinCalls        = BuiltinCalls
module CompileTimeIntegers = CompileTimeIntegers
module CompileTimeStrings  = CompileTimeStrings
module ForeignCalls        = ForeignCalls
module InlinedScrutinee    = InlinedScrutinee
module NamedSizeArguments  = NamedSizeArguments
module Signatures          = Signatures
module Sizes               = Sizes
module Specialization      = Specialization
module ValueNames          = ValueNames
module Vocabulary          = Vocabulary


(* What the translation needs to know about the program *)
type context = {
  (* the Rocq names of the top-level values (see ValueNames) *)
  value_names      : ValueNames.t;
  (*
     The parameters of a union that is a width family (see Nanosail.Ast.TypeFamily), [] for any other union.
     Error if the program defines the union more than once.
  *)
  union_parameters : Identifier.t -> (Identifier.t list, string) Result.t;
  (* the same for records *)
  record_parameters : Identifier.t -> (Identifier.t list, string) Result.t;
  (*
     Whether the function's result type mentions a type variable that its parameter types do not (see
     Nanosail.Ast.TypeLevelParameters.result_only_parameters). Error if the program defines the function more than once.
  *)
  result_type_is_ambiguous : Identifier.t -> (bool, string) Result.t;
  (* the program's top-level integer values (see CompileTimeIntegers) *)
  top_level_integers : CompileTimeIntegers.top_level;
  (* the program's top-level string values (see CompileTimeStrings) *)
  top_level_strings : CompileTimeStrings.top_level;
  (* the program's externs that can become foreign functions (see Nanosail.Ast.Extern) *)
  externs : Nanosail.Ast.Extern.table;
  (*
     The size variables that a call to the function passes by name (see NamedSizeArguments), given the
     type-level variables that the signature of the calling function binds; [] for a function without a
     definition. Error if the program defines the function more than once.
  *)
  named_size_arguments : bound:Identifier.Set.t option -> Identifier.t -> Nanosail.Ast.Expression.t list -> (NamedSizeArguments.t list, string) Result.t;
  (* the type-level variables that the signature of the function being translated binds; None outside a function *)
  bound_type_level_identifiers : Identifier.Set.t option;
  (* the numeric type abbreviations to inline into sizes (see Sizes.inline); None if they are not inlined *)
  inline_abbreviations : Sizes.abbreviations option;
  (* the signatures of the program's functions (see Signatures) *)
  signatures : Signatures.t;
  (* the program's numeric type abbreviations, whether or not they are inlined *)
  numeric_abbreviations : Sizes.abbreviations;
}


(* Definitions grouped by their name, so that a lookup does not walk the program *)
let group_by_name
    (name        : 'a -> Identifier.t)
    (definitions : 'a list           ) : 'a list Identifier.Map.t
  =
  Base.Map.of_alist_multi (module Identifier) @@ List.map definitions ~f:(fun definition -> (name definition, definition))


(* The one definition of the name, None if there is none *)
let unique_definition
    (definitions : 'a list Identifier.Map.t)
    (identifier  : Identifier.t            ) : ('a option, string) Result.t
  =
  match Map.find definitions identifier with
  | None
  | Some []                -> Ok None
  | Some [ definition ]    -> Ok (Some definition)
  | Some (_ :: _ :: _)     -> Error "expected exactly one matching definition"


(*
   The context of a program, outside any function (bound_type_level_identifiers is None). Each fact is
   computed once, here; the numeric type abbreviations are inlined into sizes if inline_abbreviations.
*)
let context_of_program
    ~(inline_abbreviations : bool         )
    (program               : Nanosail.Ast.Program.t) : context
  =
  let select selector =
    Nanosail.Ast.Definition.Select.(select (without_sail_definition selector) program.definitions)
  in
  let variants : Nanosail.Ast.Definition.Type.Variant.t list Identifier.Map.t =
    group_by_name (fun (definition : Nanosail.Ast.Definition.Type.Variant.t) -> definition.identifier) @@ select Nanosail.Ast.Definition.Select.(type_definition of_variant)
  and records : Nanosail.Ast.Definition.Type.Record.t list Identifier.Map.t =
    group_by_name (fun (definition : Nanosail.Ast.Definition.Type.Record.t) -> definition.identifier) @@ select Nanosail.Ast.Definition.Select.(type_definition of_record)
  and functions : Nanosail.Ast.Definition.Function.t list Identifier.Map.t =
    group_by_name (fun (definition : Nanosail.Ast.Definition.Function.t) -> definition.function_name) @@ select Nanosail.Ast.Definition.Select.function_definition
  and signatures : Signatures.t =
    Signatures.of_program program
  in
  let family_parameters (type definition)
      (definitions     : definition list Identifier.Map.t)
      (type_quantifier : definition -> Nanosail.Ast.TypeQuantifier.t)
      (identifier      : Identifier.t            ) : (Identifier.t list, string) Result.t
    =
    match unique_definition definitions identifier with
    | Ok (Some definition) -> Ok (Nanosail.Ast.TypeFamily.parameters @@ type_quantifier definition)
    | Ok None              -> Ok []
    | Error message        -> Error message
  in
  let named_size_arguments
      ~(bound     : Identifier.Set.t option)
      (identifier : Identifier.t         )
      (arguments  : Nanosail.Ast.Expression.t list) : (NamedSizeArguments.t list, string) Result.t
    =
    match unique_definition functions identifier with
    | Ok (Some definition) -> Ok (NamedSizeArguments.of_call definition (Signatures.find signatures definition) arguments ~bound)
    | Ok None              -> Ok []
    | Error message        -> Error message
  in
  let result_type_is_ambiguous (identifier : Identifier.t) : (bool, string) Result.t =
    match unique_definition functions identifier with
    | Ok (Some definition) -> begin
        let signature = Signatures.find signatures definition
        in
        Ok (not (List.is_empty (Nanosail.Ast.TypeLevelParameters.result_only_parameters definition signature)))
      end
    | Ok None              -> Ok false
    | Error message        -> Error message
  in
  let numeric_abbreviations : Sizes.abbreviations =
    Sizes.abbreviations_of_program program
  in
  {
    value_names                  = ValueNames.of_program program;
    union_parameters             = family_parameters variants (fun (definition : Nanosail.Ast.Definition.Type.Variant.t) -> definition.type_quantifier);
    record_parameters            = family_parameters records  (fun (definition : Nanosail.Ast.Definition.Type.Record.t ) -> definition.type_quantifier);
    result_type_is_ambiguous;
    top_level_integers           = CompileTimeIntegers.top_level_of_program program;
    top_level_strings            = CompileTimeStrings.top_level_of_program program;
    externs                      = Nanosail.Ast.Extern.table_of_program program;
    named_size_arguments;
    bound_type_level_identifiers = None;
    inline_abbreviations         = if inline_abbreviations then Some numeric_abbreviations else None;
    signatures;
    numeric_abbreviations;
  }


(*
   What a size becomes in Rocq (see Ty.size): with the abbreviations inlined if there are any to inline,
   and a hole if Rocq cannot express it inside the function whose signature binds bound (see Sizes).
   With type xlen : Int = 32 inlined, xlen * 2 is the size 32 * 2; in a function that does not bind 'n,
   bits('n) has a hole for its width.
*)
let decide_size
    ~(inline_abbreviations : Sizes.abbreviations option)
    ~(bound                : Identifier.Set.t option        )
    (size                  : Nanosail.Ast.Numeric.Expression.t       ) : Ty.size
  =
  let inlined : (Nanosail.Ast.Numeric.Expression.t, string) Result.t =
    match inline_abbreviations with
    | None               -> Ok size
    | Some abbreviations -> begin
        match Sizes.inline abbreviations size with
        | Ok size              -> Ok size
        | Error (Quantified _) -> Error "no support for type quantifiers yet"
        | Error (Ambiguous _)  -> Error "expected exactly one matching definition"
      end
  in
  match inlined with
  | Error message -> Failure message
  | Ok size       -> begin
      match Sizes.check ~bound size with
      | Ok ()                   -> Size (Vocabulary.numeric_expression size)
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
let of_size ~(context : context) ~(simplify : bool) (size : Nanosail.Ast.Numeric.Expression.t) : Ty.size =
  let size =
    if simplify then Nanosail.Ast.Numeric.Expression.simplify size else size
  in
  decide_size ~inline_abbreviations:context.inline_abbreviations ~bound:context.bound_type_level_identifiers size


(* A type: muSail's types are coarser than Sail's (a range is an int) and know only pairs and tuples of three or more *)
let rec of_type ~(context : context) (typ : Nanosail.Ast.Type.t) : Ty.t =
  let translate (typ : Nanosail.Ast.Type.t) : Ty.t =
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
  (* a width family (see Nanosail.Ast.TypeFamily) *)
  | Application (Record identifier, [ NumericExpression index ]) -> Record { identifier; index = Some (of_size ~context ~simplify:true index) }
  | Application (Variant identifier, [ NumericExpression index ]) -> Union { identifier; index = Some (of_size ~context ~simplify:true index) }
  | Application (constructor, arguments) -> begin
      let of_argument (argument : Nanosail.Ast.TypeArgument.t) : Ty.argument =
        match argument with
        | Type typ                     -> Type (translate typ)
        | NumericExpression expression -> Numeric (of_size ~context ~simplify:false expression)
        | Bool constraint_             -> Constraint (Vocabulary.numeric_constraint constraint_)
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


let binary_operator (operator : Nanosail.Ast.BinaryOperator.t) : Exp.binary_operator =
  match operator with
  | Plus                                  -> Plus
  | Minus                                 -> Minus
  | Times                                 -> Times
  | And                                   -> And
  | Or                                    -> Or
  | EqualTo                               -> EqualTo
  | NotEqualTo                            -> NotEqualTo
  | StandardComparison comparison         -> Comparison (Vocabulary.comparison comparison)
  | BitvectorComparison (signedness, comparison) -> BitvectorComparison (Vocabulary.signedness signedness, Vocabulary.comparison comparison)
  | Pair                                  -> Pair
  | Cons                                  -> Cons
  | Append                                -> Append


(* A value as Katamaran's Val σ (see Val) *)
let rec val_of_value (value : Nanosail.Ast.Value.t) : Val.t =
  match value with
  | Unit                                                       -> Unit
  | Bool value                                                 -> Bool value
  | Int value                                                  -> Int value
  | String value                                               -> String value
  | Bit value                                                  -> Bit value
  | Bitvector bits                                             -> Bitvector { size = List.length bits; value = Util.convert_bits_to_z bits }
  | Prod (_, _)                                                -> Hole
  | Record { type_identifier; fields }                         -> Record { type_identifier; fields = List.map fields ~f:(fun (field, value) -> (field, val_of_value value)) }
  | Enum { type_identifier = _; constructor_identifier }       -> Enum { constructor = constructor_identifier }
  | Union { type_identifier = _; constructor_identifier; fields } -> Union { constructor = constructor_identifier; fields = List.map ~f:val_of_value fields }
  | Sum { side; left_type = _; right_type = _; value }         -> Injection { side = Vocabulary.sum_side side; value = val_of_value value }


(*
   A value: the literals of muSail (exp_true, exp_int 4%Z, ...), or exp_val with the value's type for the
   others. A bitvector value cannot occur (a bitvector literal is an Expression.Bitvector): a hole.
*)
let of_value ~(context : context) (value : Nanosail.Ast.Value.t) : Exp.t =
  let with_type (value : Nanosail.Ast.Value.t) : Exp.t =
    Value { typ = of_type ~context @@ Nanosail.Ast.Value.type_of_value value; value = val_of_value value }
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


let rec of_expression ~(context : context) (expression : Nanosail.Ast.Expression.t) : Exp.t =
  let translate (expression : Nanosail.Ast.Expression.t) : Exp.t =
    of_expression ~context expression
  in
  match expression with
  | Variable (identifier, _typ) -> Variable identifier
  | TopLevelValue (identifier, typ) -> begin
      match ValueNames.rocq_name context.value_names identifier with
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
          (* the fields as one value (see Nanosail.Ast.ConstructorFields): tt, x, the pair of x and y, or the tuple of x, y, ... *)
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
      Injection { side = Vocabulary.sum_side side; other_type = of_type ~context other_type; value = translate value }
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
and of_bitvector ~(context : context) (elements : Nanosail.Ast.Expression.t list) : Exp.t =
  match Bitvector.of_elements elements with
  | Literal bits         -> bitvector_literal bits
  | Concatenation chunks -> begin
      (* the chunks, most significant first, with their width *)
      let chunks : (Exp.t * int) list =
        List.map chunks ~f:(fun (chunk : Bitvector.chunk) ->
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
   foreign function (see Nanosail.Ast.Extern), a stm_call with the callee's named size arguments otherwise.
*)
let of_plain_call ~(context : context) (function_identifier : Identifier.t) (arguments : Nanosail.Ast.Expression.t list) : Stm.t =
  let translated_arguments = List.map arguments ~f:(of_expression ~context)
  in
  match Nanosail.Ast.Extern.find context.externs function_identifier with
  | Some extern -> ForeignCall { foreign_function = extern.identifier; arguments = translated_arguments }
  | None        -> begin
      match context.named_size_arguments ~bound:context.bound_type_level_identifiers function_identifier arguments with
      | Ok named_size_arguments -> begin
          let named_size_arguments : Stm.named_size_argument list =
            List.map named_size_arguments ~f:(fun ({ parameter; size; divided_by } : NamedSizeArguments.t) : Stm.named_size_argument ->
                { parameter; size = of_size ~context ~simplify:false size; divided_by }
              )
          in
          Call { callee = { name = function_identifier; named_size_arguments }; arguments = translated_arguments }
        end
      | Error message           -> Failure message
    end


(* The muSail operators of the builtins' operators *)
let unary_operator (operator : BuiltinCalls.unary_operator) : Exp.unary_operator =
  match operator with
  | Not          -> Not
  | BitvectorNot -> BitvectorNot
  | Signed       -> Signed
  | Unsigned     -> Unsigned


let builtin_binary_operator (operator : BuiltinCalls.binary_operator) : Exp.binary_operator =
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
   A call to a builtin, as BuiltinCalls classified it, with the call's arguments: muSail's operators,
   a literal, an assertion, a call or a hole. For example,

     sail_zero_extend(v, 32)       is   exp_unop (uop.zext (n := 32)) v
     sail_shiftleft(v, 3)          is   exp_binop bop.shiftl v [bv 2 3]
     bitvector_concat(x, y)        is   exp_binop (bop.bvapp _ <width of y> <width of x>) y x
*)
let of_builtin ~(context : context) (arguments : Nanosail.Ast.Expression.t list) (builtin : BuiltinCalls.t) : Stm.t =
  let translate (expression : Nanosail.Ast.Expression.t) : Exp.t =
    of_expression ~context expression
  in
  let unary (operator : Exp.unary_operator) (operand : Nanosail.Ast.Expression.t) : Stm.t =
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
  (* the integer as a bitvector of the width of the bitvector (see BuiltinCalls.integer_operand) *)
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
      let width (width : BuiltinCalls.operand_width) : Exp.width =
        match width with
        | ConstantWidth width -> Constant width
        | SymbolicWidth width -> Size (of_size ~context ~simplify:false width)
        | NotABitvector       -> Unknown { message = "expected a bitvector type" }
      in
      binary (BitvectorAppend { low_width = width right_width; high_width = width left_width }) (translate right) (translate left)
    end


(*
   A call, with the compile-time integers in scope where it is: a builtin that BuiltinCalls classifies
   given what is known at compile time (see ForeignCalls.classify), or a call. With

     val sail_zero_extend = pure "zero_extend" : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m)

   the call in

     let m = 8 in sail_zero_extend(v, m)       is a builtin, uop.zext, and in
     sail_zero_extend(v, m)                    with m a parameter, a foreign call.
*)
let of_call
    ~(context            : context                      )
    ~(scope              : CompileTimeIntegers.scope)
    (function_identifier : Identifier.t                 )
    (arguments           : Nanosail.Ast.Expression.t list        ) : Stm.t
  =
  let known_integer (expression : Nanosail.Ast.Expression.t) : Z.t option =
    CompileTimeIntegers.of_expression ~scope ~top_level:context.top_level_integers expression
  and known_string (expression : Nanosail.Ast.Expression.t) : string option =
    CompileTimeStrings.of_expression ~top_level:context.top_level_strings expression
  in
  match ForeignCalls.classify ~externs:context.externs ~known_integer ~known_string function_identifier arguments with
  | Error message     -> Failure message
  | Ok None           -> of_plain_call ~context function_identifier arguments
  | Ok (Some builtin) -> of_builtin ~context arguments builtin


(*
   Whether the value of the statement, which a sequence discards, has a type that nothing determines: a call
   to a function whose result type is ambiguous (see context), possibly after lets that compute its
   arguments, as in

     internal_error(__FILE__, __LINE__, "..." ^ BitStr(s)); ...
*)
let rec discards_ambiguous_type ~(context : context) (statement : Nanosail.Ast.Statement.t) : (bool, string) Result.t =
  match statement with
  | Located (_, inner)              -> discards_ambiguous_type ~context inner
  | Let { body_statement; _ }       -> discards_ambiguous_type ~context body_statement
  | Call (function_identifier, _)   -> context.result_type_is_ambiguous function_identifier
  | Expression _ | Match _ | Seq _ | ReadRegister _ | WriteRegister _ | AssignVariable _
  | DestructureRecord _ | Cast _ | Fail _ | Unconstrained _ | Specialize _ | Throw _ | Try _ -> Ok false


(*
   A statement, with the compile-time integers in scope (see CompileTimeIntegers): a function body
   starts with none. Each call is classified with the scope where it is (see of_call): a let binds its
   binder in its body (see CompileTimeIntegers.of_let_binder), and pattern variables and the
   variables of a record destructuring are unknown (bind_unknown).

   It also decides:
   - a let that only names the value a match matches on disappears: the match is on the bound statement
     (see InlinedScrutinee);
   - a match on unit is its only case;
   - a sequence whose discarded value has a type that nothing determines gives it the type unit;
   - a cast is left out, with a warning.
*)
(*
   A branch that Sail's flow typing specialises, with what Rocq decides and casts there (see
   Specialization). For f(n : int('n), v : bits('n)) -> bits('n), the then-branch of if n == 8 becomes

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
    ~(result_type    : Nanosail.Ast.Type.t           )
    (specialization  : Specialization.t )
    (body            : Stm.t                ) : Stm.t
  =
  let cast ~(backwards : bool) (cast : Specialization.cast) (variable : Identifier.t) : Exp.t =
    let steps : Exp.cast_step list =
      List.map cast.steps ~f:(fun (step : Specialization.step) : Exp.cast_step -> { variable = step.variable; family = of_type ~context step.family })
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
    | _ :: _ -> DecideFacts { facts = List.map ~f:Vocabulary.numeric_constraint specialization.facts; when_true = body; otherwise }
  in
  List.fold_right specialization.equalities ~init:body ~f:(fun (variable, value) when_equal : Stm.t ->
      DecideEquality { variable; value; when_equal; otherwise }
    )


let rec of_statement
    ~(context   : context                         )
    ~(scope     : CompileTimeIntegers.scope   )
    (statement  : Nanosail.Ast.Statement.t                 ) : Stm.t
  =
  let translate ?(scope : CompileTimeIntegers.scope = scope) (statement : Nanosail.Ast.Statement.t) : Stm.t =
    of_statement ~context ~scope statement
  in
  match statement with
  | Expression expression -> Expression (of_expression ~context expression)
  | Call (function_identifier, arguments) -> of_call ~context ~scope function_identifier arguments
  | Let { binder; binding_statement_type; binding_statement; body_statement } -> begin
      (* the bound statement is in the enclosing scope *)
      let bound = translate binding_statement
      in
      match InlinedScrutinee.of_let ~binder ~binding_statement_type ~body_statement with
      | Some match_pattern -> of_match ~context ~scope ~matched:(Some bound) match_pattern
      | None -> begin
          let value = CompileTimeIntegers.of_let_binder ~scope ~top_level:context.top_level_integers ~binder ~binding_statement ~body_statement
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
          and body   = translate ~scope:(CompileTimeIntegers.bind_unknown scope binders) body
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
      (* a size variable is decided in Rocq only if it is a parameter of the function (see Nanosail.Ast.TypeLevelParameters) *)
      let is_parameter (identifier : Identifier.t) : bool =
        match context.bound_type_level_identifiers with
        | None       -> false
        | Some bound -> Identifier.Set.mem bound identifier
      in
      let specialization : Specialization.t =
        Specialization.of_branch ~is_parameter ~equalities ~facts ~rebinds ~result_type
      in
      of_specialization ~context ~result_type specialization (translate body)
    end
  | Located (location, inner) -> Located { location; statement = translate inner }
  (* SailToNanosail.Exceptions replaces them before the translation *)
  | Throw _ -> Failure "throw left in a translated function"
  | Try _   -> Failure "try left in a translated function"


(* A match, on the given statement (see InlinedScrutinee), or on its matched variable if None *)
and of_match
    ~(context       : context                      )
    ~(scope         : CompileTimeIntegers.scope)
    ~(matched       : Stm.t option                 )
    (match_pattern  : Nanosail.Ast.Statement.match_pattern  ) : Stm.t
  =
  let translate ?(binders : Identifier.t list = []) (statement : Nanosail.Ast.Statement.t) : Stm.t =
    of_statement ~context ~scope:(CompileTimeIntegers.bind_unknown scope binders) statement
  in
  let matched : Stm.t =
    match matched with
    | Some statement -> statement
    | None           -> Expression (Variable (InlinedScrutinee.matched_variable match_pattern))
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
        (* a match on unit is its only case; InlinedScrutinee never gives it a statement to match on *)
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


(*
   The declaration of a function (a Fun constructor), with its types decided in the context: outside any
   function for the Fun constructors, inside the function for its definition (see of_function_instance).
*)
let of_function_declaration
    ~(context            : context                  )
    (function_definition : Nanosail.Ast.Definition.Function.t) : Fun.declaration
  =
  {
    identifier  = function_definition.function_name;
    signature   = Vocabulary.signature @@ Signatures.find context.signatures function_definition;
    parameters  = List.map function_definition.function_type.parameters ~f:(fun (identifier, typ) -> (identifier, of_type ~context typ));
    result_type = of_type ~context function_definition.function_type.return_type;
  }


(* The context inside the function: with the size variables of its signature bound *)
let inside_function
    ~(context            : context                  )
    (function_definition : Nanosail.Ast.Definition.Function.t) : context
  =
  let signature = Signatures.find context.signatures function_definition
  in
  { context with bound_type_level_identifiers = Some (Identifier.Set.of_list @@ List.map ~f:fst signature.parameters) }


(*
   One concrete instance of a function (see Nanosail.Ast.Definition.Function.concrete_instances) with its type
   constraint, if it has one; sail_definition is the Sail definition of the function.
*)
let of_function_instance
    ~(context         : context                                                               )
    ~(sail_definition : Sail.sail_definition                                                  )
    (instance         : Nanosail.Ast.Definition.Function.t                                             )
    (type_constraint  : (Sail.sail_definition * Nanosail.Ast.Definition.TopLevelTypeConstraint.t) option) : Fun.definition
  =
  let context = inside_function ~context instance
  in
  {
    declaration = of_function_declaration ~context instance;
    body        = of_statement ~context ~scope:Identifier.Map.empty instance.function_body;
    originals   = List.append (Option.to_list @@ Option.map type_constraint ~f:fst) [ sail_definition ];
    ast_dump    = lazy begin
        List.append
          (Option.to_list @@ Option.map type_constraint ~f:(fun (_, constraint_) -> ("Top Level Type Constraint", Nanosail.Ast.Definition.TopLevelTypeConstraint.to_fexpr constraint_)))
          [ ("AST", Nanosail.Ast.Definition.Function.to_fexpr instance) ]
      end;
  }


(*
   A Sail function, with the type constraints of the program (val f : ...): its own body, or those of its
   monomorphs, each with the monomorph of its type constraint
*)
let of_function
    ~(context                               : context                                                             )
    ~(top_level_type_constraint_definitions : (Sail.sail_definition * Nanosail.Ast.Definition.TopLevelTypeConstraint.t) list)
    ((sail_definition, function_definition) : Sail.sail_definition * Nanosail.Ast.Definition.Function.t                     ) : Fun.t
  =
  let type_constraint =
    Nanosail.Ast.Definition.TopLevelTypeConstraint.find_for_function function_definition.function_name top_level_type_constraint_definitions
  in
  {
    identifier = function_definition.function_name;
    original   = sail_definition;
    instances  =
      List.map
        (Nanosail.Ast.Definition.TopLevelTypeConstraint.for_concrete_instances function_definition type_constraint)
        ~f:(fun (instance, type_constraint) -> of_function_instance ~context ~sail_definition instance type_constraint);
  }


(* The declarations of the concrete instances of the functions, outside any function (the Fun constructors) *)
let function_declarations
    ~(context             : context                       )
    (function_definitions : Nanosail.Ast.Definition.Function.t list) : Fun.declaration list
  =
  List.map ~f:(of_function_declaration ~context) @@ List.concat_map function_definitions ~f:Nanosail.Ast.Definition.Function.concrete_instances


(* Whether some function has a hypothesis or a specialised branch (see Nanosail.Ast.TypeLevelParameters.needs_hypothesis_support) *)
let needs_hypothesis_support
    ~(context             : context                       )
    (function_definitions : Nanosail.Ast.Definition.Function.t list) : bool
  =
  Nanosail.Ast.TypeLevelParameters.needs_hypothesis_support ~signature_of:(Signatures.find context.signatures) function_definitions


(*
   The default semantics of the externs of Sail's library with a well-known meaning, by binding key
   (see Nanosail.Ast.Extern.binding_key). The terms refer to the arguments as arg1, arg2, ...; see Configuration's
   foreign-function-semantics. Some of these externs become muSail operations when their arguments allow it
   (see of_call); the semantics covers the other calls.
*)
let default_semantics (extern : Nanosail.Ast.Extern.t) : Configuration.ForeignFunctionSemantics.t =
  let given (term : string) : Configuration.ForeignFunctionSemantics.t = Given term
  in
  match Nanosail.Ast.Extern.binding_key extern with
  (* Euclidean division and modulus: 0 <= emod_int a b < |b| *)
  | "emod_int"             -> given "Z.modulo arg1 (Z.abs arg2)"
  | "ediv_int"             -> given "(Z.sgn arg2 * Z.div arg1 (Z.abs arg2))%Z"
  (* division and remainder rounding towards zero *)
  | "tdiv_int"             -> given "Z.quot arg1 arg2"
  | "tmod_int"             -> given "Z.rem arg1 arg2"
  | "pow2"                 -> given "Z.pow 2 arg1"
  | "min_int"              -> given "Z.min arg1 arg2"
  | "max_int"              -> given "Z.max arg1 arg2"
  | "abs_int"              -> given "Z.abs arg1"
  | "length"               -> given "Z.of_nat (bv_width arg1)"
  | "count_leading_zeros"  -> given "(Z.of_nat (bv_width arg1) - Z.log2_up (bv.unsigned arg1 + 1))%Z"
  | "count_trailing_zeros" -> given "(if bv.unsigned arg1 =? 0 then Z.of_nat (bv_width arg1) else Z.log2 (Z.land (bv.unsigned arg1) (- bv.unsigned arg1)))%Z"
  (* shifts by an integer amount *)
  | "shiftl"               -> given "bv.of_Z (Z.shiftl (bv.unsigned arg1) arg2)"
  | "shiftr"               -> given "bv.of_Z (Z.shiftr (bv.unsigned arg1) arg2)"
  (* get_slice_int(len, n, start): bits start + len - 1 down to start of n *)
  | "get_slice_int"        -> given "bv.of_Z (Z.shiftr arg2 arg3)"
  (* truncate(v, n), truncateLSB(v, n): the n least, respectively most, significant bits of v *)
  | "zeros"                -> given "bv.zero"
  | "sail_truncate"        -> given "bv.of_Z (bv.unsigned arg1)"
  | "sail_truncateLSB"     -> given "bv.of_Z (Z.shiftr (bv.unsigned arg1) (Z.of_nat (bv_width arg1) - arg2))"
  | "zero_extend"          -> given "bv.of_Z (bv.unsigned arg1)"
  | "sign_extend"          -> given "bv.of_Z (bv.signed arg1)"
  (* vector_subrange(v, hi, lo): bits hi down to lo; vector_update_subrange(v, hi, lo, x): v with them replaced by x;
     vector_update(v, i, b): v with bit i replaced by b. Calls with run-time indices only (see of_call) *)
  | "vector_subrange"        -> given "bv.of_Z (Z.shiftr (bv.unsigned arg1) arg3)"
  | "vector_update_subrange" -> given "bv.of_Z (Z.lor (Z.land (bv.unsigned arg1) (Z.lnot (Z.shiftl (Z.ones (Z.of_nat (bv_width arg4))) arg3))) (Z.shiftl (bv.unsigned arg4) arg3))"
  | "vector_update"          -> given "bv.of_Z (Z.lor (Z.land (bv.unsigned arg1) (Z.lnot (Z.shiftl 1 arg2))) (Z.shiftl (bv.unsigned arg3) arg2))"
  | "vector_access"        -> begin
      (* the result is a bit, i.e., a bitvector(1) *)
      match extern.parameter_types with
      | Bitvector _ :: _ -> given "bv.of_Z (Z.shiftr (bv.unsigned arg1) arg2)"
      | _                -> Unconstrained
    end
  | _ -> Unconstrained


(* A foreign function, from its extern: the semantics is the configuration's, or else the default *)
let of_extern
    ~(context : context     )
    (extern   : Nanosail.Ast.Extern.t) : Foreign.t
  =
  {
    identifier          = extern.identifier;
    implicit_parameters = List.map ~f:Vocabulary.parameter @@ Nanosail.Ast.TypeLevelParameters.of_types (List.append extern.parameter_types [ extern.result_type ]);
    parameter_types     = List.map ~f:(of_type ~context) extern.parameter_types;
    result_type         = of_type ~context extern.result_type;
    pure                = extern.pure;
    semantics           = begin
      match Configuration.foreign_function_semantics_for extern.sail_name with
      | Some semantics -> semantics
      | None           -> default_semantics extern
    end;
  }


(*
   The foreign functions that translated function bodies call (their Stm.ForeignCall nodes), in the order
   of the externs' Sail definitions: FunDeclKit gives each a FunX constructor and ForeignKit its semantics.
*)
let foreign_functions
    ~(context : context    )
    (bodies   : Stm.t list) : Foreign.t list
  =
  let used : Identifier.Set.t =
    Identifier.Set.of_list @@ List.concat_map ~f:Stm.foreign_functions bodies
  in
  Nanosail.Ast.Extern.among context.externs used
  |> List.map ~f:(of_extern ~context)


(*
   The Rocq definition of a top-level value (a Sail let); Error if its Rocq name is ambiguous
   (see ValueNames.rocq_name)
*)
let of_value_definition
    ~(context         : context                )
    (value_definition : Nanosail.Ast.Definition.Value.t ) : (Val.definition, string) Result.t
  =
  match ValueNames.rocq_name context.value_names value_definition.identifier with
  | Error (AmbiguousName _) -> Error "expected exactly one matching definition"
  | Ok identifier           -> begin
      Ok {
        identifier;
        typ   = of_type ~context @@ Nanosail.Ast.Value.type_of_value value_definition.value;
        value = val_of_value value_definition.value;
      }
    end


(* A register, with its type and initial value *)
let of_register
    ~(context            : context                 )
    (register_definition : Nanosail.Ast.Definition.Register.t) : Reg.t
  =
  {
    identifier    = register_definition.identifier;
    typ           = of_type ~context register_definition.typ;
    initial_value = begin
      match register_definition.initial_value with
      | NoneSpecified    -> NoneSpecified
      | Specified value  -> Specified (val_of_value value)
      | RawSpecified raw -> RawSpecified raw
    end;
  }


(* A type definition, outside any function: the types of its fields, constructors and aliases translated *)
let of_type_definition
    ~(context        : context              )
    (type_definition : Nanosail.Ast.Definition.Type.t) : TypeDef.t
  =
  let translate (typ : Nanosail.Ast.Type.t) : Ty.t =
    of_type ~context typ
  in
  let quantifier : Nanosail.Ast.TypeQuantifier.t -> Ast.TypeQuantifier.t =
    Vocabulary.type_quantifier
  in
  match type_definition with
  | Abbreviation { identifier; abbreviation } -> begin
      let abbreviation : TypeDef.Abbreviation.type_abbreviation =
        match abbreviation with
        | NumericExpression (type_quantifier, expression) -> NumericExpression (quantifier type_quantifier, of_size ~context ~simplify:false expression)
        | NumericConstraint (type_quantifier, constraint_) -> NumericConstraint (quantifier type_quantifier, Vocabulary.numeric_constraint constraint_)
        | Alias (type_quantifier, typ)                     -> Alias (quantifier type_quantifier, translate typ)
      in
      Abbreviation { identifier; abbreviation }
    end
  | Variant { identifier; type_quantifier; constructors } -> begin
      Variant {
        identifier;
        type_quantifier   = quantifier type_quantifier;
        family_parameters = Nanosail.Ast.TypeFamily.parameters type_quantifier;
        constructors      = List.map constructors ~f:(fun (constructor, field_types) -> (constructor, List.map ~f:translate field_types));
      }
    end
  | Sum { identifier; type_quantifier; left; right } -> begin
      let of_constructor (constructor : Nanosail.Ast.Definition.Type.Sum.constructor) : TypeDef.Sum.constructor =
        { constructor_identifier = constructor.constructor_identifier; field_type = translate constructor.field_type }
      in
      Sum { identifier; type_quantifier = quantifier type_quantifier; left = of_constructor left; right = of_constructor right }
    end
  | Enum { identifier; cases } -> Enum { identifier; cases }
  | Record { identifier; type_quantifier; fields } -> begin
      Record {
        identifier;
        type_quantifier   = quantifier type_quantifier;
        family_parameters = Nanosail.Ast.TypeFamily.parameters type_quantifier;
        fields            = List.map fields ~f:(fun (field, typ) -> (field, translate typ));
      }
    end


(* A definition nanosail could not translate, as the generated code lists it *)
let untranslated_definition (untranslated : Nanosail.Ast.Definition.Untranslated.t) : Ast.Untranslated.t =
  {
    filename      = untranslated.filename;
    line_number   = untranslated.line_number;
    sail_location = untranslated.sail_location;
    message       = untranslated.message;
  }


(*
   A whole program (see Program). inline_abbreviations says whether the numeric type abbreviations are
   inlined into sizes (the configuration's inline-definitions-in-notations).
*)
let of_program
    ~(inline_abbreviations : bool         )
    (program               : Nanosail.Ast.Program.t) : Program.t
  =
  let context = context_of_program ~inline_abbreviations program
  in
  let select selector =
    Nanosail.Ast.Definition.Select.select selector program.definitions
  in
  let function_definitions : (Sail.sail_definition * Nanosail.Ast.Definition.Function.t) list =
    select Nanosail.Ast.Definition.Select.(with_sail_definition function_definition)
  and top_level_type_constraint_definitions : (Sail.sail_definition * Nanosail.Ast.Definition.TopLevelTypeConstraint.t) list =
    select Nanosail.Ast.Definition.Select.(with_sail_definition top_level_type_constraint_definition)
  in
  let nanosail_functions : Nanosail.Ast.Definition.Function.t list =
    List.map ~f:snd function_definitions
  and functions : (Sail.sail_definition * Fun.t) list =
    List.map function_definitions ~f:(fun ((sail_definition, _) as definition) ->
        (sail_definition, of_function ~context ~top_level_type_constraint_definitions definition))
  in
  {
    type_definitions           = List.map (select Nanosail.Ast.Definition.Select.(with_sail_definition @@ type_definition of_anything)) ~f:(fun (sail_definition, type_definition) ->
        (sail_definition, of_type_definition ~context type_definition));
    registers                  = List.map ~f:(of_register ~context) @@ select Nanosail.Ast.Definition.Select.(without_sail_definition register_definition);
    value_definitions          = List.map ~f:(of_value_definition ~context) @@ select Nanosail.Ast.Definition.Select.(without_sail_definition value_definition);
    functions;
    declarations               = function_declarations ~context nanosail_functions;
    foreign_functions          = begin
      (* a polymorphic function has one body per monomorph (see Nanosail.Ast.Definition.Function.concrete_instances) *)
      List.concat_map functions ~f:(fun (_, (function_ : Fun.t)) -> List.map function_.instances ~f:(fun (instance : Fun.definition) -> instance.body))
      |> foreign_functions ~context
    end;
    needs_hypothesis_support   = needs_hypothesis_support ~context nanosail_functions;
    specialised_functions      = Nanosail.Ast.TypeLevelParameters.specialised_functions ~signature_of:(Signatures.find context.signatures) nanosail_functions;
    polymorphic_argument_types = List.map (Identifier.Map.to_alist program.polymorphic_argtypes) ~f:(fun (identifier, argument_types_list) ->
        (identifier, List.map argument_types_list ~f:(List.map ~f:(of_type ~context))));
    ignored_definitions        = List.map ~f:fst @@ select Nanosail.Ast.Definition.Select.(with_sail_definition ignored_definition);
    untranslated_definitions   = List.map (select Nanosail.Ast.Definition.Select.(with_sail_definition untranslated_definition)) ~f:(fun (sail_definition, untranslated) ->
        (sail_definition, untranslated_definition untranslated));
  }

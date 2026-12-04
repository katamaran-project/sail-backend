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
let of_value (value : Ast.Value.t) : Exp.t =
  let with_type (value : Ast.Value.t) : Exp.t =
    Value { typ = Ast.Value.type_of_value value; value }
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
      | Ok rocq_name            -> TopLevelValue { typ; rocq_name }
      | Error (AmbiguousName _) -> Failure "expected exactly one matching definition"
    end
  | Value value                      -> of_value value
  | UnaryOperation (Neg, operand)    -> Negation (translate operand)
  | UnaryOperation (Not, operand)    -> Not (translate operand)
  | BinaryOperation (operator, left, right) -> BinaryOperation { operator = binary_operator operator; left = translate left; right = translate right }
  | List elements                    -> List (List.map elements ~f:translate)
  | Tuple elements                   -> Tuple (List.map elements ~f:translate)
  (* a record family's indices are simplified: (Rs 8), not (Rs (2 * 4)) *)
  | Record { type_identifier; indices; fields } -> Record { type_identifier; indices = List.map indices ~f:Ast.Numeric.Expression.simplify; fields }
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
      Injection { side; other_type; value = translate value }
    end
  | Bitvector elements -> of_bitvector ~context elements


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
  | Literal bits         -> BitvectorLiteral bits
  | Concatenation chunks -> begin
      (* the chunks, most significant first, with their width *)
      let chunks : (Exp.t * int) list =
        List.map chunks ~f:(fun (chunk : Ast.Bitvector.chunk) ->
            match chunk with
            | Known bits      -> (Exp.BitvectorLiteral bits, List.length bits)
            | Element element -> (of_expression ~context element, 1)
          )
      in
      let append ((low, low_width) : Exp.t * int) ((high, high_width) : Exp.t * int) : Exp.t * int =
        (BinaryOperation { operator = BitvectorAppend { low_width; high_width }; left = low; right = high }, low_width + high_width)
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
      | Ok named_size_arguments -> Call { callee = { name = function_identifier; named_size_arguments }; arguments = translated_arguments }
      | Error message           -> Failure message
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
  | Error message                                  -> Failure message
  | Ok None                                        -> of_plain_call ~context function_identifier arguments
  | Ok (Some (ForeignCall (identifier, arguments)))
  | Ok (Some (Call (identifier, arguments)))       -> of_plain_call ~context identifier arguments
  | Ok (Some call)                                 -> Builtin { function_identifier; arguments = List.map arguments ~f:(of_expression ~context); call }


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
   - a let that only names a match's scrutinee disappears: the match is on the bound statement
     (see Ast.InlinedScrutinee);
   - a match on unit is its only case;
   - a sequence whose discarded value has a type that nothing determines gives it the type unit;
   - a cast is left out, with a warning.
*)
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
      | Some match_pattern -> of_match ~context ~scope ~scrutinee:(Some bound) match_pattern
      | None -> begin
          let value = Ast.CompileTimeIntegers.of_let_binder ~scope ~top_level:context.top_level_integers ~binder ~binding_statement ~body_statement
          in
          (* the body sees the binder, even when its value is unknown: it hides an outer binding of the same name *)
          let body = translate ~scope:(Identifier.Map.set scope ~key:binder ~data:value) body_statement
          in
          Let { binder; typ = binding_statement_type; bound; body }
        end
    end
  | Match match_pattern -> of_match ~context ~scope ~scrutinee:None match_pattern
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
  | Fail (typ, message) -> Fail { typ; message }
  | Unconstrained typ -> Unconstrained typ
  | Specialize { equalities; facts; rebinds; result_type; body } -> Specialize { equalities; facts; rebinds; result_type; body = translate body }
  | Located (location, inner) -> Located { location; statement = translate inner }
  (* SailToNanosail.Exceptions replaces them before the translation *)
  | Throw _ -> Failure "throw left in a translated function"
  | Try _   -> Failure "try left in a translated function"


(* A match, on the given scrutinee (see Ast.InlinedScrutinee), or on its matched variable if None *)
and of_match
    ~(context       : context                      )
    ~(scope         : Ast.CompileTimeIntegers.scope)
    ~(scrutinee     : Stm.t option                 )
    (match_pattern  : Ast.Statement.match_pattern  ) : Stm.t
  =
  let translate ?(binders : Identifier.t list = []) (statement : Ast.Statement.t) : Stm.t =
    of_statement ~context ~scope:(Ast.CompileTimeIntegers.bind_unknown scope binders) statement
  in
  let scrutinee : Stm.scrutinee =
    match scrutinee with
    | Some statement -> Statement statement
    | None           -> Variable (Ast.InlinedScrutinee.matched_variable match_pattern)
  in
  match match_pattern with
  | MatchList { when_nil; when_cons = (head, tail, when_cons); _ } -> begin
      MatchList { scrutinee; when_nil = translate when_nil; head; tail; when_cons = translate ~binders:[ head; tail ] when_cons }
    end
  | MatchProduct { id_fst; id_snd; body; _ } -> MatchProduct { scrutinee; first = id_fst; second = id_snd; body = translate ~binders:[ id_fst; id_snd ] body }
  | MatchTuple { binders; body; _ } -> begin
      let binders = List.map binders ~f:fst
      in
      MatchTuple { scrutinee; binders; body = translate ~binders body }
    end
  | MatchBool { when_true; when_false; _ } -> If { condition = scrutinee; when_true = translate when_true; when_false = translate when_false }
  | MatchEnum { matched_type; cases; _ } -> begin
      if
        Identifier.equal matched_type (Identifier.mk "unit")
      then
        (* a match on unit is its only case; Ast.InlinedScrutinee never gives it a scrutinee *)
        match Identifier.Map.data cases with
        | [ clause ] -> translate clause
        | _          -> Failure "expected exactly one case for unit-typed matches"
      else
        MatchEnum { scrutinee; enum_identifier = matched_type; cases = List.map (Identifier.Map.to_alist cases) ~f:(fun (constructor, clause) -> (constructor, translate clause)) }
    end
  | MatchVariant { matched_type; cases; _ } -> begin
      match context.union_parameters matched_type with
      | Error message -> Failure message
      | Ok parameters -> begin
          let cases =
            List.map (Identifier.Map.to_alist cases) ~f:(fun (constructor, (binders, clause)) -> (constructor, binders, translate ~binders clause))
          in
          MatchUnion { scrutinee; tag = { type_identifier = matched_type; parameters }; cases }
        end
    end
  | MatchSum { when_left = (left_binder, when_left); when_right = (right_binder, when_right); _ } -> begin
      MatchSum {
        scrutinee;
        left_binder;
        when_left  = translate ~binders:[ left_binder ] when_left;
        right_binder;
        when_right = translate ~binders:[ right_binder ] when_right;
      }
    end

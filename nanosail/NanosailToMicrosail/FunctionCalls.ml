open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(*
   The callee of a call to a function of the program: its name and the size variables that the call
   passes by name (see Ast.NamedSizeArguments). Decided by callee_of_call, printed by pp_callee:

     read                                  no named size arguments
     (read (kid__p := 16) (kid__n := 2))   two named size arguments
*)
type callee = {
  name                 : Ast.Identifier.t;
  named_size_arguments : Ast.NamedSizeArguments.t list;
}


(* The callee of a call to the function with the given arguments; a function without a definition passes no sizes *)
let callee_of_call
    (function_identifier : Ast.Identifier.t     )
    (arguments           : Ast.Expression.t list) : callee GC.t
  =
  let* function_definition =
    GC.lookup_definition_opt Ast.Definition.Select.(without_sail_definition @@ function_definition_named function_identifier)
  in
  match function_definition with
  | None                     -> GC.return { name = function_identifier; named_size_arguments = [] }
  | Some function_definition -> begin
      let* bound = GC.get_bound_type_level_identifiers
      in
      let* signature = GC.get_signature function_definition
      in
      GC.return {
        name                 = function_identifier;
        named_size_arguments = Ast.NamedSizeArguments.of_call function_definition signature arguments ~bound;
      }
    end


(*
   The callee as a Rocq term: its name, or the application of its name to the named size arguments.
   A size is printed with Numeric.Expression.pp, so it can be a hole.
*)
let pp_callee (callee : callee) : PP.t GC.t =
  let pp_name = Identifier.pp callee.name
  in
  let pp_named_size_argument (named_size_argument : Ast.NamedSizeArguments.t) : PP.t GC.t =
    let* pp_size = Numeric.Expression.pp named_size_argument.size
    in
    let pp_size =
      match named_size_argument.divided_by with
      | None         -> pp_size
      | Some divisor -> PP.horizontal [ PP.string "("; pp_size; PP.string " / "; PP.string (Z.to_string divisor); PP.string ")" ]
    in
    GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ Identifier.pp named_size_argument.parameter; PP.string ":="; pp_size ]
  in
  match callee.named_size_arguments with
  | []     -> GC.return pp_name
  | _ :: _ -> begin
      let* pp_named_size_arguments = GC.map callee.named_size_arguments ~f:pp_named_size_argument
      in
      GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space (pp_name :: pp_named_size_arguments)
    end


(*
   Generates function call using the syntax specified in the configuration (pretty-print-function-calls):

     (call f arg1 arg2)%exp                         if on
     stm_call f (env.snoc (env.snoc ...))           if off

   A callee with named size arguments, such as (f (kid__n := 4)), is always printed with stm_call,
   since Katamaran's call notation only accepts a name. The callee is printed after the arguments.
*)
let pp_function_call_using_configured_syntax
    (callee    : callee   )
    (arguments : PP.t list) : PP.t GC.t
  =
  let* pp_callee = pp_callee callee
  in
  match callee.named_size_arguments with
  | [] when Configuration.(get pretty_print_function_calls) -> GC.return @@ MuSail.Statement.pp_call_using_notation pp_callee arguments
  | []
  | _ :: _                                                  -> GC.return @@ MuSail.Statement.pp_call pp_callee arguments


(*
   Generates foreign call using the syntax specified in the configuration (pretty-print-function-calls):

     (foreign f arg1 arg2)%exp                      if on
     stm_foreign f (env.snoc (env.snoc ...))        if off
*)
let pp_foreign_call_using_configured_syntax
    (function_name : PP.t     )
    (arguments     : PP.t list) : PP.t
  =
  if
    Configuration.(get pretty_print_function_calls)
  then
    MuSail.Statement.pp_foreign_call_using_notation function_name arguments
  else
    MuSail.Statement.pp_foreign_call function_name arguments


(*
   If the function is an extern that can be a foreign function (see ForeignFunctions),
   the call as a foreign call: stm_foreign f args. The extern gets a constructor of FunX.
*)
let try_foreign_call
    (function_identifier : Ast.Identifier.t     )
    (arguments           : Ast.Expression.t list) : PP.t option GC.t
  =
  let* foreign_function = ForeignFunctions.find function_identifier
  in
  match foreign_function with
  | None                  -> GC.return None
  | Some foreign_function -> begin
      let* () = GC.use_foreign_function foreign_function.identifier
      in
      let* pp_arguments =
        GC.map ~f:(fun e -> GC.lift ~f:PP.(surround parens) @@ Expressions.pp_expression e) arguments
      in
      GC.return @@ Some (PP.annotate [%here] @@ pp_foreign_call_using_configured_syntax (Identifier.pp foreign_function.identifier) pp_arguments)
    end


(*
   A call that is translated as a call: a foreign call if the function is an extern, a stm_call otherwise.
*)
let translate_call
    (function_identifier : Ast.Identifier.t     )
    (arguments           : Ast.Expression.t list) : PP.t GC.t
  =
  let* foreign_call = try_foreign_call function_identifier arguments
  in
  match foreign_call with
  | Some pp_foreign_call -> GC.return pp_foreign_call
  | None                 -> begin
      let* pp_arguments =
        GC.map ~f:(fun e -> GC.lift ~f:PP.(surround parens) @@ Expressions.pp_expression e) arguments
      and* callee = callee_of_call function_identifier arguments
      in
      pp_function_call_using_configured_syntax callee pp_arguments
    end


(*
   A call that the translator cannot turn into a muSail operation: a foreign call if the function
   is an extern, a hole (NYI) otherwise.
*)
let translate_call_or_hole
    ~(message            : string               )
    (function_identifier : Ast.Identifier.t     )
    (arguments           : Ast.Expression.t list) : PP.t GC.t
  =
  let* foreign_call = try_foreign_call function_identifier arguments
  in
  match foreign_call with
  | Some pp_foreign_call -> GC.return pp_foreign_call
  | None                 -> GC.not_yet_implemented ~message [%here]


let report_incorrect_argument_count
    (original_function_name : Ast.Identifier.t )
    (expected_operand_count : int              )
    (operands               : PP.t list        ) : PP.t GC.t
  =
  let message =
    PP.string @@ Printf.sprintf
      "%s should receive %d argument(s) but instead received %d; falling back on default translation for function calls"
      (Ast.Identifier.to_string original_function_name)
      expected_operand_count
      (List.length operands)
  in
  let* annotation_index =
    GC.add_annotation message
  in
  let* translation =
    pp_function_call_using_configured_syntax { name = original_function_name; named_size_arguments = [] } operands
  in
  GC.return begin
    PP.annotate [%here] begin
      PP.(separate_horizontally ~separator:space [
          translation;
          Coq.pp_inline_comment (string @@ Int.to_string annotation_index)
        ])
    end
  end


let translate_unary_operator
    (original_function_name : Ast.Identifier.t)
    (operator               : PP.t            )
    (operands               : PP.t list       ) : PP.t GC.t
  =
  match operands with
  | [x] -> begin
      GC.pp_annotate [%here] begin
        GC.return begin
          MuSail.Statement.pp_expression begin
            Coq.pp_application
              (PP.string "exp_unop")
              [operator; x]
          end
        end
      end
    end
  | _ -> report_incorrect_argument_count original_function_name 1 operands


let translate_binary_operator_using_infix_notation
    (original_function_name : Ast.Identifier.t)
    (operator               : PP.t            )
    (operands               : PP.t list       ) : PP.t GC.t
  =
  match operands with
  | [x; y] -> begin
      GC.pp_annotate [%here] begin
        GC.return begin
          MuSail.Statement.pp_expression @@ PP.(surround parens @@ separate_horizontally ~separator:space [x; operator; y])
        end
      end
    end
  | _ -> report_incorrect_argument_count original_function_name 2 operands


let translate_binary_operator_using_function_notation
    (original_function_name : Ast.Identifier.t)
    (operator               : PP.t            )
    (operands               : PP.t list       ) : PP.t GC.t
  =
  match operands with
  | [x; y] -> begin
      GC.pp_annotate [%here] begin
        GC.return begin
          MuSail.Statement.pp_expression begin
            Coq.pp_application
              (PP.string "exp_binop")
              [operator; x; y]
          end
        end
      end
    end
  | _ -> report_incorrect_argument_count original_function_name 2 operands


let translate_binary_operator
    (original_function_name : Ast.Identifier.t       )
    ?(infix                 : PP.t option      = None)
    ?(name                  : PP.t option      = None)
    (operands               : PP.t list              ) : PP.t GC.t
  =
  match Configuration.(get pretty_print_binary_operators), infix, name with
  | true , Some infix_operator, _                      -> translate_binary_operator_using_infix_notation original_function_name infix_operator operands
  | false, Some infix_operator, None                   -> translate_binary_operator_using_infix_notation original_function_name infix_operator operands
  | _    , _                  , Some function_operator -> translate_binary_operator_using_function_notation original_function_name function_operator operands
  | _                                                  -> failwith "bug! this really shouldn't happen"


(*
  Looks for a value definition for <identifier>.
  This function expects the value to be a string; if not, it returns none.
*)
let try_lookup_string_value_bound_to (identifier : Ast.Identifier.t) : string option GC.t =
  let* program = GC.get_program
  in
  match Ast.Definition.Select.(select (value_definition_named identifier) (drop_sail_definitions program.definitions)) with
  | [ value_definition ] -> begin
      match value_definition.value with
      | String s -> GC.return @@ Some s
      | _        -> GC.return None
    end
  | _ -> GC.return None


(*
   The value of the expression if it is known at generation time (see Ast.CompileTimeIntegers),
   with the local variables currently in scope.
*)
let extract_compile_time_integer (expression : Ast.Expression.t) : Z.t option GC.t =
  let* scope     = GC.get_compile_time_integer_scope
  and* top_level = GC.get_top_level_integers
  in
  GC.return @@ Ast.CompileTimeIntegers.of_expression ~scope ~top_level expression


(*
   Checks if the expression represents a compile time known string.
   This can take the form of either a literal or a constant variable.
*)
let extract_compile_time_string (expression : Ast.Expression.t) : string option GC.t =
  match expression with
  | Value (Ast.Value.String value) -> GC.return @@ Some value
  | Variable (identifier, _typ)    -> try_lookup_string_value_bound_to identifier
  | TopLevelValue (identifier, _)  -> try_lookup_string_value_bound_to identifier
  | _                              -> GC.return None


(*
   Sail's atoms_to_singletons rewrite wraps an integer n in make_the_value(n) to
   turn it into a value of the singleton type itself('n). muSail has no counterpart
   for this, and none is needed: the wrapper does not change the value, so we
   translate a call to make_the_value as its argument.
   The same holds for size_itself_int, its inverse, which turns a value of type
   itself('n) back into an int('n) (e.g., the implicit size argument of a function).
*)
let translate_make_the_value (arguments : Ast.Expression.t list) : PP.t GC.t =
  match arguments with
  | [ argument ] -> begin
      GC.pp_annotate [%here] begin
        let* value = extract_compile_time_integer argument
        in
        match value with
        (*
           Prefer the compile time value when we know it: the argument may well be
           a top level Sail variable, which has no muSail counterpart to refer to.
        *)
        | Some value -> GC.return @@ MuSail.Statement.pp_expression @@ MuSail.Expression.pp_integer @@ MuSail.Value.pp_integer value
        | None       -> GC.lift ~f:MuSail.Statement.pp_expression @@ Expressions.pp_expression argument
      end
    end
  | _ -> begin
      let message =
        Printf.sprintf "expected make_the_value or size_itself_int to receive exactly one argument; instead got %d" (List.length arguments)
      in
      GC.fail [%here] message
    end


(*
   A builtin call as Ast.BuiltinCalls decides it, given what is known at compile time and which
   functions are externs. Error: the call cannot be translated (the wrong number of arguments).
*)
let classify_builtin_call
    (classify            : Ast.BuiltinCalls.classifier)
    (function_identifier : Ast.Identifier.t           )
    (arguments           : Ast.Expression.t list      ) : Ast.BuiltinCalls.t GC.t
  =
  let* scope     = GC.get_compile_time_integer_scope
  and* top_level = GC.get_top_level_integers
  and* externs   = GC.get_externs
  in
  let known_integer (expression : Ast.Expression.t) : Z.t option =
    Ast.CompileTimeIntegers.of_expression ~scope ~top_level expression
  and is_extern (identifier : Ast.Identifier.t) : bool =
    Option.is_some @@ Ast.Extern.find externs identifier
  in
  match classify ~known_integer ~is_extern function_identifier arguments with
  | Ok builtin_call -> GC.return builtin_call
  | Error message   -> GC.fail [%here] message


(* How a unary operator is printed: exp_unop uop.not e *)
let pp_unary_operator (operator : Ast.BuiltinCalls.unary_operator) : PP.t =
  match operator with
  | Not          -> PP.string "uop.not"
  | BitvectorNot -> PP.string "uop.bvnot"
  | Signed       -> PP.string "uop.signed"
  | Unsigned     -> PP.string "uop.unsigned"


(*
   How a binary operator can be printed: infix (e1 +ᵇ e2) and/or as a function (exp_binop bop.bvadd e1 e2).
   With both, pretty-print-binary-operators chooses (see translate_binary_operator).
*)
let binary_operator_notations (operator : Ast.BuiltinCalls.binary_operator) : PP.t option * PP.t option =
  match operator with
  | BitEquality          -> (Some MuSail.Operator.Infix.bit_equality         , None                                            )
  | BitvectorEquality    -> (Some MuSail.Operator.Infix.Bitvector.equality   , None                                            )
  | Equality             -> (Some MuSail.Operator.Infix.bool_equality        , Some MuSail.Operator.Name.bool_equality         )
  (* the infix notation of neq_bool is =, not !=; kept as it was, see docs/logic-vs-printing.md *)
  | Inequality           -> (Some MuSail.Operator.Infix.bool_equality        , Some MuSail.Operator.Name.bool_inequality       )
  | BitvectorAddition    -> (Some MuSail.Operator.Infix.Bitvector.addition   , Some MuSail.Operator.Name.bitvector_addition    )
  | BitvectorSubtraction -> (Some MuSail.Operator.Infix.Bitvector.subtraction, Some MuSail.Operator.Name.bitvector_subtraction )
  | BitvectorAnd         -> (None                                            , Some MuSail.Operator.Name.bitvector_conjunction )
  | BitvectorOr          -> (None                                            , Some MuSail.Operator.Name.bitvector_disjunction )
  | BitvectorXor         -> (None                                            , Some MuSail.Operator.Name.bitvector_xor         )
  | ShiftLeft            -> (None                                            , Some (PP.string "bop.shiftl")                   )
  | ShiftRight           -> (None                                            , Some (PP.string "bop.shiftr")                   )


let pp_binary_operation
    (function_identifier : Ast.Identifier.t                 )
    (operator            : Ast.BuiltinCalls.binary_operator )
    (operands            : PP.t list                        ) : PP.t GC.t
  =
  let infix, name = binary_operator_notations operator
  in
  translate_binary_operator function_identifier ~infix ~name operands


(*
   Prints a builtin call as Ast.BuiltinCalls decided it. pp_arguments are the arguments as translate
   printed them before classifying; operators use them, the other cases print the arguments they need.
*)
let pp_builtin_call
    (function_identifier : Ast.Identifier.t   )
    (pp_arguments        : PP.t list          )
    (builtin_call        : Ast.BuiltinCalls.t ) : PP.t GC.t
  =
  let pp_parenthesized (expression : Ast.Expression.t) : PP.t GC.t =
    GC.lift ~f:PP.(surround parens) @@ Expressions.pp_expression expression
  in
  let pp_unop (operator : PP.t) (pp_operand : PP.t) : PP.t GC.t =
    GC.return @@ MuSail.Statement.pp_expression @@ Coq.pp_application (PP.string "exp_unop") [ operator; pp_operand ]
  in
  let extension_name (signed : bool) : string =
    if signed then "sext" else "zext"
  in
  (* uop.get_slice_int converts an integer to a bitvector, modulo 2^width *)
  let pp_run_time_conversion (pp_integer : PP.t) : PP.t =
    PP.annotate [%here] begin
      Coq.pp_application
        (PP.string "exp_unop")
        [
          PP.string "uop.get_slice_int";
          PP.(surround parens) pp_integer;
        ]
    end
  in
  match builtin_call with
  | Zeros width -> begin
      GC.pp_annotate [%here] begin
        GC.return begin
          if
            Configuration.(get bitvectors_zeros_ones_as_literal)
          then
            MuSail.Statement.pp_expression @@ MuSail.Expression.pp_zero_bitvector_using_literal (Z.to_int width)
          else
            MuSail.Statement.pp_expression @@ MuSail.Expression.pp_zero_bitvector_using_function (Z.to_int width)
        end
      end
    end
  | Ones width -> begin
      GC.pp_annotate [%here] begin
        GC.return begin
          if
            Configuration.(get bitvectors_zeros_ones_as_literal)
          then
            MuSail.Statement.pp_expression @@ MuSail.Expression.pp_ones_bitvector_using_literal (Z.to_int width)
          else
            MuSail.Statement.pp_expression @@ MuSail.Expression.pp_ones_bitvector_using_function (Z.to_int width)
        end
      end
    end
  | Extend { signed; width; bitvector } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      in
      GC.pp_annotate [%here] begin
        pp_unop (PP.string @@ Printf.sprintf "(uop.%s (n := %d))" (extension_name signed) (Z.to_int width)) pp_bitvector
      end
    end
  | ExtendToUnknownWidth { signed = _; bitvector; message } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      in
      let* pp_width = GC.not_yet_implemented ~message [%here]
      in
      GC.pp_annotate [%here] begin
        pp_unop pp_width pp_bitvector
      end
    end
  | Truncate { width; bitvector } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      in
      GC.pp_annotate [%here] begin
        pp_unop (PP.string @@ Printf.sprintf "(uop.truncate %s)" (Z.to_string width)) pp_bitvector
      end
    end
  | ForeignCall (identifier, arguments) -> translate_call identifier arguments
  | Call (identifier, arguments)        -> translate_call identifier arguments
  | Unsupported { message }             -> GC.not_yet_implemented ~message [%here]
  | UnaryOperation { operator; operand = _ } -> begin
      translate_unary_operator function_identifier (pp_unary_operator operator) pp_arguments
    end
  | BinaryOperation { operator; left = _; right = _ } -> begin
      pp_binary_operation function_identifier operator pp_arguments
    end
  | WrongArgumentCount { identifier; expected } -> begin
      report_incorrect_argument_count identifier expected pp_arguments
    end
  | UnitEquality -> begin
      GC.pp_annotate [%here] begin
        GC.return @@ MuSail.Statement.pp_expression @@ MuSail.Expression.pp_true ()
      end
    end
  | Shift { operator; identifier; bitvector; amount = Known { value; width } } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      in
      let pp_amount = PP.(surround parens) @@ MuSail.Expression.pp_bitvector ~size:width ~value
      in
      GC.pp_annotate [%here] begin
        pp_binary_operation identifier operator [ pp_bitvector; pp_amount ]
      end
    end
  | Shift { operator; identifier; bitvector; amount = Converted { amount; width } } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      and* pp_width     = Numeric.Expression.pp_argument width
      and* pp_amount    = Expressions.pp_expression amount
      in
      let pp_converted_amount =
        PP.(surround parens) begin
          Coq.pp_application
            (PP.string "exp_unop")
            [
              PP.(surround parens) @@ PP.horizontal [ PP.string "uop.get_slice_int (n := "; pp_width; PP.string ")" ];
              PP.(surround parens) pp_amount;
            ]
        end
      in
      GC.pp_annotate [%here] begin
        pp_binary_operation identifier operator [ pp_bitvector; pp_converted_amount ]
      end
    end
  | BitsIntOperation { operator; bitvector; integer } -> begin
      let pp_operation (pp_bitvector : PP.t) (pp_operand : PP.t) : PP.t GC.t =
        GC.pp_annotate [%here] begin
          pp_binary_operation function_identifier operator [ PP.(surround parens) pp_bitvector; PP.(surround parens) pp_operand ]
        end
      in
      match integer with
      | KnownLiteral { value; width } -> begin
          let* pp_bitvector = Expressions.pp_expression bitvector
          in
          pp_operation pp_bitvector (MuSail.Expression.pp_bitvector ~size:width ~value)
        end
      | KnownConverted value -> begin
          let* pp_bitvector = Expressions.pp_expression bitvector
          in
          pp_operation pp_bitvector (pp_run_time_conversion @@ MuSail.Expression.pp_integer @@ MuSail.Value.pp_integer value)
        end
      | Converted integer -> begin
          let* pp_bitvector = Expressions.pp_expression bitvector
          and* pp_integer   = Expressions.pp_expression integer
          in
          pp_operation pp_bitvector (pp_run_time_conversion pp_integer)
        end
    end


(*
   Classifies and prints a builtin call (see Ast.BuiltinCalls.of_sail_name and of_extern_binding).
   sail_zeros and sail_ones print their argument's failures in the context "argument 1".
*)
let translate_builtin_call
    ?(context            : string option = None        )
    (classify            : Ast.BuiltinCalls.classifier )
    (function_identifier : Ast.Identifier.t            )
    (arguments           : Ast.Expression.t list       )
    (pp_arguments        : PP.t list                   ) : PP.t GC.t
  =
  let* builtin_call = classify_builtin_call classify function_identifier arguments
  in
  match context with
  | Some context -> GC.with_context context @@ pp_builtin_call function_identifier pp_arguments builtin_call
  | None         -> pp_builtin_call function_identifier pp_arguments builtin_call


let translate_assertion (arguments : Ast.Expression.t list) : PP.t GC.t =
  let sail_name = "sail_assert"
  in
  match arguments with
  | [ condition; error_message ] -> begin
      let* result = extract_compile_time_string error_message
      in
      match result with
      | Some error_message -> begin
          let* pp_condition = Expressions.pp_expression condition
          in
          let pp_error_message =
            MuSail.Expression.pp_string @@ Coq.pp_string error_message
          in
          GC.return @@ MuSail.Statement.pp_assert ~condition:pp_condition ~message:pp_error_message
        end
      | None -> GC.fail [%here] @@ Printf.sprintf "%s should have its second argument known at compile time" sail_name
    end
  | _ -> GC.fail [%here] @@ Printf.sprintf "expected %s to receive two arguments" sail_name


let translate_bitvector_concatenation (arguments : Ast.Expression.t list) : PP.t GC.t =
  let sail_name = "bitvector_concat"
  in
  (*
     The width as Rocq should see it: behind type abbreviations and simplified (bits(xlen - log2_cap_size)
     is bits(32 - 3) after Sail's rewrites, so 29); a width that stays symbolic is printed as in types.
  *)
  let derive_vector_length (expression : Ast.Expression.t) : PP.t GC.t =
    match Ast.Type.simplify @@ Ast.Type.strip_aliases @@ Ast.Expression.infer_type expression with
    | Bitvector (Constant n) -> GC.return @@ PP.string @@ Z.to_string n
    | Bitvector width        -> Numeric.Expression.pp_argument width
    | _                      -> GC.not_yet_implemented ~message:"expected a bitvector type" [%here]
  in
  match arguments with
  | [ bv1; bv2 ] -> begin
      let* pp_bv1        = Expressions.pp_expression bv1
      and* pp_bv2        = Expressions.pp_expression bv2
      and* pp_bv1_length = derive_vector_length bv1
      and* pp_bv2_length = derive_vector_length bv2
      in
      let binop_name =
        PP.(surround parens) begin
            Coq.pp_explicit_application
              (PP.string "bop.bvapp")
              [
                PP.string "_";
                pp_bv2_length;
                pp_bv1_length;
              ]
          end
      in
      translate_binary_operator
        (Ast.Identifier.mk sail_name)
        ~name:(Some binop_name)
        [
          PP.(surround parens) pp_bv2;
          PP.(surround parens) pp_bv1
        ]
    end
  | _ -> GC.fail [%here] @@ Printf.sprintf "%s should receive two bitvector arguments" sail_name


let translate_bitvector_slicing (arguments : Ast.Expression.t list) : PP.t GC.t =
  let sail_name = "subrange_bits"
  in
  match arguments with
  | [bitvector; first_index; second_index] -> begin
      let pp_slice
          (low_index : PP.t)
          (length    : PP.t)
          (bitvector : PP.t) : PP.t GC.t
        =
        translate_unary_operator
          (Ast.Identifier.mk sail_name)
          (
            PP.(surround parens) begin
              Coq.pp_application
                (PP.string "uop.vector_subrange")
                [ low_index; length ]
            end
          )
          [ PP.(surround parens) bitvector ]
      in
      (*
        How indices need to be interpreted depends on the order
        Here we assume that "backward slices" are not possible, i.e.,
        that the range goes from the lowest index to the highest index.
      *)
      let* pp_bitvector = Expressions.pp_expression bitvector
      and* first_index  = extract_compile_time_integer first_index
      and* second_index = extract_compile_time_integer second_index
      in
      match first_index, second_index with
      | Some first_index, Some second_index -> begin
          let first_index   = Z.to_int first_index
          and second_index  = Z.to_int second_index
          in
          let low_index     = Int.min first_index second_index
          and high_index    = Int.max first_index second_index
          in
          let length        = high_index - low_index + 1
          in
          pp_slice
            (PP.integer low_index)
            (PP.integer length   )
            pp_bitvector
        end
      | _ -> begin
          (* indices known only at run time (v[i + 7 .. i] in a loop): a foreign call, see ForeignFunctions *)
          translate_call_or_hole
            ~message:(Printf.sprintf "%s's indices should be known at compile time" sail_name)
            (Ast.Identifier.mk sail_name)
            arguments
        end
    end
  | _ -> GC.fail [%here] @@ Printf.sprintf "%s should receive three arguments" sail_name


(*
   A linear numeric expression in normal form: the sum of its variables (with their coefficients) and
   its constant, so that Sail's ('n - 1) - (0 - 1) is 'n. Returns None for an expression that is not
   linear (a product of variables, a division, ...).
*)
let normalise_linear (expression : Ast.Numeric.Expression.t) : Ast.Numeric.Expression.t option =
  let open Ast.Numeric.Expression in
  (* coefficients of the atoms (Var or Id, by name), and the constant *)
  let rec linear (expression : t) : ((t * Z.t) list * Z.t) option =
    let scale (factor : Z.t) ((terms, constant) : (t * Z.t) list * Z.t) =
      (List.map terms ~f:(fun (atom, coefficient) -> (atom, Z.mul factor coefficient)), Z.mul factor constant)
    and add ((terms_1, constant_1) : (t * Z.t) list * Z.t) ((terms_2, constant_2) : (t * Z.t) list * Z.t) =
      (terms_1 @ terms_2, Z.add constant_1 constant_2)
    in
    match expression with
    | Constant value -> Some ([], value)
    | Var _          -> Some ([ (expression, Z.one) ], Z.zero)
    | Id _           -> Some ([ (expression, Z.one) ], Z.zero)
    | Neg operand    -> Option.map (linear operand) ~f:(scale Z.minus_one)
    | PowerOf2 _     -> None
    | BinaryOperation (Add, left, right) -> Option.map2 (linear left) (linear right) ~f:add
    | BinaryOperation (Sub, left, right) -> Option.map2 (linear left) (linear right) ~f:(fun l r -> add l (scale Z.minus_one r))
    | BinaryOperation (Mul, Constant factor, operand)
    | BinaryOperation (Mul, operand, Constant factor) -> Option.map (linear operand) ~f:(scale factor)
    | BinaryOperation ((Mul | Div | Mod), _, _) -> None
  in
  match linear expression with
  | None                   -> None
  | Some (terms, constant) -> begin
      (* collect the coefficients of each atom, in order of first appearance *)
      let collected =
        List.fold terms ~init:[] ~f:(fun collected (atom, coefficient) ->
            match List.Assoc.find collected atom ~equal with
            | Some sum -> List.Assoc.add collected atom (Z.add sum coefficient) ~equal
            | None     -> collected @ [ (atom, coefficient) ]
          )
        |> List.filter ~f:(fun (_, coefficient) -> not (Z.equal coefficient Z.zero))
      in
      let term ((atom, coefficient) : t * Z.t) : t =
        if Z.equal coefficient Z.one then atom else BinaryOperation (Mul, Constant coefficient, atom)
      in
      match collected with
      | [] -> Some (Constant constant)
      | first :: rest -> begin
          let sum = List.fold rest ~init:(term first) ~f:(fun sum next -> BinaryOperation (Add, sum, term next))
          in
          if Z.equal constant Z.zero then Some sum
          else if Z.gt constant Z.zero then Some (BinaryOperation (Add, sum, Constant constant))
          else Some (BinaryOperation (Sub, sum, Constant (Z.neg constant)))
        end
    end


let translate_bitvector_update_subrange (arguments : Ast.Expression.t list) : PP.t GC.t =
  let sail_name = "update_subrange_bits"
  in
  match arguments with
  | [bitvector; first_index; second_index; new_bitvector] -> begin
      let pp_slice
          (low_index     : PP.t)
          (length        : PP.t)
          (bitvector     : PP.t)
          (new_bitvector : PP.t) : PP.t GC.t
        =
        translate_binary_operator_using_function_notation
          (Ast.Identifier.mk sail_name)
          (
            PP.(surround parens) begin
              Coq.pp_application
                (PP.string "bop.update_vector_subrange")
                [ low_index; length ]
            end
          )
          [ PP.(surround parens) bitvector; PP.(surround parens) new_bitvector ]
      in
      (*
        How indices need to be interpreted depends on the order
        Here we assume that "backward slices" are not possible, i.e.,
        that the range goes from the lowest index to the highest index.
      *)
      let* pp_bitvector = Expressions.pp_expression bitvector
      and* first_index  = extract_compile_time_integer first_index
      and* second_index = extract_compile_time_integer second_index
      and* pp_new_bitvector = Expressions.pp_expression new_bitvector
      in
      match first_index, second_index with
      | Some first_index, Some second_index -> begin
          let first_index   = Z.to_int first_index
          and second_index  = Z.to_int second_index
          in
          let low_index     = Int.min first_index second_index
          and high_index    = Int.max first_index second_index
          in
          let length        = high_index - low_index + 1
          in
          pp_slice
            (PP.integer low_index)
            (PP.integer length   )
            pp_bitvector
            pp_new_bitvector
        end
      | _ -> begin
          (*
             The high index is not known, but the low one is (the second, as Sail's order is dec):
             the length is the width of the new bitvector, bits('m - 'o + 1) in update_subrange_bits's
             signature, which may be a size variable. cheriot-sail's align_down does this:

               [bv with ('n - 1) .. 0 = zeros()]      becomes      bop.update_vector_subrange 0 kid__n

             The side condition 0 + kid__n <= kid__m follows from the function's hypothesis (sail_constraint).
          *)
          let new_bitvector_width =
            match Ast.Type.simplify @@ Ast.Type.strip_aliases @@ Ast.Expression.infer_type new_bitvector with
            | Bitvector width -> Some (Option.value (normalise_linear width) ~default:width)
            | _               -> None
          in
          match second_index, new_bitvector_width with
          | Some low_index, Some width -> begin
              let* pp_width = Numeric.Expression.pp_argument width
              in
              pp_slice (PP.integer (Z.to_int low_index)) pp_width pp_bitvector pp_new_bitvector
            end
          | _ -> begin
              (* the low index is known only at run time ([v with i + 7 .. i = x] in a loop): a foreign call *)
              translate_call_or_hole
                ~message:(Printf.sprintf "%s's indices should be known at compile time" sail_name)
                (Ast.Identifier.mk sail_name)
                arguments
            end
        end
    end
  | _ -> GC.fail [%here] @@ Printf.sprintf "%s should receive three arguments" sail_name


(*
   A call to an extern (see ForeignFunctions).
   Externs that correspond to muSail operations become those operations, when their arguments allow it;
   all other calls become foreign calls (stm_foreign). The externs are recognised by their binding.

     shiftl, shiftr (bits, int)              bop.shiftl, bop.shiftr (see translate_shift)
     shift_bits_left, shift_bits_right       bop.shiftl, bop.shiftr
     sub_vec                                 bop.bvsub
     sub_vec_int (bits, int)                 bop.bvsub, the integer converted as in add_bits_int
     eq_anything                             bop.relop bop.eq
     vector_access (bits, i)                 uop.vector_subrange i 1 (a bit is a bitvector(1));
                                             i and the width must be known at compile time
     get_slice_int (w, n, 0)                 uop.get_slice_int (n := w); w must be known at compile time
     sail_truncateLSB (v, m)                 uop.vector_subrange (|v| - m) m; m and |v| must be known at compile time
*)
let translate_extern_call
    (foreign_function : ForeignFunctions.t   )
    (arguments        : Ast.Expression.t list)
    (pp_arguments     : PP.t list            ) : PP.t GC.t
  =
  let function_identifier = foreign_function.identifier
  in
  let foreign_call () : PP.t GC.t =
    translate_call function_identifier arguments
  in
  let pp_unop (operator : PP.t) (pp_operand : PP.t) : PP.t =
    MuSail.Statement.pp_expression @@ Coq.pp_application (PP.string "exp_unop") [ PP.(surround parens) operator; PP.(surround parens) pp_operand ]
  in
  let binding = ForeignFunctions.binding_key foreign_function
  in
  GC.pp_annotate [%here] begin
    match Ast.BuiltinCalls.of_extern_binding binding with
    | Some classify -> translate_builtin_call classify function_identifier arguments pp_arguments
    | None          ->
    match binding with
    | "vector_access"    -> begin
        match arguments, pp_arguments with
        | [ bitvector; index ], [ pp_bitvector; _ ] -> begin
            let* index = extract_compile_time_integer index
            in
            (* the result is a bit, i.e., a bitvector(1) *)
            match index, Ast.BuiltinCalls.constant_bitvector_width bitvector with
            | Some index, Some _ -> GC.return @@ pp_unop (PP.string @@ Printf.sprintf "uop.vector_subrange %s 1" (Z.to_string index)) pp_bitvector
            | _, _ -> foreign_call ()
          end
        | _, _ -> foreign_call ()
      end
    | "get_slice_int"    -> begin
        match arguments, pp_arguments with
        | [ width; _; start ], [ _; pp_integer; _ ] -> begin
            let* width = extract_compile_time_integer width
            and* start = extract_compile_time_integer start
            in
            match width, start with
            | Some width, Some start when Z.equal start Z.zero -> begin
                GC.return @@ pp_unop (PP.string @@ Printf.sprintf "uop.get_slice_int (n := %s)" (Z.to_string width)) pp_integer
              end
            | _, _ -> foreign_call ()
          end
        | _, _ -> foreign_call ()
      end
    | "sail_truncateLSB" -> begin
        match arguments, pp_arguments with
        | [ bitvector; kept ], [ pp_bitvector; _ ] -> begin
            let* kept = extract_compile_time_integer kept
            in
            match kept, Ast.BuiltinCalls.constant_bitvector_width bitvector with
            | Some kept, Some width when Z.leq kept width -> begin
                GC.return @@ pp_unop (PP.string @@ Printf.sprintf "uop.vector_subrange %s %s" (Z.to_string (Z.sub width kept)) (Z.to_string kept)) pp_bitvector
              end
            | _, _ -> foreign_call ()
          end
        | _, _ -> foreign_call ()
      end
    | _ -> foreign_call ()
  end


let translate
    (function_identifier : Ast.Identifier.t     )
    (arguments           : Ast.Expression.t list) : PP.t GC.t
  =
  let* pp_arguments =
    GC.map ~f:(fun e -> GC.lift ~f:PP.(surround parens) @@ Expressions.pp_expression e) arguments
  in
  GC.pp_annotate [%here] begin
    let name = Ast.Identifier.to_string function_identifier
    in
    match Ast.BuiltinCalls.of_sail_name name with
    | Some classify -> begin
        let context =
          match name with
          | "sail_zeros" | "sail_ones" -> Some "argument 1"
          | _                          -> None
        in
        translate_builtin_call ~context classify function_identifier arguments pp_arguments
      end
    | None ->
    match name with
    | "make_the_value"       -> translate_make_the_value arguments
    | "size_itself_int"      -> translate_make_the_value arguments
    | "sail_assert"          -> translate_assertion arguments
    | "bitvector_concat"     -> translate_bitvector_concatenation arguments
    | "subrange_bits"        -> translate_bitvector_slicing arguments
    | "update_subrange_bits" -> translate_bitvector_update_subrange arguments
    | _ -> begin
        let* foreign_function = ForeignFunctions.find function_identifier
        in
        match foreign_function with
        | Some foreign_function -> translate_extern_call foreign_function arguments pp_arguments
        | None                  -> begin
            let* callee = callee_of_call function_identifier arguments
            in
            pp_function_call_using_configured_syntax callee pp_arguments
          end
      end
  end

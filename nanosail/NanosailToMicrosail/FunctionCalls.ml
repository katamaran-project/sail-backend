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
   the call as a foreign call: stm_foreign f args. The extern gets a constructor of FunX
   (Ast.ForeignCalls finds the same foreign calls before the bodies are printed).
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
   A builtin call as Ast.BuiltinCalls decides it, given what is known at compile time (the integers, with
   the local variables in scope where the call is, the top-level strings) and which functions are externs.
   Error: the call cannot be translated (the wrong number of arguments, an assertion's message not known).
*)
let classify_builtin_call
    ~(known_integers     : Ast.CompileTimeIntegers.scope)
    (classify            : Ast.BuiltinCalls.classifier  )
    (function_identifier : Ast.Identifier.t             )
    (arguments           : Ast.Expression.t list        ) : Ast.BuiltinCalls.t GC.t
  =
  let* top_level         = GC.get_top_level_integers
  and* top_level_strings = GC.get_top_level_strings
  and* externs           = GC.get_externs
  in
  let known_integer (expression : Ast.Expression.t) : Z.t option =
    Ast.CompileTimeIntegers.of_expression ~scope:known_integers ~top_level expression
  and known_string (expression : Ast.Expression.t) : string option =
    Ast.CompileTimeStrings.of_expression ~top_level:top_level_strings expression
  and is_extern (identifier : Ast.Identifier.t) : bool =
    Option.is_some @@ Ast.Extern.find externs identifier
  in
  match classify ~known_integer ~known_string ~is_extern function_identifier arguments with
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
  | KnownInteger value -> begin
      GC.pp_annotate [%here] begin
        GC.return @@ MuSail.Statement.pp_expression @@ MuSail.Expression.pp_integer @@ MuSail.Value.pp_integer value
      end
    end
  | Identity argument -> begin
      GC.pp_annotate [%here] begin
        GC.lift ~f:MuSail.Statement.pp_expression @@ Expressions.pp_expression argument
      end
    end
  | Assert { condition; message } -> begin
      let* pp_condition = Expressions.pp_expression condition
      in
      GC.return @@ MuSail.Statement.pp_assert ~condition:pp_condition ~message:(MuSail.Expression.pp_string @@ Coq.pp_string message)
    end
  | Slice { bitvector; low; length } -> begin
      let* pp_bitvector = pp_parenthesized bitvector
      in
      let pp_operator =
        PP.(surround parens) @@ Coq.pp_application (PP.string "uop.vector_subrange") [ PP.string (Z.to_string low); PP.string (Z.to_string length) ]
      in
      GC.pp_annotate [%here] begin
        pp_unop pp_operator pp_bitvector
      end
    end
  | UpdateSlice { bitvector; low; length; new_bitvector } -> begin
      let* pp_bitvector     = pp_parenthesized bitvector
      and* pp_new_bitvector = pp_parenthesized new_bitvector
      in
      let* pp_length =
        match length with
        | KnownLength length -> GC.return @@ PP.string (Z.to_string length)
        | WidthOf width      -> Numeric.Expression.pp_argument width
      in
      let pp_operator =
        PP.(surround parens) @@ Coq.pp_application (PP.string "bop.update_vector_subrange") [ PP.string (Z.to_string low); pp_length ]
      in
      GC.pp_annotate [%here] begin
        GC.return @@ MuSail.Statement.pp_expression @@ Coq.pp_application (PP.string "exp_binop") [ pp_operator; pp_bitvector; pp_new_bitvector ]
      end
    end
  | GetSliceInt { width; integer } -> begin
      let* pp_integer = pp_parenthesized integer
      in
      GC.pp_annotate [%here] begin
        pp_unop (PP.string @@ Printf.sprintf "(uop.get_slice_int (n := %s))" (Z.to_string width)) pp_integer
      end
    end
  | Concatenation { left; right; left_width; right_width } -> begin
      (* a width that is not a constant is printed as in types *)
      let pp_width (width : Ast.BuiltinCalls.operand_width) : PP.t GC.t =
        match width with
        | ConstantWidth width -> GC.return @@ PP.string @@ Z.to_string width
        | SymbolicWidth width -> Numeric.Expression.pp_argument width
        | NotABitvector       -> GC.not_yet_implemented ~message:"expected a bitvector type" [%here]
      in
      let* pp_left        = pp_parenthesized left
      and* pp_right       = pp_parenthesized right
      and* pp_left_width  = pp_width left_width
      and* pp_right_width = pp_width right_width
      in
      (* muSail's bvapp puts its first operand in the high bits, Sail's bitvector_concat its second *)
      let pp_operator =
        PP.(surround parens) @@ Coq.pp_explicit_application (PP.string "bop.bvapp") [ PP.string "_"; pp_right_width; pp_left_width ]
      in
      translate_binary_operator function_identifier ~name:(Some pp_operator) [ pp_right; pp_left ]
    end


(*
   Classifies and prints a builtin call (see Ast.BuiltinCalls.of_sail_name and of_extern_binding).
   sail_zeros and sail_ones print their argument's failures in the context "argument 1".
*)
let translate_builtin_call
    ?(context            : string option = None        )
    ~(known_integers     : Ast.CompileTimeIntegers.scope)
    (classify            : Ast.BuiltinCalls.classifier )
    (function_identifier : Ast.Identifier.t            )
    (arguments           : Ast.Expression.t list       )
    (pp_arguments        : PP.t list                   ) : PP.t GC.t
  =
  let* builtin_call = classify_builtin_call ~known_integers classify function_identifier arguments
  in
  match context with
  | Some context -> GC.with_context context @@ pp_builtin_call function_identifier pp_arguments builtin_call
  | None         -> pp_builtin_call function_identifier pp_arguments builtin_call


(*
   A call to an extern (see ForeignFunctions). Externs that correspond to muSail operations, recognised by
   their binding (see Ast.BuiltinCalls.of_extern_binding), become those operations when their arguments
   allow it; all other calls become foreign calls (stm_foreign).
*)
let translate_extern_call
    ~(known_integers  : Ast.CompileTimeIntegers.scope)
    (foreign_function : ForeignFunctions.t   )
    (arguments        : Ast.Expression.t list)
    (pp_arguments     : PP.t list            ) : PP.t GC.t
  =
  let function_identifier = foreign_function.identifier
  in
  GC.pp_annotate [%here] begin
    match Ast.BuiltinCalls.of_extern_binding (ForeignFunctions.binding_key foreign_function) with
    | Some classify -> translate_builtin_call ~known_integers classify function_identifier arguments pp_arguments
    | None          -> translate_call function_identifier arguments
  end


(* A call, with the compile-time integers known where it is (see MuSailIR.Stm.Call) *)
let translate
    ~(known_integers     : Ast.CompileTimeIntegers.scope)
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
        translate_builtin_call ~context ~known_integers classify function_identifier arguments pp_arguments
      end
    | None -> begin
        let* foreign_function = ForeignFunctions.find function_identifier
        in
        match foreign_function with
        | Some foreign_function -> translate_extern_call ~known_integers foreign_function arguments pp_arguments
        | None                  -> begin
            let* callee = callee_of_call function_identifier arguments
            in
            pp_function_call_using_configured_syntax callee pp_arguments
          end
      end
  end

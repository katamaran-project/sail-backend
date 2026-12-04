(*
   The externs that the translated function bodies call as foreign functions (stm_foreign): each gets a
   FunX constructor and a ForeignCall case in the generated program (see NanosailToMicrosail.ProgramModule).

   A call to an extern is a foreign call unless it becomes a muSail operation (see BuiltinCalls), which
   can depend on what is known at compile time: with

     val sail_zero_extend = pure "zero_extend" : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m)

   the call in

     let m = 8 in sail_zero_extend(v, m)       is an operation, uop.zext, and in
     sail_zero_extend(v, m)                    with m a parameter, a foreign call.

   Each call is classified with the local variables in scope where it is (see
   CompileTimeIntegers.calls_of_body), as MuSailIR.Translation classifies it.
*)
open ExtBase


(*
   What a call is classified as, given what is known at compile time: its name decides first (a builtin
   such as sail_zeros), then whether it is an extern (an extern bound to an operation, such as shiftl).
   None for a call to a function that is no builtin and no extern. Error if the call cannot be translated
   (the wrong number of arguments, an assertion's message not known).
*)
let classify
    ~(externs       : Extern.table                  )
    ~(known_integer : Expression.t -> Z.t option    )
    ~(known_string  : Expression.t -> string option )
    (identifier     : Identifier.t                  )
    (arguments      : Expression.t list             ) : (BuiltinCalls.t option, string) Result.t
  =
  let is_extern (identifier : Identifier.t) : bool =
    Option.is_some @@ Extern.find externs identifier
  in
  (* an extern that is bound to no operation is always a foreign call *)
  let foreign_call : BuiltinCalls.classifier =
    BuiltinCalls.always (fun identifier arguments -> ForeignCall (identifier, arguments))
  in
  let classifier : BuiltinCalls.classifier option =
    match BuiltinCalls.of_sail_name (Identifier.to_string identifier) with
    | Some classifier -> Some classifier
    | None            -> begin
        match Extern.find externs identifier with
        | Some extern -> Some (Option.value (BuiltinCalls.of_extern_binding (Extern.binding_key extern)) ~default:foreign_call)
        | None        -> None
      end
  in
  match classifier with
  | None            -> Ok None
  | Some classifier -> begin
      match classifier ~known_integer ~known_string ~is_extern identifier arguments with
      | Ok builtin_call -> Ok (Some builtin_call)
      | Error message   -> Error message
    end


(*
   The extern a classified call calls as a foreign function, if any: a ForeignCall, or a Call of a builtin
   that the model declares as an extern (sail_ones(n) with n not known, for instance).
*)
let foreign_function
    ~(externs     : Extern.table  )
    (builtin_call : BuiltinCalls.t) : Identifier.t option
  =
  let if_extern (identifier : Identifier.t) : Identifier.t option =
    Option.map (Extern.find externs identifier) ~f:(fun (extern : Extern.t) -> extern.identifier)
  in
  match builtin_call with
  | ForeignCall (identifier, _)
  | Call (identifier, _)        -> if_extern identifier
  | Zeros _
  | Ones _
  | Extend _
  | Truncate _
  | Unsupported _
  | ExtendToUnknownWidth _
  | UnaryOperation _
  | BinaryOperation _
  | UnitEquality
  | Shift _
  | BitsIntOperation _
  | WrongArgumentCount _
  | KnownInteger _
  | Identity _
  | Assert _
  | Slice _
  | UpdateSlice _
  | GetSliceInt _
  | Concatenation _             -> None


(*
   The externs the bodies of the function definitions call as foreign functions, in the order of the Sail
   definitions. A function with monomorphs has one body per monomorph (see Definition.Function.concrete_instances).
*)
let of_function_definitions
    ~(externs              : Extern.table                )
    ~(top_level_integers   : CompileTimeIntegers.top_level)
    ~(top_level_strings    : CompileTimeStrings.top_level )
    (function_definitions  : Definition.Function.t list   ) : Extern.t list
  =
  let known_string (expression : Expression.t) : string option =
    CompileTimeStrings.of_expression ~top_level:top_level_strings expression
  in
  let foreign_function_of_call (call : CompileTimeIntegers.call) : Identifier.t option =
    let known_integer (expression : Expression.t) : Z.t option =
      CompileTimeIntegers.of_expression ~scope:call.scope ~top_level:top_level_integers expression
    in
    (* a call whose classification fails makes the translation fail *)
    match classify ~externs ~known_integer ~known_string call.identifier call.arguments with
    | Ok (Some builtin_call) -> foreign_function ~externs builtin_call
    | Ok None                -> None
    | Error _                -> None
  in
  let used : Identifier.Set.t =
    List.concat_map function_definitions ~f:Definition.Function.concrete_instances
    |> List.concat_map ~f:(fun (function_definition : Definition.Function.t) -> CompileTimeIntegers.calls_of_body function_definition.function_body ~top_level:top_level_integers)
    |> List.filter_map ~f:foreign_function_of_call
    |> Identifier.Set.of_list
  in
  Extern.among externs used

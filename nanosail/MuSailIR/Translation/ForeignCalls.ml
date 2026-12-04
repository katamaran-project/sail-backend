(*
   What a call to a builtin or an extern is, given what is known at compile time (classify): an operation,
   a literal, a foreign call (stm_foreign), ... (see BuiltinCalls). A call to an extern is a foreign call
   unless it becomes a muSail operation, which can depend on what is known: with

     val sail_zero_extend = pure "zero_extend" : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m)

   the call in

     let m = 8 in sail_zero_extend(v, m)       is an operation, uop.zext, and in
     sail_zero_extend(v, m)                    with m a parameter, a foreign call.

   MuSailIR.Translation classifies each call with the local variables in scope where it is; the foreign
   functions of the program are those its translated bodies call (see MuSailIR.Translation.foreign_functions).
*)
open ExtBase

module Expression = Ast.Expression
module Extern     = Ast.Extern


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

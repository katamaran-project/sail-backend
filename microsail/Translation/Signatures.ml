(*
   The signatures (see TypeLevelParameters.of_function) of a program's functions, computed at most once each.
   Computing a signature walks the function's whole body, and the printer needs it for the function's
   declaration and definition, and for every call to it (Translation.named_size_arguments_of_program).

   A signature is computed when it is first needed: an output that prints no functions computes none.
*)
open ExtBase

module Definition          = Nanosail.Ast.Definition
module Program             = Nanosail.Ast.Program
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters


(*
   The functions of the program, and their monomorphs, by name, each with its signature.
   The function is kept to check that a lookup is for this very definition (see find).
*)
type t = (Definition.Function.t * TypeLevelParameters.signature Lazy.t) Identifier.Map.t


(* The given functions and their monomorphs *)
let of_functions (function_definitions : Definition.Function.t list) : t =
  (* a polymorphic function's monomorphs are printed instead of it, and calls name them (see Definition.Function.concrete_instances) *)
  let with_monomorphs : Definition.Function.t list =
    List.concat_map function_definitions ~f:(fun (function_definition : Definition.Function.t) ->
        function_definition :: function_definition.monomorphs
      )
  in
  (* if two functions share a name, the first wins, as with a lookup by name (Definition.Select.function_definition_named) *)
  List.fold with_monomorphs ~init:Identifier.Map.empty ~f:(fun signatures (function_definition : Definition.Function.t) ->
      Identifier.Map.add_new signatures
        ~key:function_definition.function_name
        ~data:(function_definition, lazy (TypeLevelParameters.of_function function_definition))
    )


let of_program (program : Program.t) : t =
  of_functions @@ List.filter_map program.definitions ~f:(fun (_, definition) ->
      match definition with
      | FunctionDefinition function_definition -> Some function_definition
      | TopLevelTypeConstraintDefinition _ | TypeDefinition _ | RegisterDefinition _ | UntranslatedDefinition _ | ValueDefinition _
      | IgnoredDefinition -> None
    )


(* The signature of the function, if the table holds this very definition (not another one of the same name) *)
let lookup (signatures : t) (function_definition : Definition.Function.t) : TypeLevelParameters.signature option =
  match Identifier.Map.find signatures function_definition.function_name with
  | Some (known, signature) when Base.phys_equal known function_definition -> Some (Lazy.force signature)
  | Some _ | None                                                       -> None


(*
   The signature of the function. A function that is not in the program under its name (a definition
   built while printing) gets its signature computed afresh, so the result is always of_function's.
*)
let find (signatures : t) (function_definition : Definition.Function.t) : TypeLevelParameters.signature =
  match lookup signatures function_definition with
  | Some signature -> signature
  | None           -> TypeLevelParameters.of_function function_definition

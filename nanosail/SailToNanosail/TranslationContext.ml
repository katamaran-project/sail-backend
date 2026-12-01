(*
   Monad used during translation from Sail to nanosail.
   It is a combination of a state monad and a result monad.

   * It keeps track of all definition translations.
   * It can generate unique identifiers.
   * It stores information about calls to polymorphic functions.
*)

open ExtBase


module Context = struct
  (*
     State implicity carried around during translation
  *)
  type t =
    {
      (*
         List of definitions.
         New definitions are added to this list as translation proceeds.
         Definitions are stored in reversed order, i.e., new definitions are added to the front of the list.
      *)
      definitions : Ast.Definition.t list;

      (* Counter used to generate unique identifiers *)
      next_id_index : int;

      (*
         Collects the types of the arguments used in calls to polymorphic functions.
         Can be used to produce a list of required monomorphizations.

         Example
         -------
         We have a function

           val foo : forall 'n 'm. (bitvector('n), bitvector('m)) -> bitvector(4)

         and calls

           foo(0b0, 0b0)
           foo(0b00, 0b00)
           foo(0b11, 0b01)
           foo(0b111, 0b0)

         then this map will contain

           foo -> [ [ bitvector(1); bitvector(1) ];
                    [ bitvector(2); bitvector(2) ];
                    [ bitvector(3); bitvector(1) ] ]

         The actual order of the lists of parameter types is left unspecified.
      *)
      polymorphic_argtypes : Ast.Type.t list list Ast.Identifier.Map.t;

      (*
         Values of the top-level lets, as computed by Sail's interpreter before translation starts,
         or why the interpreter could not compute them.
      *)
      evaluated_top_level_values : (Libsail.Ast.value, string) Result.t Libsail.Ast_compare.Bindings.t;

      (*
         Identifiers of the top-level values (lets) that were translated successfully.
         References to them are translated as references to their Rocq definition.
      *)
      top_level_values : Ast.Identifier.Set.t;

      (*
         The local variables in scope in the expression being translated (as in Sail),
         which shadow top-level values of the same name (see refers_to_top_level_value).
      *)
      locals_in_scope : Libsail.Ast_compare.IdSet.t;

      (*
         The unions with type parameters that are translated to one monomorphic copy per type argument,
         and these copies; computed before translation starts (see UnionInstances).
      *)
      union_instances : UnionInstances.t;

      (*
         The loops of the function being translated become helper functions (see Function.statement_of_loop):
         its name, how many loops it has, how many helper names were generated so far, and the helpers
         translated so far (in reverse order).
      *)
      loop_functions : loop_functions;
    }

  and loop_functions =
    {
      enclosing_function : Ast.Identifier.t option;
      loop_count         : int;
      named_count        : int;
      helpers            : Ast.Definition.Function.t list;
    }

  let no_loop_functions : loop_functions =
    {
      enclosing_function = None;
      loop_count         = 0;
      named_count        = 0;
      helpers            = [];
    }

  let empty : t =
    {
      definitions          = [];
      next_id_index        = 0;
      polymorphic_argtypes = Ast.Identifier.Map.empty;
      evaluated_top_level_values = Libsail.Ast_compare.Bindings.empty;
      top_level_values           = Ast.Identifier.Set.empty;
      locals_in_scope            = Libsail.Ast_compare.IdSet.empty;
      union_instances            = UnionInstances.empty;
      loop_functions             = no_loop_functions;
    }

  (*
     Accessors
  *)
  let definitions =
    let get (context : t) : Ast.Definition.t list =
      context.definitions
    and set
        (context     : t                    )
        (definitions : Ast.Definition.t list) : t
      =
      { context with definitions }
    in
    (get, set)

  let next_id_index =
    let get (context : t) : int =
      context.next_id_index
    and set
        (context       : t  )
        (next_id_index : int) : t
      =
      { context with next_id_index }
    in
    (get, set)

  let evaluated_top_level_values =
    let get (context : t) : (Libsail.Ast.value, string) Result.t Libsail.Ast_compare.Bindings.t =
      context.evaluated_top_level_values
    and set
        (context                    : t                                              )
        (evaluated_top_level_values : (Libsail.Ast.value, string) Result.t Libsail.Ast_compare.Bindings.t) : t
      =
      { context with evaluated_top_level_values }
    in
    (get, set)

  let union_instances =
    let get (context : t) : UnionInstances.t =
      context.union_instances
    and set
        (context         : t               )
        (union_instances : UnionInstances.t) : t
      =
      { context with union_instances }
    in
    (get, set)

  let top_level_values =
    let get (context : t) : Ast.Identifier.Set.t =
      context.top_level_values
    and set
        (context          : t                   )
        (top_level_values : Ast.Identifier.Set.t) : t
      =
      { context with top_level_values }
    in
    (get, set)

  let locals_in_scope =
    let get (context : t) : Libsail.Ast_compare.IdSet.t =
      context.locals_in_scope
    and set
        (context         : t                          )
        (locals_in_scope : Libsail.Ast_compare.IdSet.t) : t
      =
      { context with locals_in_scope }
    in
    (get, set)

  let loop_functions =
    let get (context : t) : loop_functions =
      context.loop_functions
    and set
        (context        : t             )
        (loop_functions : loop_functions) : t
      =
      { context with loop_functions }
    in
    (get, set)

  let argument_types_of_polymorphic_function_calls =
    let get (context : t) : Ast.Type.t list list Ast.Identifier.Map.t =
      context.polymorphic_argtypes
    and set
        (context              : t                                        )
        (polymorphic_argtypes : Ast.Type.t list list Ast.Identifier.Map.t) : t
      =
      { context with polymorphic_argtypes }
    in
    (get, set)
end


module Error = struct
  type t =
    | NotYetImplemented of Lexing.position * Libsail.Ast.l * string option
    | Failure           of Lexing.position * string

  let to_string (error : t) =
    match error with
    | NotYetImplemented (ocaml_location, _sail_location, message) -> begin
        match message with
        | None     -> Printf.sprintf "not yet implemented (%s)" (StringOf.OCaml.position ocaml_location)
        | Some msg -> Printf.sprintf "not yet implemented (%s): %s" (StringOf.OCaml.position ocaml_location) msg
      end
    | Failure (ocaml_location, message) -> begin
        Printf.sprintf "failure (%s): %s" (StringOf.OCaml.position ocaml_location) message
      end
end


module Monad     = Monads.StateResult.Make(Context)(Error)
module MonadUtil = Monads.Util.Make(Monad)

include MonadUtil
open Monads.Notations.Star(Monad)


type 'a t      = 'a Monad.t
type 'a result = 'a Monad.result = Success of 'a      (* explicitly enumerating cases here prevents result from becoming abstract *)
                                 | Failure of Error.t

let return     = Monad.return
let act        = Monad.act
let error      = Monad.fail
let bind       = Monad.bind
let recover    = Monad.recover


let run (f : 'a t) : ('a * Ast.Type.t list list Ast.Identifier.Map.t) result =
  let wrapper =
    let* result = f
    and* polymorphic_argtypes = Monad.get Context.argument_types_of_polymorphic_function_calls
    in
    return (result, polymorphic_argtypes)
  in
  let result, _context = Monad.run wrapper Context.empty
  in
  result


let log
    (ocaml_position : Lexing.position                       )
    (logger         : Lexing.position -> PP.t lazy_t -> unit)
    (message        : PP.t lazy_t                           ) : unit t
  =
  act (fun () -> logger ocaml_position message)


(*
   For debugging purposes.

   Logs a debug "Entering <label>" message,
   performs the computation represented by result,
   then logs a "Exiting <label>" message.
*)
let translation_block
    (ocaml_position : Lexing.position)
    (label          : PP.t           )
    (result         : 'a t           ) : 'a t
  =
  let* () =
    let message =
      lazy begin
        PP.horizontal [
          PP.string "Entering ";
          label
        ]
      end
    in
    log ocaml_position Logging.debug message
  in
  let* result
  in
  let* () =
    let message =
      lazy begin
        PP.horizontal [
          PP.string "Exiting ";
          label
        ]
      end
    in
    log ocaml_position Logging.debug message
  in
  return result


let not_yet_implemented ?(message : string option) ocaml_position sail_position =
  let* () = log [%here] Logging.debug @@ lazy (PP.string "Not yet implemented")
  in
  Monad.fail @@ NotYetImplemented (ocaml_position, sail_position, message)


let check
    (ocaml_position : Lexing.position)
    (condition      : bool           )
    (message        : string lazy_t  ) : unit t
  =
  if not condition
  then Monad.fail @@ Failure (ocaml_position, Lazy.force message)
  else Monad.return ()


let fail ocaml_position message =
  Monad.fail @@ Failure (ocaml_position, message)


let definitions : Ast.Definition.t list t =
  Monad.get Context.definitions


(*
   Stores the given definition.
*)
let store_definition (definition : Ast.Definition.t) : unit t =
  let* old_definitions = definitions
  in
  let new_definitions = definition :: old_definitions
  in
  let* () =
    match definition with
    | ValueDefinition { identifier; value = _ } -> begin
        let* top_level_values = Monad.get Context.top_level_values
        in
        Monad.put Context.top_level_values (Ast.Identifier.Set.add top_level_values identifier)
      end
    | TopLevelTypeConstraintDefinition _ -> return ()
    | FunctionDefinition _               -> return ()
    | TypeDefinition _                   -> return ()
    | RegisterDefinition _               -> return ()
    | UntranslatedDefinition _           -> return ()
    | IgnoredDefinition                  -> return ()
  in
  Monad.put Context.definitions new_definitions


(*
   Stores the values of the top-level lets computed by Sail's interpreter.
*)
let set_evaluated_top_level_values (values : (Libsail.Ast.value, string) Result.t Libsail.Ast_compare.Bindings.t) : unit t =
  Monad.put Context.evaluated_top_level_values values


(*
   Stores the unions with type parameters and their monomorphic copies (see UnionInstances).
*)
let set_union_instances (union_instances : UnionInstances.t) : unit t =
  Monad.put Context.union_instances union_instances


let union_instances : UnionInstances.t t =
  Monad.get Context.union_instances


(*
   Looks up the value of a top-level let computed by Sail's interpreter.
*)
let lookup_evaluated_top_level_value (identifier : Libsail.Ast.id) : (Libsail.Ast.value, string) Result.t option t =
  let* values = Monad.get Context.evaluated_top_level_values
  in
  return @@ Libsail.Ast_compare.Bindings.find_opt identifier values


(*
   Runs the given action with the given local variables in scope, in addition to those already in scope:
   the translation of an expression in which they are bound (the parameters of the function,
   the variables of a let in its body, those of a pattern in its case, a loop variable in the loop's body).
*)
let with_locals_in_scope
    (identifiers : Libsail.Ast.id list)
    (action      : 'a t               ) : 'a t
  =
  let* previous = Monad.get Context.locals_in_scope
  in
  let* () = Monad.put Context.locals_in_scope (List.fold identifiers ~init:previous ~f:(fun scope identifier -> Libsail.Ast_compare.IdSet.add identifier scope))
  in
  let* result = action
  in
  let* () = Monad.put Context.locals_in_scope previous
  in
  return result


(*
   Starts the translation of a function with the given number of loops (foreach, while, repeat), which become
   helper functions named after it (see Function.statement_of_loop).
*)
let start_loop_functions
    (function_identifier : Ast.Identifier.t)
    (loop_count          : int             ) : unit t
  =
  Monad.put Context.loop_functions { Context.no_loop_functions with enclosing_function = Some function_identifier; loop_count }


(*
   The name of the next loop helper function: <function>_loop, or <function>_loop<k> if the
   function has several loops. None outside of a function.
*)
let generate_loop_function_identifier : Ast.Identifier.t option t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  match loop_functions.enclosing_function with
  | None                     -> return None
  | Some function_identifier -> begin
      let index = loop_functions.named_count + 1
      in
      let* () = Monad.put Context.loop_functions { loop_functions with named_count = index }
      in
      let suffix =
        if loop_functions.loop_count <= 1
        then "_loop"
        else Printf.sprintf "_loop%d" index
      in
      return @@ Some (Ast.Identifier.update (fun name -> name ^ suffix) function_identifier)
    end


(*
   The function being translated, which the returns in its loops leave (see Exceptions.resolve_early_returns).
   None outside of a function.
*)
let enclosing_function : Ast.Identifier.t option t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  return loop_functions.enclosing_function


(*
   The loop helper functions of the function being translated, in the order they were added.
*)
let loop_functions : Ast.Definition.Function.t list t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  return @@ List.rev loop_functions.helpers


(*
   Replaces the loop helper functions of the function being translated (given in the order they were added),
   as Exceptions.resolve_early_returns changes them.
*)
let set_loop_functions (helpers : Ast.Definition.Function.t list) : unit t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  Monad.put Context.loop_functions { loop_functions with helpers = List.rev helpers }


(*
   Adds a loop helper function of the function being translated.
*)
let add_loop_function (helper : Ast.Definition.Function.t) : unit t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  Monad.put Context.loop_functions { loop_functions with helpers = helper :: loop_functions.helpers }


(*
   The loop helper functions of the function that was translated last, in the order they were added;
   forgets them.
*)
let take_loop_functions : Ast.Definition.Function.t list t =
  let* loop_functions = Monad.get Context.loop_functions
  in
  let* () = Monad.put Context.loop_functions Context.no_loop_functions
  in
  return @@ List.rev loop_functions.helpers


(*
   Checks whether a reference to the given identifier, in the expression being translated,
   refers to a translated top-level value rather than to a local variable.
   Sail's type checker does not tell (both are Local in lvar, and its environments list top-level values
   among the local variables), so the translation keeps track of the local variables in scope
   (see with_locals_in_scope): a local variable shadows a top-level value of the same name only where it is in scope.

     let x : int = 1
     function f(b : bool) -> int = match b { true => x, false => { let x : int = 2 in x } }

   The first x refers to the top-level value, the second to the local variable.

   The identifier is given both as in Sail (as the scope holds Sail's identifiers) and as translated.
*)
let refers_to_top_level_value
    (sail_identifier : Libsail.Ast.id  )
    (identifier      : Ast.Identifier.t) : bool t
  =
  let* top_level_values = Monad.get Context.top_level_values
  and* locals_in_scope  = Monad.get Context.locals_in_scope
  in
  return @@ (Ast.Identifier.Set.mem top_level_values identifier && not (Libsail.Ast_compare.IdSet.mem sail_identifier locals_in_scope))


(*
   Returns all definitions satisfying the selector
*)
let select_definitions (selector : (Ast.Definition.t, 'a) Ast.Definition.Select.selector) : 'a list t =
  let* definitions
  in
  return @@ Ast.Definition.Select.(select selector definitions)


(*
   Returns definition satisfying selector. Causes failure if there are none or multiple.

   See Ast.Definition.Select.
*)
let lookup_definition (selector : (Ast.Definition.t, 'a) Ast.Definition.Select.selector) : 'a t =
  let* definitions = select_definitions selector
  in
  match definitions with
  | [ definition ] -> return definition
  | []             -> fail [%here] @@ Printf.sprintf "no definition found matching the selector %s" selector#to_string
  | _              -> fail [%here] @@ Printf.sprintf "expected only one match for selector %s" selector#to_string


(*
   Returns definition satisfying selector. Causes failure if there are multiple matches.

   See Ast.Definition.Select.
*)
let lookup_definition_opt (selector : (Ast.Definition.t, 'a) Ast.Definition.Select.selector) : 'a option t =
  let* definitions = select_definitions selector
  in
  match definitions with
  | [ definition ] -> return @@ Some definition
  | []             -> return @@ None
  | _              -> fail [%here] "expected only one match"


(*
   Looks up the type of a register with the given name.
*)
let lookup_register_type (identifier : Ast.Identifier.t) : Ast.Type.t option t =
  let* register_definition =
    lookup_definition_opt @@ Ast.Definition.Select.register_definition_named identifier
  in
  return begin
    Option.map
      register_definition
      ~f:(fun register_definition -> register_definition.typ)
  end


(*
   Checks if there exists a register with the given name.
*)
let is_register (identifier : Ast.Identifier.t) : bool t =
  MonadUtil.lift ~f:Option.is_some @@ lookup_register_type identifier


(*
  Looks up a variant that has a given constructor.
*)
let lookup_variant_by_constructor (constructor_identifier : Ast.Identifier.t) : Ast.Definition.Type.Variant.t option t =
  let has_constructor (variant_definition : Ast.Definition.Type.Variant.t) : bool =
    List.exists variant_definition.constructors ~f:(fun (id, _) -> Ast.Identifier.equal id constructor_identifier)
  in
  let* variant_definitions =
    select_definitions Ast.Definition.Select.(type_definition @@ of_variant)
  in
  return @@ List.find variant_definitions ~f:has_constructor


(*
  Looks up a union that is translated to a sum and has a given constructor.
  Also returns on which side of the sum the constructor lies.
*)
let lookup_sum_by_constructor (constructor_identifier : Ast.Identifier.t) : (Ast.Definition.Type.Sum.t * Ast.SumSide.t) option t =
  let* sum_definitions =
    select_definitions Ast.Definition.Select.(type_definition @@ of_sum)
  in
  let side_of (sum_definition : Ast.Definition.Type.Sum.t) : (Ast.Definition.Type.Sum.t * Ast.SumSide.t) option =
    Option.map (Ast.Definition.Type.Sum.side_of_constructor sum_definition constructor_identifier) ~f:(fun side -> (sum_definition, side))
  in
  return @@ List.find_map sum_definitions ~f:side_of


(*
   Generate a unique integer, i.e., an integer that was not previously
   generated by this function in the same translation context.
*)
let generate_unique_int : int t =
  let* index = Monad.get Context.next_id_index
  in
  let* () = Monad.put Context.next_id_index (index + 1)
  in
  return index


let generate_unique_identifier
    ?(prefix     : string = ""   )
    ?(suffix     : string = ""   )
    ?(underscore : bool   = false)
    (_           : unit          ) : Ast.Identifier.t t
  =
  let* index = generate_unique_int
  in
  let underscore : string =
    if underscore
    then "_"
    else ""
  in
  return @@ Ast.Identifier.mk_generated @@ Printf.sprintf "%s%s%d%s" underscore prefix index suffix


(*
   Generate a list of unique identifiers.
*)
let rec generate_unique_identifiers
    ?(prefix     : string = "" )
    ?(suffix     : string = "" )
    ?(underscore : bool = false)
    (count       : int         ) : Ast.Identifier.t list t
  =
  if
    Int.equal 0 count
  then
    return []
  else
    let* id  = generate_unique_identifier ~prefix ~suffix ~underscore ()
    and* ids = generate_unique_identifiers ~prefix ~suffix ~underscore (count - 1)
    in
    return @@ id :: ids


(*
   Should be called whenever a polymorphic function is called.
*)
let register_polymorphic_function_call_type_arguments
    (function_identifier : Ast.Identifier.t)
    (argument_types      : Ast.Type.t list ) : unit t
  =
  let* mapping = Monad.get Context.argument_types_of_polymorphic_function_calls
  in
  let update_list (argument_types_list : Ast.Type.t list list option) : Ast.Type.t list list =
    (* if this is our first encounter with the function, asssume it's been associated with [] *)
    let argument_types_list =
      Option.value argument_types_list ~default:[]
    in
    (* keep elements in the argument_types_list unique *)
    if
      List.mem
        argument_types_list
        argument_types
        ~equal:(List.equal Ast.Type.equal)
    then
      (* list already contains argument types; return it unchanged *)
      argument_types_list
    else
      (* add new argument types to list *)
      argument_types :: argument_types_list
  in
  let updated_mapping =
    Ast.Identifier.Map.update mapping function_identifier ~f:update_list
  in
  Monad.put Context.argument_types_of_polymorphic_function_calls updated_mapping

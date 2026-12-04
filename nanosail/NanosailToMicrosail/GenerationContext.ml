open ExtBase


module Error = struct
  type t = string
end


type annotation     = Annotation of PP.t
type comment        = Comment of PP.t
type frame          = annotation list * comment list
type state          = {
  frames                : frame list                  ;
  index                 : int                         ;
  program               : Ast.Program.t               ;
  (* Sail source location of the code currently being translated, if known.
     Used to enrich error messages. *)
  current_sail_location : Libsail.Parse_ast.l option  ;
  (* Stack of human-readable descriptions of the structural context we are
     currently translating, innermost first (e.g. "call to foo", "body of
     function bar"). Used to enrich error messages. *)
  sail_context          : string list                 ;
  (* Stack of scopes, innermost first, recording which local variables are bound
     to compile time known integers. A binding to None means the variable is in
     scope but its value is unknown; this shadows any outer binding of the same
     name, so that a stale value can never leak through. *)
  compile_time_integers : Z.t option Ast.Identifier.Map.t list ;
  (* The externs that calls have been translated into foreign calls (stm_foreign) to;
     they get a constructor of FunX (see ForeignFunctions). *)
  foreign_functions     : Ast.Identifier.Set.t        ;
  (* While a function definition is generated: the type-level variables (kid__n) its signature binds
     (see Ast.TypeLevelParameters); None elsewhere. *)
  bound_type_level_identifiers : Ast.Identifier.Set.t option;
  (* The signatures of the program's functions, each computed when first needed (see Ast.Signatures) *)
  signatures            : Ast.Signatures.t            ;
  (* The externs of the program that can become foreign functions, computed when first needed (see Ast.Extern) *)
  externs               : Ast.Extern.table Lazy.t     ;
  (* The numeric type abbreviations of the program, computed when first needed (see Ast.Sizes.inline) *)
  numeric_abbreviations : Ast.Sizes.abbreviations Lazy.t;
  (* The Rocq names of the program's top-level values that are renamed, computed when first needed (see Ast.ValueNames) *)
  value_names           : Ast.ValueNames.t Lazy.t     ;
  (* The program's top-level integer values, computed when first needed (see Ast.CompileTimeIntegers) *)
  top_level_integers    : Ast.CompileTimeIntegers.top_level Lazy.t;
  (* The program's top-level string values, computed when first needed (see Ast.CompileTimeStrings) *)
  top_level_strings     : Ast.CompileTimeStrings.top_level Lazy.t;
}

module Monad        = Monads.StateResult.Make (struct type t = state end) (Error)
type   'a t         = 'a Monad.t

let return          = Monad.return
let bind            = Monad.bind

let recover         = Monad.recover

let get             = Monad.get
let put             = Monad.put
let act             = Monad.act
let update          = Monad.update


let frames                : (state, frame list                ) Monads.Accessors.accessor = ((fun s -> s.frames               ), (fun s x -> { s with frames                = x }))
let index                 : (state, int                       ) Monads.Accessors.accessor = ((fun s -> s.index                ), (fun s x -> { s with index                 = x }))
let program               : (state, Ast.Program.t             ) Monads.Accessors.accessor = ((fun s -> s.program              ), (fun s x -> { s with program               = x }))
let current_sail_location : (state, Libsail.Parse_ast.l option) Monads.Accessors.accessor = ((fun s -> s.current_sail_location), (fun s x -> { s with current_sail_location = x }))
let sail_context          : (state, string list               ) Monads.Accessors.accessor = ((fun s -> s.sail_context         ), (fun s x -> { s with sail_context          = x }))

let compile_time_integers : (state, Z.t option Ast.Identifier.Map.t list) Monads.Accessors.accessor =
  ((fun s -> s.compile_time_integers), (fun s x -> { s with compile_time_integers = x }))

let foreign_functions     : (state, Ast.Identifier.Set.t      ) Monads.Accessors.accessor = ((fun s -> s.foreign_functions    ), (fun s x -> { s with foreign_functions     = x }))
let bound_type_level_identifiers : (state, Ast.Identifier.Set.t option) Monads.Accessors.accessor =
  ((fun s -> s.bound_type_level_identifiers), (fun s x -> { s with bound_type_level_identifiers = x }))

let signatures : (state, Ast.Signatures.t) Monads.Accessors.accessor =
  ((fun s -> s.signatures), (fun s x -> { s with signatures = x }))
let externs : (state, Ast.Extern.table Lazy.t) Monads.Accessors.accessor =
  ((fun s -> s.externs), (fun s x -> { s with externs = x }))
let numeric_abbreviations : (state, Ast.Sizes.abbreviations Lazy.t) Monads.Accessors.accessor =
  ((fun s -> s.numeric_abbreviations), (fun s x -> { s with numeric_abbreviations = x }))
let value_names : (state, Ast.ValueNames.t Lazy.t) Monads.Accessors.accessor =
  ((fun s -> s.value_names), (fun s x -> { s with value_names = x }))
let top_level_integers : (state, Ast.CompileTimeIntegers.top_level Lazy.t) Monads.Accessors.accessor =
  ((fun s -> s.top_level_integers), (fun s x -> { s with top_level_integers = x }))
let top_level_strings : (state, Ast.CompileTimeStrings.top_level Lazy.t) Monads.Accessors.accessor =
  ((fun s -> s.top_level_strings), (fun s x -> { s with top_level_strings = x }))

let top_frame   : (state, frame          ) Monads.Accessors.accessor = Monads.Accessors.List.head   frames
let annotations : (state, annotation list) Monads.Accessors.accessor = Monads.Accessors.Pair.first  top_frame
let comments    : (state, comment    list) Monads.Accessors.accessor = Monads.Accessors.Pair.second top_frame


exception FrameException of string


open Monads.Notations.Star(Monad)

module MonadUtil = Monads.Util.Make(Monad)
include MonadUtil


let mk_initial_state (program : Ast.Program.t) : state =
  {
    frames                = []     ;
    index                 = 0      ;
    program                        ;
    current_sail_location = None   ;
    sail_context          = []     ;
    compile_time_integers = []     ;
    foreign_functions     = Ast.Identifier.Set.empty;
    bound_type_level_identifiers = None;
    signatures            = Ast.Signatures.of_program program;
    externs               = lazy (Ast.Extern.table_of_program program);
    numeric_abbreviations = lazy (Ast.Sizes.abbreviations_of_program program);
    value_names           = lazy (Ast.ValueNames.of_program program);
    top_level_integers    = lazy (Ast.CompileTimeIntegers.top_level_of_program program);
    top_level_strings     = lazy (Ast.CompileTimeStrings.top_level_of_program program);
  }


(*
   Fails generation with exactly the given message, without enriching it with
   any location or context information. Useful when the message has already been
   built up elsewhere (e.g. inside a recover handler).
*)
let fail_raw (message : string) : 'a t =
  (* TODO restore to previous behavior of GC.fail, with the Lexing position and
     all. *)
  Monad.fail message


(*
   Fails generation with the given message, enriched with the Sail source
   location and structural context recorded in the state (see current_sail_location
   and sail_context).
*)
let fail
    (ocaml_position : Lexing.position)
    (message        : string         ) : 'a t
  =
  let* location_opt = get current_sail_location
  and* context      = get sail_context
  in
  let header =
    Printf.sprintf "(%s:%d) %s" ocaml_position.pos_fname ocaml_position.pos_lnum message
  in
  let location_lines =
    match location_opt with
    | Some location -> [ Printf.sprintf "  at %s" (Sail.string_of_location location) ]
    | None          -> []
  in
  let context_lines =
    List.map context ~f:(fun breadcrumb -> Printf.sprintf "  in %s" breadcrumb)
  in
  Monad.fail @@ String.concat ~sep:"\n" (List.concat [ [ header ]; location_lines; context_lines ])


(*
   Runs the given computation with the given Sail source location recorded as
   the current location (restoring the previous one afterwards on success).
*)
let with_sail_location
    (location    : Libsail.Parse_ast.l)
    (computation : 'a t               ) : 'a t
  =
  let* previous = get current_sail_location
  in
  let* ()       = put current_sail_location (Some location)
  in
  let* result   = computation
  in
  let* ()       = put current_sail_location previous
  in
  return result


(*
   Runs the given computation with the given description pushed onto the
   structural context stack (popping it afterwards on success).
*)
let with_context
    (breadcrumb  : string)
    (computation : 'a t  ) : 'a t
  =
  let* previous = get sail_context
  in
  let* ()       = put sail_context (breadcrumb :: previous)
  in
  let* result   = computation
  in
  let* ()       = put sail_context previous
  in
  return result


(*
   Runs the given computation in a fresh scope in which the given identifiers are
   bound to the given (possibly unknown) compile time integer values.
   The scope is popped afterwards, so that bindings it shadowed become visible again.
*)
let with_compile_time_integers
    (bindings    : (Ast.Identifier.t * Z.t option) list)
    (computation : 'a t                                ) : 'a t
  =
  let frame =
    List.fold bindings
      ~init:Ast.Identifier.Map.empty
      ~f:(fun frame (identifier, value) -> Ast.Identifier.Map.overwrite frame ~key:identifier ~data:value)
  in
  let* previous = get compile_time_integers
  in
  let* ()       = put compile_time_integers (frame :: previous)
  in
  let* result   = computation
  in
  (*
     Restore the entire previous stack rather than popping a single frame, so that
     a nested computation which left frames behind cannot corrupt it.
  *)
  let* ()       = put compile_time_integers previous
  in
  return result


(*
   Same as with_compile_time_integers, for a single binder.
*)
let with_compile_time_integer
    (identifier  : Ast.Identifier.t)
    (value       : Z.t option      )
    (computation : 'a t            ) : 'a t
  =
  with_compile_time_integers [ (identifier, value) ] computation


(*
   The local variables in scope with their compile time integer values (see Ast.CompileTimeIntegers.scope):
   the innermost binding of each, even when it binds the variable to an unknown value.
*)
let get_compile_time_integer_scope : Ast.CompileTimeIntegers.scope t =
  let* scopes = get compile_time_integers
  in
  (* from the outermost scope inwards, so that an inner binding overwrites an outer one *)
  return begin
    List.fold (List.rev scopes) ~init:Ast.Identifier.Map.empty ~f:(fun flattened scope ->
        Ast.Identifier.Map.fold scope ~init:flattened ~f:(fun ~key ~data flattened -> Ast.Identifier.Map.set flattened ~key ~data)
      )
  end


let log
    (ocaml_position : Lexing.position                       )
    (logger         : Lexing.position -> PP.t lazy_t -> unit)
    (message        : PP.t lazy_t                           ) : unit t
  =
  act (fun () -> logger ocaml_position message)


(* Creates a fresh frame and pushes it onto the frame stack *)
let push_new_frame =
  Monad.update frames (fun frames -> ([], []) :: frames)


(* Pops the last frame from the frame stack *)
let pop_frame =
  let* frame = get top_frame
  in
  let pop frames =
    match frames with
    | _::xs -> xs
    | []    -> failwith "Bug: pop_frame called on empty frame stack"
  in
  let* () = Monad.update frames pop
  in
  return frame


(*
   Evaluates f inside a fresh frame
*)
let with_fresh_frame f =
  let* ()     = push_new_frame
  and* result = f
  and* frame  = pop_frame
  in
  return (result, frame)


(*
   Checks if the frame is empty
*)
let is_empty_frame frame =
  match frame with
  | ([], []) -> true
  | _        -> false


(*
   Returns a fresh index
*)
let fresh_index =
  let* i  = get index
  in
  let* () = put index @@ i + 1
  in
  return i


(*
   Checks whether there are any frames on the stack
*)
let inside_frame : bool t =
  let* frame_stack = get frames
  in
  return @@ not @@ List.is_empty frame_stack


(*
   Ensures that there is a frame on the frame stack
*)
let assert_inside_frame : unit t =
  let* result = inside_frame
  in
  if not result
  then raise @@ FrameException "should only be executed while within a frame"
  else return ()


(*
   Ensures that there is no frame on the frame stack
*)
let assert_outside_frame : unit t =
  let* result = inside_frame
  in
  if
    result
  then
    raise @@ FrameException "should only be executed while there are no frames on the frame stack"
  else
    return ()


(*
   Arranges the comments and annotations stored in the given frame in a pretty printed document as follows:

     comment_1

     comment_2

     ...

     comment_3

     [1] annotation_1

     [2] annotation_2

     ...

     [m] annotation_m
*)
let convert_frame_to_document (frame : frame) : PP.t =
  let annotations, comments = frame
  in
  let pp_annotations =
    let pp_annotation index (Annotation annotation) =
      PP.(separate_horizontally ~separator:(horizontal [ space; colon; space ]) [
          PP.(surround brackets) @@ string @@ Int.to_string index;
          annotation
        ])
    in
    List.mapi ~f:pp_annotation annotations
  and pp_comments =
    List.map ~f:(fun (Comment c) -> c) comments
  in
  PP.paragraphs @@ List.concat [ pp_comments; pp_annotations ]


(*
   Computes f and gathers all comments/annotations during its execution.
   Produces the result of f and prepends all comments/annotations
*)
let block (f : PP.t t) : PP.t t =
  let* (document, frame) = with_fresh_frame f
  in
  if
    is_empty_frame frame
  then
    return document
  else begin
    let comments =
      convert_frame_to_document frame
    in
    return @@ Coq.add_comments ~comments ~document
  end


(*
   Adds the given annotation to the current frame
   and returns its index
*)
let add_annotation (annotation : PP.t) : int t =
  let* () = assert_inside_frame
  and* () = update annotations @@ fun xs -> List.append xs [Annotation annotation]
  in
  fresh_index


(*
   Adds the given comment to the current frame
*)
let add_comment (comment : PP.t) : unit t =
  let* () = assert_inside_frame
  in
  let comment = Comment comment
  in
  update comments (fun cs -> comment :: cs)


(*
   Adds an annotation to the current frame and returns a document formatted "NYI[k]"
   where k is the index of the annotation.
*)
let not_yet_implemented ?(message : string option) (position : Lexing.position) : PP.t t =
  let annotation_document =
    let message_suffix =
      match message with
      | None         -> ""
      | Some message -> Printf.sprintf " (%s)" message
    in
    PP.format "Not yet implemented; see %s line %d%s" position.pos_fname position.pos_lnum message_suffix
  in
  let* id = add_annotation annotation_document
  in
  let nyi = PP.string @@ Printf.sprintf "NYI[%d]" id
  in
  return nyi


(*
   If enabled (see configuration), surrounds <contents> by a tag and location. Helpful for debugging.

   For example,

     generation_block [%here] (PP.string "Some label") (PP.string "Contents")

   produces

     (* <<<<< source-path:line-number Some label *)
     Contents
     (* >>>>> source-path:line-number Some label *)
*)
let generation_block
    (position : Lexing.position)
    (label    : string         )
    (contents : PP.t t         ) : PP.t t
  =
  let* contents =
    let* () = log position Logging.debug @@ lazy (PP.format "Entering %s" label)
    in
    let* contents
    in
    let* () = log position Logging.debug @@ lazy (PP.format "Exiting %s" label)
    in
    return contents
  in
  let contents = PP.annotate position ~label contents
  in
  if
    Configuration.(get show_generation_blocks)
  then
    let position_string =
      let filename    = position.pos_fname
      and line_number = position.pos_lnum
      in
      Printf.sprintf "%s:%d" filename line_number
    in
    let entry_block =
      Coq.pp_inline_comment @@ PP.separate_horizontally ~separator:PP.space [
        PP.string "<<<<<";
        PP.string position_string;
        PP.string label
      ]
    and exit_block =
      Coq.pp_inline_comment @@ PP.separate_horizontally ~separator:PP.space [
        PP.string ">>>>>";
        PP.string position_string;
        PP.string label
      ]
    in
    return @@ PP.vertical [
      entry_block;
      PP.indent contents;
      exit_block;
    ]
  else
    return contents


(* Computes the document described by f *)
let generate
    (program : Ast.Program.t)
    (f       : 'a t         ) : 'a
  =
  let result, _ =
    (* Add an extra check to f to ensure there are no open frames left *)
    let wrapped_f =
      let* result = f
      and* () = assert_outside_frame
      in
      return result
    in
    Monad.run wrapped_f @@ mk_initial_state program
  in
  match result with
  | Success result -> result
  | Failure error  -> failwith @@ "Error occurred during generation: " ^ error


include Monads.Util.Make(Monad)


(* todo probably best moved elsewhere *)
let pp_inductive_type
     (identifier : PP.t                   )
    ?(parameters : (PP.t * PP.t) list = [])
     (typ        : PP.t                   )
      constructor_generator                 : PP.t t
  =
  let* constructors =
    let result = ref []
    in
    let generate_case
          ?(parameters  : PP.t = PP.empty)
          ?(typ         : PP.t = PP.empty)
           (identifier  : PP.t           )
      =
      result := (identifier, parameters, typ) :: !result;
      return ()
    in
    let* _ = constructor_generator generate_case in
    return @@ List.rev !result
  in
  let first_line =
    let pp_parameters =
      List.map parameters ~f:(
          fun (identifier, typ) ->
          PP.(surround parens @@ separate_horizontally ~separator:space [ identifier; colon; typ ])
        )
    in
    PP.(
      separate_horizontally ~separator:space (
        List.build_list (fun { add; addall; _ } ->
            add @@ string "Inductive";
            add identifier;
            addall pp_parameters;
            if not @@ is_empty typ
            then
              (
                add colon;
                add typ
              );
            add @@ string ":="
          )
      )
    )
  in
  let constructor_lines =
    let pairs =
      List.map constructors ~f:(fun (id, params, typ) ->
          PP.(
            separate_horizontally ~separator:space (
              List.build_list (fun { add; _ } ->
                  add id;
                  if not @@ is_empty params
                  then add params
                )
            ),
            typ
          )
        )
    in
    let longest_left_part =
      Option.value
        ~default:0
        (List.max_elt ~compare:Int.compare @@ List.map ~f:(fun (x, _) -> fst @@ PP.measure x) pairs)
    in
    let make_line (left, right) =
      PP.(
        indent @@ separate_horizontally ~separator:space (
          List.build_list (fun { add; _ } ->
              add @@ string "|";
              add @@ pad_right longest_left_part left;
              if not @@ is_empty right
              then (
                add colon;
                add right
              )
            )
        )
      )
    in
    List.map ~f:make_line pairs
  in
  let result_lines =
    List.build_list (fun { add; addall; _ } ->
        add first_line;
        addall constructor_lines
      )
  in
  return @@ Coq.pp_sentence @@ PP.vertical result_lines


let add_original_definitions (originals : Sail.sail_definition list) : unit t =
  if
    Configuration.(get include_original_code)
  then
    add_comment begin
      PP.paragraphs [
        PP.string "Original Sail code";
        PP.indent @@ PP.vertical begin
          List.map ~f:PPSail.pp_sail_definition originals
        end
      ]
    end
  else
    return ()


let add_original_definition (original : Sail.sail_definition) : unit t =
  add_original_definitions [ original ]


(*
  Adds a PP-level annotation
*)
let pp_annotate
    (location        : Lexing.position)
    (to_be_annotated : PP.t t         ) : PP.t t
  =
  lift ~f:(PP.annotate location) to_be_annotated


let pp_annotate'
    (location  : Lexing.position)
    (label     : string         )
    (annotated : PP.t t         ) : PP.t t
  =
  lift ~f:(PP.annotate location ~label) annotated


let get_program : Ast.Program.t t =
  get program


(* Records that a call to the extern was translated into a foreign call *)
let use_foreign_function (identifier : Ast.Identifier.t) : unit t =
  update foreign_functions (fun used -> Ast.Identifier.Set.add used identifier)


let used_foreign_functions : Ast.Identifier.Set.t t =
  get foreign_functions


(* Runs the computation (the generation of a function definition) with the given type-level variables bound *)
let with_bound_type_level_identifiers (identifiers : Ast.Identifier.Set.t) (computation : 'a t) : 'a t =
  let* outer = get bound_type_level_identifiers
  in
  let* () = put bound_type_level_identifiers (Some identifiers)
  in
  let* result = computation
  in
  let* () = put bound_type_level_identifiers outer
  in
  return result


let get_bound_type_level_identifiers : Ast.Identifier.Set.t option t =
  get bound_type_level_identifiers


let get_signatures : Ast.Signatures.t t =
  get signatures


let get_externs : Ast.Extern.table t =
  let* externs = get externs
  in
  return (Lazy.force externs)


let get_numeric_abbreviations : Ast.Sizes.abbreviations t =
  let* numeric_abbreviations = get numeric_abbreviations
  in
  return (Lazy.force numeric_abbreviations)


let get_value_names : Ast.ValueNames.t t =
  let* value_names = get value_names
  in
  return (Lazy.force value_names)


let get_top_level_integers : Ast.CompileTimeIntegers.top_level t =
  let* top_level_integers = get top_level_integers
  in
  return (Lazy.force top_level_integers)


let get_top_level_strings : Ast.CompileTimeStrings.top_level t =
  let* top_level_strings = get top_level_strings
  in
  return (Lazy.force top_level_strings)


(*
   A miss is correct (the signature is computed afresh) but costs a walk of the body; it is logged,
   so that a change that makes the printer pass copies of the program's definitions shows up.
*)
let get_signature (function_definition : Ast.Definition.Function.t) : Ast.TypeLevelParameters.signature t =
  let* signatures = get signatures
  in
  match Ast.Signatures.lookup signatures function_definition with
  | Some signature -> return signature
  | None           -> begin
      let* () =
        log [%here] Logging.debug @@ lazy (PP.string @@ "signature not in the table, computed afresh: " ^ Ast.Identifier.to_string function_definition.function_name)
      in
      return @@ Ast.TypeLevelParameters.of_function function_definition
    end


let select_definitions (selector : (Sail.sail_definition * Ast.Definition.t, 'a) Ast.Definition.Select.selector) : 'a list t =
  let* program = get program
  in
  return @@ Ast.Definition.Select.select selector program.definitions


(*
   Looks up a definition that satisfies the given predicate.
   See Ast.Definition.Ast for a list of useful predicates.

   If no definition satisfying the predicate can be found, None is returned.
   If more than one definition satisfies the predicate, failure ensues.
*)
let lookup_definition_opt (selector : (Sail.sail_definition * Ast.Definition.t, 'a) Ast.Definition.Select.selector) : 'a option t =
  let* matches = select_definitions selector
  in
  match matches with
  | [ result ] -> return @@ Some result
  | []         -> return None
  | _          -> fail [%here] "expected exactly one matching definition"

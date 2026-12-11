(*
   With (split-vector-registers), splits each register whose type is a vector into one register per element.
   Off by default: the program is left as it is.

   muSail has no type for a vector of values (Katamaran's types have lists, but no indexing),
   so a register

     register cfgs : vector(3, bits(8))

   becomes the registers cfgs__0, cfgs__1 and cfgs__2, of type bits(8), and two functions that
   pick the element's register by its index:

     val cfgs__read : range(0, 2) -> bits(8)
     function cfgs__read(i) = if i == 0 then cfgs__0 else if i == 1 then cfgs__1 else cfgs__2

     val cfgs__write : (range(0, 2), bits(8)) -> unit
     function cfgs__write(i, v) = if i == 0 then cfgs__0 = v else if i == 1 then cfgs__1 = v else cfgs__2 = v

   After Sail's rewrites, a read cfgs[i] is the call plain_vector_access(cfgs, i), and a write
   cfgs[i] = v is the assignment cfgs = plain_vector_update(cfgs, i, v). They become:

     plain_vector_access(cfgs, 1)                  cfgs__1           (an index known at compile time)
     plain_vector_access(cfgs, i)                  cfgs__read(i)
     cfgs = plain_vector_update(cfgs, 1, v)        cfgs__1 = v
     cfgs = plain_vector_update(cfgs, i, v)        cfgs__write(i, v)

   and an assignment of a vector with one value for every element, as in Sail's initialize_registers,
   computes the value once and assigns it to each element:

     cfgs = undefined_vector(3, undefined_bitvector(8))      let element = undefined_bitvector(8) in { cfgs__0 = element; ... }
     cfgs = vector_init(3, x)                                let element = x in { cfgs__0 = element; ... }

   An initial value vector_init(3, x) or undefined_vector(3, x) becomes the initial value x of each element.

   A register is left as it is, and stays a vector, when:
   - the configuration excludes it (see Configuration.is_excluded_register);
   - its length is not a constant;
   - its initial value is not one value for every element;
   - the name of an element or of one of the two functions is taken;
   - the program uses it as a whole anywhere else (passes it to a function, returns it, assigns
     it a vector), also in functions that the configuration ignores, as the whole program is
     type checked again after this rewrite.

   The rewrite adds and removes definitions; it leaves the types of the expressions it changes to
   the recheck_defs that follows it (see sail_plugin/Rewrites.ml).
*)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

module TypeCheck = Libsail.Type_check

open SailExpressions


type vector_register = {
  identifier    : S.id;
  length        : int;
  element_type  : S.typ;
  initial_value : TypeCheck.tannot S.exp option;   (* the initial value of each element *)
  location      : Libsail.Parse_ast.l;             (* of the register's declaration *)
}


let element_identifier (register : S.id) (index : int) : S.id =
  S.mk_id (S.string_of_id register ^ "__" ^ Int.to_string index)

let read_identifier (register : S.id) : S.id =
  S.mk_id (S.string_of_id register ^ "__read")

let write_identifier (register : S.id) : S.id =
  S.mk_id (S.string_of_id register ^ "__write")


(*
   The length and element type of vector(n, T), with n a constant: the type as written, or the type
   that a synonym without parameters stands for (type entries = vector(16, bits(8))). The synonym is
   looked up rather than expanded with Env.expand_synonyms, which would take fresh names from Sail's
   counter and rename the existential sizes of the rest of the program.
*)
let rec vector_type_arguments
    (env  : TypeCheck.Env.t)
    (typ  : S.typ          ) : (int * S.typ) option
  =
  let synonym (identifier : S.id) : (int * S.typ) option =
    match Libsail.Ast_compare.Bindings.find_opt identifier (TypeCheck.Env.get_typ_synonyms env) with
    | Some (quantifier, S.A_aux (A_typ typ, _)) when List.is_empty (S.quant_kopts quantifier) -> vector_type_arguments env typ
    | Some (_, S.A_aux (A_typ _, _))  -> None
    | Some (_, S.A_aux (A_nexp _, _)) -> None
    | Some (_, S.A_aux (A_bool _, _)) -> None
    | None                            -> None
  in
  let S.Typ_aux (unwrapped_type, _) = typ
  in
  match unwrapped_type with
  | Typ_app (constructor, [ A_aux (A_nexp length, _); A_aux (A_typ element_type, _) ]) when String.equal (S.string_of_id constructor) "vector" -> begin
      match constant_of_sail_numeric_expression length with
      | Some length -> Some (Z.to_int length, element_type)
      | None        -> None
    end
  | Typ_app (_, _)       -> None
  | Typ_id identifier    -> synonym identifier
  | Typ_internal_unknown -> None
  | Typ_var _            -> None
  | Typ_fn (_, _)        -> None
  | Typ_bidir (_, _)     -> None
  | Typ_tuple _          -> None
  | Typ_exist (_, _, _)  -> None


(* The value of every element, if the expression is vector_init(n, x) or undefined_vector(n, x) *)
let element_value (expression : TypeCheck.tannot S.exp) : TypeCheck.tannot S.exp option =
  match sail_application_of expression with
  | Some ("vector_init", [ _; value ])      -> Some value
  | Some ("undefined_vector", [ _; value ]) -> Some value
  | Some (_, _)                             -> None
  | None                                    -> None


(* Whether a definition of the program already has the name *)
let is_name_taken
    (env        : TypeCheck.Env.t)
    (identifier : S.id           ) : bool
  =
  let is_bound =
    match TypeCheck.Env.lookup_id identifier env with
    | Register _                        -> true
    | Local (_, _)                      -> true
    | Enum _                            -> true
    | Unbound _                         -> false
  and is_function =
    match TypeCheck.Env.get_val_spec identifier env with
    | _                                         -> true
    | exception Libsail.Type_error.Type_error _ -> false
  in
  is_bound || is_function


(* The type, name and initial value of the register, if the definition declares one *)
let register_declaration
    (definition : TypeCheck.typed_def) : (S.typ * S.id * TypeCheck.tannot S.exp option) option
  =
  let S.DEF_aux (unwrapped_definition, _) = definition
  in
  match unwrapped_definition with
  | DEF_register (DEC_aux (DEC_reg (typ, identifier, initial_value), _)) -> Some (typ, identifier, initial_value)
  | DEF_type _                -> None
  | DEF_constraint _          -> None
  | DEF_fundef _              -> None
  | DEF_mapdef _              -> None
  | DEF_impl _                -> None
  | DEF_let (_, _)            -> None
  | DEF_val _                 -> None
  | DEF_outcome (_, _)        -> None
  | DEF_instantiation (_, _)  -> None
  | DEF_fixity (_, _, _)      -> None
  | DEF_overload (_, _)       -> None
  | DEF_default _             -> None
  | DEF_scattered _           -> None
  | DEF_measure (_, _, _)     -> None
  | DEF_loop_measures (_, _)  -> None
  | DEF_internal_mutrec _     -> None
  | DEF_pragma (_, _)         -> None


(* The register, if the definition declares one whose type is a vector, or why this rewrite cannot split it *)
let vector_register_of
    (env        : TypeCheck.Env.t)
    (definition : TypeCheck.typed_def) : (vector_register, string * string) Result.t option
  =
  match register_declaration definition with
  | None                                     -> None
  | Some (typ, identifier, initial_value) -> begin
      let name = S.string_of_id identifier
      and S.DEF_aux (_, definition_annotation) = definition
      in
      let location = definition_annotation.loc
      in
      match vector_type_arguments env typ with
      | None                         -> None
      | Some _ when Configuration.is_excluded_register name -> None
      | Some (length, element_type) -> begin
          let names = read_identifier identifier :: write_identifier identifier :: List.init length ~f:(element_identifier identifier)
          in
          let initial_value =
            match initial_value with
            | None               -> Ok None
            | Some initial_value -> begin
                match element_value initial_value with
                | Some value -> Ok (Some value)
                | None       -> Error "its initial value is not one value for every element"
              end
          in
          match initial_value, List.find names ~f:(is_name_taken env) with
          | _, _ when length < 1  -> Some (Error (name, "it has no elements"))
          | Error reason, _       -> Some (Error (name, reason))
          | Ok _, Some taken      -> Some (Error (name, Printf.sprintf "the name %s is taken" (S.string_of_id taken)))
          | Ok initial_value, None -> Some (Ok { identifier; length; element_type; initial_value; location })
        end
    end


(* The register that the expression or assignment target names, if it is one of the registers *)
let register_of_expression
    (registers  : vector_register Map.M(String).t)
    (expression : TypeCheck.tannot S.exp         ) : vector_register option
  =
  Option.bind (sail_identifier_of expression) ~f:(fun identifier -> Map.find registers (S.string_of_id identifier))

let register_of_target
    (registers : vector_register Map.M(String).t)
    (target    : TypeCheck.tannot S.lexp        ) : vector_register option
  =
  let S.LE_aux (unwrapped_target, _) = target
  in
  match unwrapped_target with
  | LE_id identifier          -> Map.find registers (S.string_of_id identifier)
  | LE_typ (_, identifier)    -> Map.find registers (S.string_of_id identifier)
  | LE_deref _                -> None
  | LE_tuple _                -> None
  | LE_vector_concat _        -> None
  | LE_vector (_, _)          -> None
  | LE_vector_range (_, _, _) -> None
  | LE_field (_, _)           -> None


(* The index as a number, if it is known at compile time *)
let known_index (index : TypeCheck.tannot S.exp) : int option =
  Option.map (sail_solved_integer_value index) ~f:Z.to_int


(* An expression without type annotations, to be type checked again *)
let mk_exp (unwrapped_expression : TypeCheck.tannot S.exp_aux) : TypeCheck.tannot S.exp =
  S.E_aux (unwrapped_expression, (Libsail.Parse_ast.Unknown, TypeCheck.empty_tannot))

let mk_assignment (target : S.id) (value : TypeCheck.tannot S.exp) : TypeCheck.tannot S.exp =
  mk_exp (E_assign (S.LE_aux (LE_id target, (Libsail.Parse_ast.Unknown, TypeCheck.empty_tannot)), value))

let mk_call (identifier : S.id) (arguments : TypeCheck.tannot S.exp list) : TypeCheck.tannot S.exp_aux =
  S.E_app (identifier, arguments)


(*
   The name for the local that holds the value of every element (see rewrite_accesses): element, or element_1,
   element_2, ... if a definition of the program has the name. A let binding of the name of an enum's constructor
   would match the constructor instead of binding the value.
*)
let element_local (env : TypeCheck.Env.t) : S.id =
  let candidate (index : int) : S.id =
    S.mk_id (if index = 0 then "element" else Printf.sprintf "element_%d" index)
  in
  let rec first_free (index : int) : S.id =
    if is_name_taken env (candidate index) then first_free (index + 1) else candidate index
  in
  first_free 0


(*
   The reads and writes of the registers, in an expression, as reads and writes of their elements.
   An assignment of a vector of one value, undefined_vector(n, x) or vector_init(n, x), computes x once,
   as Sail does, and assigns it to every element through the local named local.
*)
let rewrite_accesses
    (registers  : vector_register Map.M(String).t)
    (local      : S.id                           )
    (expression : TypeCheck.tannot S.exp         ) : TypeCheck.tannot S.exp
  =
  let rewrite_call
      ((identifier, arguments) : S.id * TypeCheck.tannot S.exp list) : TypeCheck.tannot S.exp_aux
    =
    let original = S.E_app (identifier, arguments)
    in
    match S.string_of_id identifier, arguments with
    | "plain_vector_access", [ vector; index ] -> begin
        match register_of_expression registers vector with
        | None          -> original
        | Some register -> begin
            match known_index index with
            | Some index -> E_id (element_identifier register.identifier index)
            | None       -> mk_call (read_identifier register.identifier) [ index ]
          end
      end
    | _, _ -> original
  in
  let rewrite_assignment
      ((target, value) : TypeCheck.tannot S.lexp * TypeCheck.tannot S.exp) : TypeCheck.tannot S.exp_aux
    =
    let original = S.E_assign (target, value)
    in
    match register_of_target registers target with
    | None          -> original
    | Some register -> begin
        let elements = List.init register.length ~f:(element_identifier register.identifier)
        in
        match sail_application_of value with
        | Some ("plain_vector_update", [ vector; index; element ]) -> begin
            match register_of_expression registers vector with
            | Some updated when String.equal (S.string_of_id updated.identifier) (S.string_of_id register.identifier) -> begin
                match known_index index with
                | Some index -> E_assign (S.LE_aux (LE_id (element_identifier register.identifier index), (Libsail.Parse_ast.Unknown, TypeCheck.empty_tannot)), element)
                | None       -> mk_call (write_identifier register.identifier) [ index; element ]
              end
            | Some _ | None -> original
          end
        | Some ("undefined_vector", [ _; element ])
        | Some ("vector_init", [ _; element ]) -> begin
            let pattern = S.P_aux (P_id local, (Libsail.Parse_ast.Unknown, TypeCheck.empty_tannot))
            in
            E_let (pattern, element, mk_exp (E_block (List.map elements ~f:(fun target -> mk_assignment target (mk_exp (E_id local))))))
          end
        | Some (_, _) | None -> original
      end
  in
  Libsail.Rewriter.fold_exp
    { Libsail.Rewriter.id_exp_alg with e_app = rewrite_call; e_assign = rewrite_assignment }
    expression


(* Applies the rewrite to every expression of the program *)
let rewrite_expressions
    (rewrite : TypeCheck.tannot S.exp -> TypeCheck.tannot S.exp)
    (ast     : TypeCheck.typed_ast                             ) : TypeCheck.typed_ast
  =
  Libsail.Rewriter.rewrite_ast_base { Libsail.Rewriter.rewriters_base with rewrite_exp = (fun _ expression -> rewrite expression) } ast


(* The registers that an expression of the program still names, read, written or referred to *)
let named_registers
    (registers : vector_register Map.M(String).t)
    (ast       : TypeCheck.typed_ast            ) : Base.Set.M(Base.String).t
  =
  let named = ref (Base.Set.empty (module Base.String))
  in
  let note (identifier : S.id) : unit =
    let name = S.string_of_id identifier
    in
    if Map.mem registers name then named := Base.Set.add !named name
  in
  let _ : TypeCheck.typed_ast =
    rewrite_expressions
      (Libsail.Rewriter.fold_exp
         {
           Libsail.Rewriter.id_exp_alg with
           e_id   = (fun identifier -> note identifier; S.E_id identifier);
           e_ref  = (fun identifier -> note identifier; S.E_ref identifier);
           le_id  = (fun identifier -> note identifier; S.LE_id identifier);
           le_typ = (fun (typ, identifier) -> note identifier; S.LE_typ (typ, identifier));
         })
      ast
  in
  !named


(* The definitions of the element registers and of the functions that read and write them, type checked *)
let split_definitions
    (context  : Libsail.Initial_check.ctx)
    (env      : TypeCheck.Env.t          )
    (register : vector_register          ) : TypeCheck.typed_def list * Libsail.Initial_check.ctx * TypeCheck.Env.t
  =
  let name           = S.string_of_id register.identifier
  and element_type   = S.string_of_typ register.element_type
  and last           = register.length - 1
  in
  (*
     if i == 0 then case(0) else if i == 1 then case(1) else ... case(last): Sail's own rewrites
     have already replaced the patterns that are numbers, so the functions compare instead of matching
  *)
  let cases (case : int -> string) : string =
    List.fold_right (List.init last ~f:Fn.id) ~init:(case last) ~f:(fun index rest ->
        Printf.sprintf "if i == %d then %s else %s" index (case index) rest)
  in
  let sources =
    List.concat [
      List.init register.length ~f:(fun index -> Printf.sprintf "register %s__%d : %s" name index element_type);
      [
        Printf.sprintf "val %s__read : range(0, %d) -> %s" name last element_type;
        Printf.sprintf "function %s__read(i) = %s" name (cases (fun index -> Printf.sprintf "%s__%d" name index));
        Printf.sprintf "val %s__write : (range(0, %d), %s) -> unit" name last element_type;
        Printf.sprintf "function %s__write(i, v) = %s" name (cases (fun index -> Printf.sprintf "%s__%d = v" name index));
      ]
    ]
  in
  (* Sail parses one definition at a time *)
  let untyped_definitions, context =
    List.fold sources ~init:([], context) ~f:(fun (definitions, context) source ->
        let parsed, context = Libsail.Initial_check.defs_of_string __POS__ context source
        in
        (definitions @ parsed, context))
  in
  let definitions, env = TypeCheck.check_defs env untyped_definitions
  in
  (*
     The definitions are parsed from strings, so their locations are in none of the model's files:
     everything in them is generated from the register's declaration instead
  *)
  let relocate (definition : TypeCheck.typed_def) : TypeCheck.typed_def =
    let generated (_ : Libsail.Parse_ast.l) : Libsail.Parse_ast.l =
      Libsail.Parse_ast.Generated register.location
    in
    let rewriters =
      {
        Libsail.Rewriter.rewriters_base with
        rewrite_exp = (fun _ expression -> S.locate generated expression);
        rewrite_pat = (fun _ pattern -> S.locate_pat generated pattern);
      }
    in
    let S.DEF_aux (unwrapped_definition, definition_annotation) = rewriters.rewrite_def rewriters definition
    in
    S.DEF_aux (unwrapped_definition, { definition_annotation with loc = generated definition_annotation.loc })
  in
  (* the initial values, which the source leaves out, are those of the vector's elements *)
  let with_initial_value (definition : TypeCheck.typed_def) : TypeCheck.typed_def =
    let S.DEF_aux (unwrapped_definition, definition_annotation) = definition
    in
    match unwrapped_definition, register.initial_value with
    | DEF_register (DEC_aux (DEC_reg (typ, identifier, None), annotation)), Some value ->
       S.DEF_aux (DEF_register (DEC_aux (DEC_reg (typ, identifier, Some value), annotation)), definition_annotation)
    | _, _ -> definition
  in
  (List.map definitions ~f:(fun definition -> with_initial_value @@ relocate definition), context, env)


let split_registers
    (context     : Libsail.Initial_check.ctx       )
    (effect_info : Libsail.Effects.side_effect_info)
    (env         : TypeCheck.Env.t                 )
    (ast         : TypeCheck.typed_ast             ) : Libsail.Initial_check.ctx * TypeCheck.typed_ast * Libsail.Effects.side_effect_info * TypeCheck.Env.t
  =
  let keep (name : string) (reason : string) : unit =
    Logging.warning [%here] @@ lazy (PP.format "Kept the vector register %s as it is, as muSail cannot represent it: %s" name reason)
  in
  let candidates =
    List.fold ast.defs ~init:(Map.empty (module String)) ~f:(fun candidates definition ->
        match vector_register_of env definition with
        | None                      -> candidates
        | Some (Error (name, reason)) -> keep name reason; candidates
        | Some (Ok register)        -> Map.set candidates ~key:(S.string_of_id register.identifier) ~data:register)
  in
  (* the registers that the program uses only through reads and writes of elements, and the program with those rewritten *)
  let local = element_local env
  in
  let rec split (registers : vector_register Map.M(String).t) : vector_register Map.M(String).t * TypeCheck.typed_ast =
    let rewritten = rewrite_expressions (rewrite_accesses registers local) ast
    in
    let used_as_a_whole = named_registers registers rewritten
    in
    if
      Base.Set.is_empty used_as_a_whole
    then
      (registers, rewritten)
    else begin
      Base.Set.iter used_as_a_whole ~f:(fun name -> keep name "the program uses it as a whole");
      split (Map.filter_keys registers ~f:(fun name -> not (Base.Set.mem used_as_a_whole name)))
    end
  in
  if
    Map.is_empty candidates
  then
    (context, ast, effect_info, env)
  else begin
    let registers, rewritten = split candidates
    in
    let context, env, definitions =
      List.fold rewritten.defs ~init:(context, env, []) ~f:(fun (context, env, definitions) definition ->
          let register =
            Option.bind (register_declaration definition) ~f:(fun (_, identifier, _) -> Map.find registers (S.string_of_id identifier))
          in
          match register with
          | Some register -> begin
              let split, context, env = split_definitions context env register
              in
              (context, env, List.rev_append split definitions)
            end
          | None -> (context, env, definition :: definitions))
    in
    (context, { rewritten with defs = List.rev definitions }, effect_info, env)
  end


(* Splits the vector registers when (split-vector-registers) is on; leaves the program as it is otherwise *)
let rewrite
    (context     : Libsail.Initial_check.ctx       )
    (effect_info : Libsail.Effects.side_effect_info)
    (env         : TypeCheck.Env.t                 )
    (ast         : TypeCheck.typed_ast             ) : Libsail.Initial_check.ctx * TypeCheck.typed_ast * Libsail.Effects.side_effect_info * TypeCheck.Env.t
  =
  if
    Configuration.(get split_vector_registers)
  then
    split_registers context effect_info env ast
  else
    (context, ast, effect_info, env)

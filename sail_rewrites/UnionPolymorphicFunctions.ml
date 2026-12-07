(*
   Functions polymorphic in the type parameter of a union that the translation specialises (see UnionTypes):

     function is_load forall ('a : Type) . (access : Access('a)) -> bool = ...

   muSail has no unions with type parameters, so such a function cannot be one muSail function either.
   This rewrite makes it monomorphic before translation:

   - Used at no more types than the setting polymorphic-function-max-copies (2 by default; the shape of a
     width family counts as one type, see UnionTypes.family_shape): one copy per type, type-checked again.
     With one type, the copy keeps the function's name and takes its place.
     With several, each copy has a suffix (is_val_bool), and the calls go to the copy at their type.
   - Used at more types: its calls are inlined.

   A copy is placed next to the function, or later, after the types that its type argument mentions
   (see Copy.position).

   A function with several copies, or whose calls are inlined, stays as it is, so that the program still
   type-checks if one of its calls cannot be specialised; the translation leaves it out (see
   SailToNanosail.UnionInstances), and reports a call to it that is left.
*)
open ExtBase


module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_util
end

module UnionTypes = UnionTypes


module Copy = struct
  type t =
    {
      shape       : S.typ_arg list         ;  (* the type argument, or a width family's shape *)
      identifier  : S.id                   ;  (* the copy's name: the function's own if it has one copy *)
      definitions : Sail.sail_definition list;  (* its val spec and function *)
      position    : int option             ;
      (*
         None: placed next to the function's val spec and function (see place_copies).
         Some index: placed after the Sail definition with that index, because a type that the shape
         mentions is defined after the function: a model may define a function polymorphic in Access('a)
         before the type it is called at, Access(payload); next to the function, the copy would mention
         payload before its definition.
      *)
    }
end


type t =
  {
    environment : Libsail.Type_check.Env.t option;
    polymorphic : S.id list;  (* the functions polymorphic in a type over a specialised union *)
    inlined     : (Sail.type_annotation S.pat * Sail.type_annotation S.exp) Identifier.Map.t;  (* see inlined_function *)
    copies      : Copy.t list Identifier.Map.t;  (* see place_copies *)
    copy_errors : string Identifier.Map.t;  (* why a function used at few enough types to be copied could not be; its calls are inlined instead *)
  }


(*
   The copies of each function polymorphic in a type over a specialised union, and the functions whose calls are inlined.
   should_ignore tells which definitions the configuration ignores.
   is_sum_union tells which unions the configuration translates to sums (these are not specialised).
*)
let collect
    (definitions   : Sail.sail_definition list   )
    (environment   : Libsail.Type_check.env      )
    (should_ignore : Sail.sail_definition -> bool)
    (is_sum_union  : Identifier.t -> bool        ) : t
  =
  let open UnionTypes
  in
  let environment' = Some environment
  in
  let indexed_definitions = indexed_definitions definitions should_ignore
  in
  let type_positions = type_positions indexed_definitions
  in
  let unions = specialised_unions indexed_definitions is_sum_union
  in
  let polymorphic_over_union = polymorphic_over_unions indexed_definitions unions
  in
  let is_polymorphic_over_union (identifier : S.id) =
    List.exists polymorphic_over_union ~f:(fun (identifier', _, _, _) -> String.equal (S.string_of_id identifier) (S.string_of_id identifier'))
  in
  (* the single clause of each such function, and the index of its definition *)
  let clauses : (string * (int * (Sail.type_annotation S.pat * Sail.type_annotation S.exp))) list =
    List.filter_map indexed_definitions ~f:(fun (index, definition) ->
        let S.DEF_aux (unwrapped_definition, _annotation) = definition
        in
        match unwrapped_definition with
        | DEF_fundef (FD_aux (FD_function (_, _, [ FCL_aux (FCL_funcl (identifier, Pat_aux (Pat_exp (pattern, body), _)), _) ]), _))
          when is_polymorphic_over_union identifier -> Some (S.string_of_id identifier, (index, (pattern, body)))
        | DEF_type _ | DEF_fundef _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_val _ | DEF_outcome _ | DEF_instantiation _
        | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
        | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> None
      )
  in
  (* the types each such function is called at, as shapes (a width family's shape for a bitvector type) *)
  let call_types : (string, S.typ_arg list) Stdlib.Hashtbl.t = Stdlib.Hashtbl.create 4
  in
  let record_call (identifier : S.id) (expression : Sail.type_annotation S.exp) : unit =
    match List.find polymorphic_over_union ~f:(fun (identifier', _, _, _) -> String.equal (S.string_of_id identifier) (S.string_of_id identifier')) with
    | None                       -> ()
    | Some (_, type_kid, _, _) -> begin
        match Libsail.Ast_compare.KBindings.find_opt type_kid (try Libsail.Type_check.instantiation_of expression with _ -> Libsail.Ast_compare.KBindings.empty) with
        | None          -> ()
        | Some argument -> begin
            let argument = normalise_type_argument environment' argument
            in
            let shape =
              match family_shape [ argument ] with
              | Some (shape, _) -> shape
              | None            -> [ argument ]
            in
            let name = S.string_of_id identifier
            in
            let known = Stdlib.Hashtbl.find_all call_types name
            in
            if not (List.exists known ~f:(fun shape' -> String.equal (key_of_type_arguments shape') (key_of_type_arguments shape)))
            then Stdlib.Hashtbl.add call_types name shape
          end
      end
  in
  List.iter indexed_definitions ~f:(fun (_, definition) ->
      let S.DEF_aux (unwrapped_definition, _annotation) = definition
      in
      match unwrapped_definition with
      | DEF_fundef (FD_aux (FD_function (_, _, function_clauses), _)) -> begin
          List.iter function_clauses ~f:(fun (S.FCL_aux (FCL_funcl (_, S.Pat_aux (clause, _)), _)) ->
              let body =
                match clause with
                | Pat_exp (_, body)     -> body
                | Pat_when (_, _, body) -> body
              in
              let algebra =
                { Libsail.Rewriter.id_exp_alg with
                  e_aux = (fun (unwrapped_expression, annotation) ->
                      let expression = S.E_aux (unwrapped_expression, annotation)
                      in
                      begin
                        match unwrapped_expression with
                        | E_app (identifier, _) -> record_call identifier expression
                        | _                     -> ()
                      end;
                      expression) }
              in
              ignore (Libsail.Rewriter.fold_exp algebra body : Sail.type_annotation S.exp)
            )
        end
      | DEF_type _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_val _ | DEF_outcome _ | DEF_instantiation _
      | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
      | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> ()
    );
  (*
     The copies of a function at the shapes it is called at: a val spec and a function, with the type variable
     replaced by the shape (and the family's index, if any, quantified), type-checked in the global environment.
  *)
  let make_copies
      ((identifier, type_kid, type_quantifier, typ) : S.id * S.kid * S.typquant * S.typ)
      (shapes                                         : S.typ_arg list list            ) : (Copy.t list, string) Result.t
    =
    match List.Assoc.find clauses ~equal:String.equal (S.string_of_id identifier), environment' with
    | None, _                               -> Error "the function does not have exactly one clause without guard"
    | _, None                               -> Error "no type environment"
    | Some (function_position, (pattern, body)), Some environment -> begin
        let single = List.length shapes = 1
        in
        let copy (shape : S.typ_arg list) : (Copy.t, string) Result.t =
          match shape with
          | [ argument ] -> begin
              let copy_identifier =
                if single
                then identifier
                else S.mk_id (S.string_of_id identifier ^ "_" ^ suffix_of_type_arguments ~family_index:true shape)
              in
              (* Sail refuses to declare a function twice: a copy that keeps the name is checked under another, then renamed *)
              let checked_identifier = S.mk_id (S.string_of_id copy_identifier ^ "__nanosail_copy")
              in
              let rename (definition : Sail.sail_definition) : Sail.sail_definition =
                let S.DEF_aux (unwrapped_definition, definition_annotation) = definition
                in
                let unwrapped_definition =
                  match unwrapped_definition with
                  | DEF_val (VS_aux (VS_val_spec (schema, _, extern), annotation)) -> S.DEF_val (VS_aux (VS_val_spec (schema, copy_identifier, extern), annotation))
                  | DEF_fundef (FD_aux (FD_function (recursive, annotation_option, function_clauses), annotation)) -> begin
                      let rename_clause (S.FCL_aux (FCL_funcl (_, clause), clause_annotation)) =
                        S.FCL_aux (FCL_funcl (copy_identifier, clause), clause_annotation)
                      in
                      S.DEF_fundef (FD_aux (FD_function (recursive, annotation_option, List.map ~f:rename_clause function_clauses), annotation))
                    end
                  | other -> other
                in
                S.DEF_aux (unwrapped_definition, definition_annotation)
              in
              let quantifier =
                let others =
                  List.filter type_quantifier ~f:(fun (S.QI_aux (item, _)) ->
                      match item with
                      | QI_id kinded_id    -> Libsail.Ast_compare.Kid.compare (S.kopt_kid kinded_id) type_kid <> 0
                      | QI_constraint _    -> true
                    )
                in
                if Libsail.Ast_compare.KidSet.mem family_index_kid (S.tyvars_of_typ_arg argument)
                then S.mk_qi_id K_int family_index_kid :: others
                else others
              in
              let typ' = S.typ_subst type_kid argument typ
              in
              let val_spec =
                S.mk_val_spec (VS_val_spec (S.mk_typschm quantifier typ', checked_identifier, None))
              (* the type variable also goes in the annotations of the pattern and body (see substitute_in_pattern_annotations) *)
              and fundef =
                let pattern = substitute_in_pattern_annotations type_kid argument @@ Libsail.Type_check.strip_pat pattern
                and body    = substitute_in_expression_annotations type_kid argument @@ Libsail.Type_check.strip_exp body
                in
                S.mk_fundef [ S.mk_funcl checked_identifier pattern body ]
              in
              match Libsail.Type_check.check_defs environment [ val_spec; fundef ] with
              | (definitions, _)        -> begin
                  (* after the function and after the types the shape mentions, as a union's copies (see make_instances) *)
                  let position =
                    let positions_of_types =
                      List.filter_map ~f:(fun identifier -> Identifier.Map.find type_positions (identifier_of_sail_id identifier)) @@
                        List.concat_map ~f:type_identifiers_in_type_argument shape
                    in
                    let last = List.fold_left positions_of_types ~init:function_position ~f:Int.max
                    in
                    if last > function_position then Some last else None
                  in
                  Ok { Copy.shape; identifier = copy_identifier; definitions = List.map ~f:rename definitions; position }
                end
              | exception exception_    -> Error (Printf.sprintf "the copy at %s does not type-check: %s" (key_of_type_arguments shape) (describe_exception exception_))
            end
          | [] | _ :: _ :: _ -> Error "a shape with other than one type argument"
        in
        Base.Result.all @@ List.map ~f:copy shapes
      end
  in
  let copies, inlined_names, copy_errors =
    List.fold polymorphic_over_union ~init:(Identifier.Map.empty, [], Identifier.Map.empty) ~f:(fun (copies, inlined_names, copy_errors) ((identifier, _, _, _) as function_) ->
        let shapes = List.rev (Stdlib.Hashtbl.find_all call_types (S.string_of_id identifier))
        in
        if List.length shapes >= 1 && List.length shapes <= Configuration.(get polymorphic_function_maximum_copies)
        then begin
          match make_copies function_ shapes with
          | Ok made      -> (Identifier.Map.overwrite copies ~key:(identifier_of_sail_id identifier) ~data:made, inlined_names, copy_errors)
          | Error reason -> (copies, S.string_of_id identifier :: inlined_names, Identifier.Map.overwrite copy_errors ~key:(identifier_of_sail_id identifier) ~data:reason)
        end
        else (copies, S.string_of_id identifier :: inlined_names, copy_errors)
      )
  in
  let inlined =
    List.fold clauses ~init:Identifier.Map.empty ~f:(fun map (name, (_index, clause)) ->
        if List.mem inlined_names name ~equal:String.equal
        then Identifier.Map.overwrite map ~key:(Identifier.mk name) ~data:clause
        else map
      )
  in
  {
    environment = environment';
    polymorphic = List.map polymorphic_over_union ~f:(fun (identifier, _, _, _) -> identifier);
    inlined;
    copies;
    copy_errors;
  }


(* The parameter pattern and body of a function whose calls are inlined (see collect) *)
let inlined_function
    (functions  : t   )
    (identifier : S.id) : (Sail.type_annotation S.pat * Sail.type_annotation S.exp) option
  =
  Identifier.Map.find functions.inlined (UnionTypes.identifier_of_sail_id identifier)


(* Why the function could not be copied per type, if it was used at few enough types to be copied and copying failed *)
let copy_error
    (functions  : t   )
    (identifier : S.id) : string option
  =
  Identifier.Map.find functions.copy_errors (UnionTypes.identifier_of_sail_id identifier)


let is_polymorphic
    (functions  : t   )
    (identifier : S.id) : bool
  =
  List.exists functions.polymorphic ~f:(fun identifier' -> String.equal (S.string_of_id identifier) (S.string_of_id identifier'))


(*
   A call to a function with several copies is a call to the copy at the call's type: its name, and its type scheme
   (which the call's environment does not know yet). None if the function has one copy (it keeps its name) or none.
*)
let renamed_call
    (functions       : t                         )
    (identifier      : S.id                      )
    (expression      : Sail.type_annotation S.exp) : (S.id * S.typquant * S.typ) option
  =
  match Identifier.Map.find functions.copies (UnionTypes.identifier_of_sail_id identifier) with
  | None | Some [] | Some [ _ ] -> None
  | Some copies -> begin
      let instantiated =
        try Some (Libsail.Ast_compare.KBindings.bindings (Libsail.Type_check.instantiation_of expression)) with _ -> None
      in
      match instantiated with
      | Some [ (_, argument) ] -> begin
          let argument = UnionTypes.normalise_type_argument functions.environment argument
          in
          let shape =
            match UnionTypes.family_shape [ argument ] with
            | Some (shape, _) -> shape
            | None            -> [ argument ]
          in
          List.find_map copies ~f:(fun (copy : Copy.t) ->
              if String.equal (UnionTypes.key_of_type_arguments shape) (UnionTypes.key_of_type_arguments copy.shape)
              then
                List.find_map copy.definitions ~f:(fun (S.DEF_aux (definition, _)) ->
                    match definition with
                    | DEF_val (VS_aux (VS_val_spec (TypSchm_aux (TypSchm_ts (type_quantifier, typ), _), _, _), _)) -> Some (copy.identifier, type_quantifier, typ)
                    | _ -> None
                  )
              else None
            )
        end
      | Some _ | None -> None
    end


(*
   Rewrites each call to a function polymorphic in a type over a specialised union (see collect),
   which muSail cannot define once for all types:

   - The function has several copies, one per type: the call goes to the copy at the call's type.

       is_val(r)    with r : Res(bool)    becomes    is_val_bool(r)

   - The function's calls are inlined: the call becomes the function's parameter pattern and body,

       MemoryOpResult_drop_meta(r)    becomes    let r' : ... = r in match r' { MemValue((v, m)) => MemValue(v), ... }

     type-checked again at the call's type in the call's environment, so that the union instances are those
     of the call. The function's type variables are replaced by the call's type arguments in the annotations
     of the pattern and body (see UnionTypes.substitute_in_pattern_annotations).

   - The function has one copy: the call stays, as the copy keeps the function's name.

   A call that does not type-check, inlined or as a call to a copy, stays as it is, but no definition has its name:
   the result lists these calls with Sail's reason, so that the caller is reported as not translated.
*)
let specialise_calls
    (functions       : t                                 )
    (expression      : Sail.type_annotation S.exp        ) : Sail.type_annotation S.exp * string list
  =
  let module TypeCheck = Libsail.Type_check
  in
  let failures : string list ref = ref []
  in
  let fail (identifier : S.id) (what : string) (exception_ : exn) (original : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
    failures := Printf.sprintf "%s %s: %s" what (S.string_of_id identifier) (UnionTypes.describe_exception exception_) :: !failures;
    original
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : Sail.type_annotation S.annot  ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match unwrapped_expression with
    | S.E_app (identifier, arguments) when Option.is_some (renamed_call functions identifier original) -> begin
        (* a call to a function with a copy per type: a call to the copy at the call's type *)
        match renamed_call functions identifier original with
        | None -> original
        | Some (copy_identifier, type_quantifier, typ) -> begin
            let typed (argument : Sail.type_annotation S.exp) : S.uannot S.exp =
              Libsail.Ast_util.mk_exp (S.E_typ (TypeCheck.typ_of argument, TypeCheck.strip_exp argument))
            in
            let environment = TypeCheck.Env.update_val_spec copy_identifier (type_quantifier, typ) (TypeCheck.env_of_annot annotation)
            in
            try TypeCheck.check_exp environment (Libsail.Ast_util.mk_exp (S.E_app (copy_identifier, List.map ~f:typed arguments))) (TypeCheck.typ_of_annot annotation)
            with exception_ -> fail identifier "the call to a copy of" exception_ original
          end
      end
    | S.E_app (identifier, arguments) -> begin
        match inlined_function functions identifier with
        | None                   -> original
        | Some (pattern, body) -> begin
            (* each argument with its type, as the body's match needs to know the type of what it matches *)
            let typed (argument : Sail.type_annotation S.exp) : S.uannot S.exp =
              Libsail.Ast_util.mk_exp (S.E_typ (TypeCheck.typ_of argument, TypeCheck.strip_exp argument))
            in
            let argument =
              match arguments with
              | [ single ] -> typed single
              | several    -> Libsail.Ast_util.mk_exp (S.E_tuple (List.map ~f:typed several))
            in
            (* the type arguments of the call, e.g., 'a := payload for is_load(x) with x : Access(payload) *)
            let type_arguments : (S.kid * S.typ_arg) list =
              let instantiation =
                try Libsail.Ast_compare.KBindings.bindings (TypeCheck.instantiation_of original) with _ -> []
              in
              List.filter instantiation ~f:(fun (_kid, S.A_aux (argument, _location)) ->
                  match argument with
                  | A_typ _            -> true
                  | A_nexp _ | A_bool _ -> false
                )
            in
            let pattern =
              List.fold type_arguments ~init:(TypeCheck.strip_pat pattern) ~f:(fun pattern (kid, argument) ->
                  UnionTypes.substitute_in_pattern_annotations kid argument pattern)
            and body =
              List.fold type_arguments ~init:(TypeCheck.strip_exp body) ~f:(fun body (kid, argument) ->
                  UnionTypes.substitute_in_expression_annotations kid argument body)
            in
            (*
               annotated with the call's type: the body is often a match, whose type Sail cannot infer
               where the call was an argument, as the recheck of the program must
            *)
            let inlined =
              Libsail.Ast_util.mk_exp (S.E_typ (TypeCheck.typ_of_annot annotation, Libsail.Ast_util.mk_exp (S.E_let (pattern, argument, body))))
            in
            try TypeCheck.check_exp (TypeCheck.env_of_annot annotation) inlined (TypeCheck.typ_of_annot annotation)
            with exception_ -> fail identifier "the inlined call to" exception_ original
          end
      end
    | _ -> original
  in
  let result =
    Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression
  in
  (result, List.rev !failures)



(*
   Whether the function stays polymorphic in the program: it has several copies, or its calls are inlined.
   A function with one copy is replaced by it.
*)
let stays_polymorphic
    (functions  : t   )
    (identifier : S.id) : bool
  =
  is_polymorphic functions identifier
  && begin
    match Identifier.Map.find functions.copies (UnionTypes.identifier_of_sail_id identifier) with
    | Some [ _ ]                    -> false
    | Some ([] | _ :: _ :: _) | None -> true
  end


(*
   Places the copies of each function among the definitions:
   - in place: the copies' val specs after the function's val spec, and their functions after its function;
     a single copy keeps the function's name and replaces it;
   - after the definition with index Copy.position, for a copy that mentions a type defined after the function.
*)
let place_copies
    (functions   : t                        )
    (definitions : Sail.sail_definition list) : Sail.sail_definition list
  =
  let in_place (definition : Sail.sail_definition) : Sail.sail_definition list =
    match Option.bind (UnionTypes.definition_name definition) ~f:(fun name -> Identifier.Map.find functions.copies (Identifier.mk name)) with
    | None        -> [ definition ]
    | Some copies -> begin
        let same_kind (definition' : Sail.sail_definition) : bool =
          Bool.equal (UnionTypes.is_val_spec definition') (UnionTypes.is_val_spec definition)
        in
        let copies_here =
          List.concat_map copies ~f:(fun (copy : Copy.t) ->
              match copy.position with
              | None   -> List.filter copy.definitions ~f:same_kind
              | Some _ -> []
            )
        in
        match copies with
        | [ _ ]                   -> copies_here
        | [] | _ :: _ :: _        -> definition :: copies_here
      end
  in
  let after (index : int) : Sail.sail_definition list =
    List.concat_map (Identifier.Map.data functions.copies) ~f:(fun copies ->
        List.concat_map copies ~f:(fun (copy : Copy.t) ->
            match copy.position with
            | Some position when position = index -> copy.definitions
            | Some _ | None                        -> []
          )
      )
  in
  List.concat @@ List.mapi definitions ~f:(fun index definition -> in_place definition @ after index)


(*
   Specialises the calls in the body of each translated function, copies included, but not in the functions
   that stay polymorphic: the translation leaves those out.
*)
let specialise_bodies
    (functions : t                  )
    (ast       : Libsail.Type_check.typed_ast) : Libsail.Type_check.typed_ast
  =
  let specialise_clause (clause : Libsail.Type_check.tannot S.funcl) : Libsail.Type_check.tannot S.funcl =
    let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (unwrapped_clause, clause_annotation)), annotation) = clause
    in
    match unwrapped_clause with
    | Pat_when (_, _, _)         -> clause
    | Pat_exp (parameters, body) -> begin
        if
          stays_polymorphic functions identifier
        then
          clause
        else begin
          let body, failures = specialise_calls functions body
          in
          List.iter failures ~f:(fun failure ->
              Logging.warning [%here] @@ lazy (PP.format "Could not specialise a call in %s, so it is not translated: %s" (S.string_of_id identifier) failure));
          S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (Pat_exp (parameters, body), clause_annotation)), annotation)
        end
      end
  in
  FunctionClauses.rewrite_clauses specialise_clause ast


let rewrite
    (context     : Libsail.Initial_check.ctx       )
    (effect_info : Libsail.Effects.side_effect_info)
    (env         : Libsail.Type_check.Env.t        )
    (ast         : Libsail.Type_check.typed_ast    ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  let functions = collect ast.defs env IgnoredDefinitions.should_ignore UnionTypes.is_sum
  in
  Identifier.Map.iteri functions.copy_errors ~f:(fun ~key ~data ->
      Logging.warning [%here] @@ lazy (PP.format "Could not copy %s per type, so its calls are inlined instead: %s" (Identifier.to_string key) data));
  let ast = specialise_bodies functions { ast with defs = place_copies functions ast.defs }
  in
  (context, ast, effect_info, env)

(*
   A Sail-to-Sail rewrite that enumerates sizes known only at run time, when the configuration asks for it
   (enumerate-runtime-sizes, see Configuration.runtime_size_enumeration).

   A size known only at run time is an existential size variable, such as the width of sail-riscv's LOAD
   instruction, a field of type word_width = {1, 2, 4, 8}:

     function clause execute LOAD(imm, rs1, rd, is_unsigned, width) = {
       ...
       match vmem_read(rs1, offset, width, Load(Data), false, false, false) {     // bits(8 * width)
         Ok(data) => { X(rd) = extend_value(is_unsigned, data); RETIRE_SUCCESS },
         Err(e) => e,
       }
     }

   Sail types width as int('ex#) with 'ex# in {1, 2, 4, 8}. Rocq cannot name 'ex#: the translation would give
   execute_LOAD an implicit argument {kid__ex# : nat} that no caller can supply. This rewrite copies the statements
   that depend on the size once per value it can take, with the value in place of the variable, as Katamaran's
   hand-written RiscvPmp does:

     if width == 1 then { match vmem_read(rs1, offset, 1, ...) { ... } }
     else if width == 2 then { match vmem_read(rs1, offset, 2, ...) { ... } }
     else if width == 4 then { ... }
     else if width == 8 then { ... }
     else { assert(false, "..."); exit(()) }

   * The variables considered are those that a function parameter, a let or a match arm binds, whose type is
     int('ex#) for an existential size variable 'ex# (Sail names these with a #), and whose size appears in the
     type of an expression that is not an integer or a boolean (a bitvector, a call's result, ...).
     A size used only as an integer needs no copies: muSail's ty.int has no index.
   * The copies cover the statements of the binder's body from the first one that uses the variable to the end of the
     one that contains its last use; when all uses are in the body of a let, they cover that body instead.
   * The values are those Sail's solver does not rule out, between the bounds it proves. A size with more values than
     enumerate-runtime-sizes-max-values (or without bounds) is left as it is.
   * A variable that the copied statements bind again or assign is left as it is.

   Each changed function is type-checked again. When a size is left as it is or the function does not type-check,
   the function keeps its original code, with a warning; the reason is also added to the message of the function
   if it is not translated (see failure_of).
*)
open ExtBase

module S        = Libsail.Ast
module U        = Libsail.Ast_util
module IdSet    = Libsail.Ast_compare.IdSet
module KidSet   = Libsail.Ast_compare.KidSet
module Rewriter = Libsail.Rewriter
module TC       = Libsail.Type_check
module Env      = Libsail.Type_check.Env


(* Why the sizes of a function were left as they are, by function name; read by the translation for its messages *)
let failures : (string, string) Base.Hashtbl.t = Base.Hashtbl.create (module Base.String)

let failure_of (function_name : string) : string option =
  Base.Hashtbl.find failures function_name


(* The number of enumerations made in the clause being rewritten, so that an unchanged clause is not type-checked again *)
let enumerations : int ref = ref 0


(* An expression or a size whose problem keeps a function's sizes as they are *)
exception Left_as_is of string


(* What the rewrite distinguishes in an expression: a use of a variable (x), a let or a block, or anything else *)
type shape =
  | Variable_use of S.id
  | Let_or_block
  | Other

let shape (unwrapped : 'a S.exp_aux) : shape =
  match unwrapped with
  | E_id identifier -> Variable_use identifier
  | E_let _ | E_block _ -> Let_or_block
  | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _ | E_cons _
  | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _ | E_assert _
  | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _ | E_constraint _
  | E_exit _ | E_throw _ | E_typ _ | E_if _ | E_match _ | E_var _ | E_try _ -> Other

let same_identifier (identifier_1 : S.id) (identifier_2 : S.id) : bool =
  Int.equal (Libsail.Ast_compare.Id.compare identifier_1 identifier_2) 0


let is_existential (kid : S.kid) : bool =
  String.contains (U.string_of_kid kid) '#'


(* The existential size variable of an integer type int('ex#), if it is one *)
let existential_size (environment : Env.t) (typ : S.typ) : S.kid option =
  match TC.destruct_atom_nexp environment typ with
  | Some (S.Nexp_aux (Nexp_var kid, _)) when is_existential kid -> Some kid
  | Some _ | None                                               -> None
  | exception _                                                 -> None


(* Whether the type is an integer or a boolean type (or an existential or tuple of those), which muSail does not index *)
let rec is_integer_or_boolean (typ : S.typ) : bool =
  let S.Typ_aux (unwrapped, _) = typ
  in
  match unwrapped with
  | Typ_id identifier       -> List.mem [ "int"; "nat"; "bool" ] (U.string_of_id identifier) ~equal:String.equal
  | Typ_app (identifier, _) -> List.mem [ "atom"; "range"; "itself"; "implicit"; "atom_bool" ] (U.string_of_id identifier) ~equal:String.equal
  | Typ_exist (_, _, inner) -> is_integer_or_boolean inner
  | Typ_tuple types         -> List.for_all types ~f:is_integer_or_boolean
  | Typ_internal_unknown | Typ_var _ | Typ_fn _ | Typ_bidir _ -> false


(* Whether the size appears in the type of an expression that is not an integer or a boolean *)
let size_matters (kid : S.kid) (expression : TC.tannot S.exp) : bool =
  let algebra =
    {
      (Rewriter.pure_exp_alg false ( || )) with
      e_aux = (fun (matters, annotation) ->
          matters
          ||
          let typ = TC.typ_of_annot annotation
          in
          KidSet.mem kid (U.tyvars_of_typ typ) && not (is_integer_or_boolean typ));
    }
  in
  Rewriter.fold_exp algebra expression


(* Whether the expression uses the variable (free occurrences, see EarlyReturns.free_identifiers) *)
let uses (variable : S.id) (expression : TC.tannot S.exp) : bool =
  IdSet.mem variable (EarlyReturns.free_identifiers [ expression ])


(* Whether the expression binds the variable again (in a pattern or a var) or assigns it *)
let binds_or_assigns (variable : S.id) (expression : TC.tannot S.exp) : bool =
  let is_variable (identifier : S.id) : bool = same_identifier identifier variable
  in
  let pattern_algebra =
    {
      (Rewriter.pure_pat_alg false ( || )) with
      p_id              = is_variable;
      p_as              = (fun (inner, identifier) -> inner || is_variable identifier);
      p_vector_subrange = (fun (identifier, _, _) -> is_variable identifier);
    }
  in
  let algebra =
    {
      (Rewriter.pure_exp_alg false ( || )) with
      le_id   = is_variable;
      le_typ  = (fun (_, identifier) -> is_variable identifier);
      pat_alg = pattern_algebra;
    }
  in
  Rewriter.fold_exp algebra expression


(* The size variable of the variable, from the type of its first use in the expression *)
let size_of_variable (variable : S.id) (expression : TC.tannot S.exp) : S.kid option =
  let found : S.kid option ref = ref None
  in
  let _ : TC.tannot S.exp =
    Rewriter.fold_exp
      {
        Rewriter.id_exp_alg with
        e_aux = (fun (unwrapped, annotation) ->
            begin
              match !found, shape unwrapped with
              | None, Variable_use identifier when same_identifier identifier variable ->
                 found := existential_size (TC.env_of_annot annotation) (TC.typ_of_annot annotation)
              | None, (Variable_use _ | Let_or_block | Other) -> ()
              | Some _, (Variable_use _ | Let_or_block | Other) -> ()
            end;
            S.E_aux (unwrapped, annotation));
      }
      expression
  in
  !found


(*
   The values the size can take: those between the bounds Sail's solver proves that it does not rule out.
   Raises Left_as_is if there are no bounds or more values than the maximum.
*)
let values
    ~(maximum     : int    )
    (environment  : Env.t  )
    (kid          : S.kid  ) : Z.t list
  =
  let proves (constraint_ : S.n_constraint) : bool =
    try TC.prove __POS__ environment constraint_ with _ -> false
  in
  let size = U.nvar kid
  in
  let limit = Z.shift_left Z.one 62
  in
  (* the largest c (lower bound) or smallest c (upper bound) that the solver proves, by bisection *)
  let rec bisect ~(holds : Z.t -> bool) (proven : Z.t) (unproven : Z.t) : Z.t =
    if Z.equal (Z.abs (Z.sub unproven proven)) Z.one
    then proven
    else
      let middle = Z.div (Z.add proven unproven) (Z.of_int 2)
      in
      if holds middle then bisect ~holds middle unproven else bisect ~holds proven middle
  in
  let at_least (c : Z.t) : bool = proves (U.nc_gteq size (U.nconstant c))
  and at_most  (c : Z.t) : bool = proves (U.nc_lteq size (U.nconstant c))
  in
  if not (at_least (Z.neg limit)) || not (at_most limit)
  then raise (Left_as_is (Printf.sprintf "Sail proves no bounds on the size %s" (U.string_of_kid kid)));
  let lower = bisect ~holds:at_least (Z.neg limit) limit
  and upper = bisect ~holds:at_most limit (Z.neg limit)
  in
  if Z.gt (Z.sub upper lower) (Z.of_int (64 * maximum))
  then raise (Left_as_is (Printf.sprintf "the size %s can take more than %d values" (U.string_of_kid kid) maximum));
  let candidates = List.init (Z.to_int (Z.sub upper lower) + 1) ~f:(fun offset -> Z.add lower (Z.of_int offset))
  in
  let possible = List.filter candidates ~f:(fun value -> not (proves (U.nc_neq size (U.nconstant value))))
  in
  if List.length possible > maximum
  then raise (Left_as_is (Printf.sprintf "the size %s can take %d values, more than the maximum %d (enumerate-runtime-sizes-max-values)" (U.string_of_kid kid) (List.length possible) maximum));
  possible


let wrap (annotation : 'a S.annot) (unwrapped : 'a S.exp_aux) : 'a S.exp =
  S.E_aux (unwrapped, annotation)

let annotation_of (expression : 'a S.exp) : 'a S.annot =
  let S.E_aux (_, annotation) = expression
  in
  annotation


(* The expression with each use of the variable replaced by the literal *)
let substitute (variable : S.id) (value : Z.t) (expression : TC.tannot S.exp) : TC.tannot S.exp =
  Rewriter.fold_exp
    {
      Rewriter.id_exp_alg with
      e_aux = (fun (unwrapped, annotation) ->
          match shape unwrapped with
          | Variable_use identifier when same_identifier identifier variable -> wrap annotation @@ E_lit (L_aux (L_num value, Libsail.Parse_ast.Unknown))
          | Variable_use _ | Let_or_block | Other -> wrap annotation unwrapped);
    }
    expression


(*
   The statements, copied once per value of the variable's size:
   if x == v1 then { statements[x := v1] } else if ... else { assert(false, ...); exit(()) }
*)
let enumerate
    ~(maximum   : int                     )
    (variable   : S.id                    )
    (kid        : S.kid                   )
    (statements : TC.tannot S.exp list    ) : TC.tannot S.exp
  =
  let first = List.hd_exn statements
  in
  let annotation = annotation_of first
  in
  let segment = wrap annotation @@ E_block statements
  in
  if binds_or_assigns variable segment
  then raise (Left_as_is (Printf.sprintf "%s is bound again or assigned in the statements that use it" (U.string_of_id variable)));
  let values = values ~maximum (TC.env_of first) kid
  in
  Int.incr enumerations;
  let unreachable =
    let message = Printf.sprintf "unreachable: %s has no other value" (U.string_of_id variable)
    in
    wrap annotation @@ E_block [
      wrap annotation @@ E_assert (wrap annotation @@ E_lit (L_aux (L_false, Libsail.Parse_ast.Unknown)), wrap annotation @@ E_lit (L_aux (L_string message, Libsail.Parse_ast.Unknown)));
      wrap annotation @@ E_exit (wrap annotation @@ E_lit (L_aux (L_unit, Libsail.Parse_ast.Unknown)));
    ]
  in
  List.fold_right values ~init:unreachable ~f:(fun value otherwise ->
      let condition =
        wrap annotation @@ E_app (U.mk_id "eq_int", [ wrap annotation @@ E_id variable; wrap annotation @@ E_lit (L_aux (L_num value, Libsail.Parse_ast.Unknown)) ])
      in
      wrap annotation @@ E_if (condition, substitute variable value segment, otherwise))


(*
   The body of a binder of the variable, with the statements that depend on its size enumerated:
   from the first statement that uses it to the end of the one with its last use,
   or inside the body of a let whose bound value does not use it.
*)
let rec enumerate_in
    ~(maximum : int                )
    (variable : S.id               )
    (kid      : S.kid              )
    (body     : TC.tannot S.exp    ) : TC.tannot S.exp
  =
  let S.E_aux (unwrapped, annotation) = body
  in
  match unwrapped with
  | E_let (pattern, bound_value, let_body)
    when not (uses variable bound_value) && not (IdSet.mem variable (U.pat_ids pattern)) ->
     wrap annotation @@ E_let (pattern, bound_value, enumerate_in ~maximum variable kid let_body)
  | E_block statements -> begin
      let indexed = List.mapi statements ~f:(fun index statement -> (index, statement))
      in
      let using = List.filter indexed ~f:(fun (_, statement) -> uses variable statement)
      in
      match using, List.last using with
      | [], _ | _, None -> body
      | [ (index, (S.E_aux (unwrapped_statement, _) as statement)) ], Some _ when (match shape unwrapped_statement with Let_or_block -> true | Variable_use _ | Other -> false) -> begin
          wrap annotation @@ E_block (List.mapi statements ~f:(fun position statement ->
              if Int.equal position index then enumerate_in ~maximum variable kid statement else statement))
        end
      | (first, _) :: _, Some (last, _) -> begin
          let before = List.filteri statements ~f:(fun index _ -> index < first)
          and segment = List.filteri statements ~f:(fun index _ -> index >= first && index <= last)
          and after = List.filteri statements ~f:(fun index _ -> index > last)
          in
          wrap annotation @@ E_block (List.concat [ before; [ enumerate ~maximum variable kid segment ]; after ])
        end
    end
  | E_let _ | E_id _ | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _
  | E_cons _ | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _
  | E_assert _ | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _
  | E_constraint _ | E_exit _ | E_throw _ | E_typ _ | E_if _ | E_match _ | E_var _ | E_try _ -> enumerate ~maximum variable kid [ body ]


(*
   The body with the sizes of the given variables (bound by one binder) enumerated, then the binders inside it.
*)
let rec enumerate_binder
    ~(maximum  : int             )
    (variables : S.id list       )
    (body      : TC.tannot S.exp ) : TC.tannot S.exp
  =
  let enumerated =
    List.fold variables ~init:body ~f:(fun body variable ->
        match size_of_variable variable body with
        | Some kid when size_matters kid body && uses variable body -> enumerate_in ~maximum variable kid body
        | Some _ | None -> body)
  in
  enumerate_inner_binders ~maximum enumerated

and enumerate_inner_binders
    ~(maximum : int             )
    (body     : TC.tannot S.exp ) : TC.tannot S.exp
  =
  let S.E_aux (unwrapped, annotation) = body
  in
  let recurse = enumerate_inner_binders ~maximum
  in
  let pexp (S.Pat_aux (unwrapped_pexp, pexp_annotation)) : TC.tannot S.pexp =
    match unwrapped_pexp with
    | Pat_exp (pattern, arm_body) -> S.Pat_aux (Pat_exp (pattern, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) arm_body), pexp_annotation)
    | Pat_when (pattern, guard, arm_body) -> S.Pat_aux (Pat_when (pattern, guard, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) arm_body), pexp_annotation)
  in
  match unwrapped with
  | E_let (pattern, bound_value, let_body) ->
     wrap annotation @@ E_let (pattern, recurse bound_value, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) let_body)
  | E_match (matched, cases)           -> wrap annotation @@ E_match (recurse matched, List.map cases ~f:pexp)
  | E_block statements                 -> wrap annotation @@ E_block (List.map statements ~f:recurse)
  | E_if (condition, when_true, when_false) -> wrap annotation @@ E_if (recurse condition, recurse when_true, recurse when_false)
  | E_typ (typ, inner)                 -> wrap annotation @@ E_typ (typ, recurse inner)
  | E_var (target, bound_value, var_body) -> wrap annotation @@ E_var (target, recurse bound_value, recurse var_body)
  | E_try (tried, cases)               -> wrap annotation @@ E_try (recurse tried, List.map cases ~f:pexp)
  | E_id _ | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _ | E_cons _
  | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _ | E_assert _
  | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _ | E_constraint _
  | E_exit _ | E_throw _ -> body


let rewrite_clause
    (environment   : Env.t              )
    (function_type : S.typquant * S.typ )
    (clause        : TC.tannot S.funcl  ) : TC.tannot S.funcl option
  =
  let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (pexp, pexp_annotation)), clause_annotation) = clause
  in
  let function_name = U.string_of_id identifier
  in
  let maximum = Configuration.(get runtime_size_maximum_values)
  in
  let leave_as_is (reason : string) : TC.tannot S.funcl option =
    Logging.warning [%here] @@ lazy (PP.format "Kept the sizes of %s that are known only at run time: %s" function_name reason);
    Base.Hashtbl.set failures ~key:function_name ~data:reason;
    None
  in
  enumerations := 0;
  try
    let rewritten_pexp =
      match pexp with
      | Pat_exp (pattern, body)         -> S.Pat_exp (pattern, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) body)
      | Pat_when (pattern, guard, body) -> S.Pat_when (pattern, guard, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) body)
    in
    let rewritten = S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (rewritten_pexp, pexp_annotation)), clause_annotation)
    in
    if
      Int.equal !enumerations 0
    then
      None
    else
      let type_quantifier, typ = function_type
      in
      let clause_environment = Env.add_typquant (U.id_loc identifier) type_quantifier environment
      in
      try
        Some (TC.check_funcl clause_environment (TC.strip_funcl rewritten) typ)
      with
      | Libsail.Type_error.Type_error (_, error) -> leave_as_is (Printf.sprintf "the copies do not type-check (%s)" (fst (Libsail.Type_error.string_of_type_error error)))
  with
  | Left_as_is reason -> leave_as_is reason


(*
   The rewrite, with the signature of Sail's rewrites (Libsail.Rewrites.rewrite_sequence).
   It changes only the functions that enumerate-runtime-sizes selects; without that option, nothing.
*)
let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Env.t                             )
    (ast         : TC.typed_ast                      ) : Libsail.Initial_check.ctx * TC.typed_ast * Libsail.Effects.side_effect_info * Env.t
  =
  let enumeration = Configuration.(get runtime_size_enumeration)
  in
  let rewrite_definition (definition : TC.typed_def) : TC.typed_def =
    let S.DEF_aux (unwrapped, definition_annotation) = definition
    in
    match unwrapped with
    | DEF_fundef (FD_aux (FD_function (recursion, type_annotation, clauses), annotation)) -> begin
        let identifier = U.id_of_fundef (S.FD_aux (FD_function (recursion, type_annotation, clauses), annotation))
        in
        if
          not (Configuration.RuntimeSizeEnumeration.applies_to enumeration (U.string_of_id identifier))
        then
          definition
        else
          match EarlyReturns.val_spec env identifier with
          | None -> definition
          | Some function_type -> begin
              let rewritten = List.map clauses ~f:(rewrite_clause env function_type)
              in
              if
                List.for_all rewritten ~f:Option.is_none
              then
                definition
              else
                let clauses = List.map2_exn clauses rewritten ~f:(fun original rewritten -> Option.value rewritten ~default:original)
                in
                S.DEF_aux (DEF_fundef (FD_aux (FD_function (recursion, type_annotation, clauses), annotation)), definition_annotation)
            end
      end
    | DEF_type _                  -> definition
    | DEF_constraint _            -> definition
    | DEF_val _                   -> definition
    | DEF_register _              -> definition
    | DEF_internal_mutrec _       -> definition
    | DEF_let (_, _)              -> definition
    | DEF_impl _                  -> definition
    | DEF_mapdef _                -> definition
    | DEF_outcome (_, _)          -> definition
    | DEF_scattered _             -> definition
    | DEF_measure (_, _, _)       -> definition
    | DEF_loop_measures (_, _)    -> definition
    | DEF_instantiation (_, _)    -> definition
    | DEF_overload (_, _)         -> definition
    | DEF_fixity (_, _, _)        -> definition
    | DEF_default _               -> definition
    | DEF_pragma (_, _)           -> definition
  in
  (context, { ast with defs = List.map ast.defs ~f:rewrite_definition }, effect_info, env)

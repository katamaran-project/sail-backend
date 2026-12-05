(*
   A Sail-to-Sail rewrite that removes early returns by moving the code that follows them
   into the branches that do not return.

   Sail's early_return rewrite removes the returns after which nothing else runs, and the returns
   in an if whose other branch can take the rest of the block. Each return it cannot remove becomes
   a call to the builtin early_return, which the translator cannot translate: muSail has no early return.
   The most common such return is one in some, but not all, arms of a match that is followed by more code:

     function f(x : option(int)) -> int = {
       match x {
         Some(n) => early_return(n),
         None()  => ()
       };
       let y : int = 1;
       y + 1
     }

   This rewrite moves the code after the match (the rest of the block) into each arm that does not return,
   and replaces each early_return(v) by v:

     function f(x : option(int)) -> int =
       match x {
         Some(n) => n,
         None()  => { let y : int = 1; y + 1 }
       }

   The same applies to the branches of an if, the body of a let or var, and nested blocks.

   A return can also be in the value that a let (or var) binds. The let, with the code after it,
   then moves into each branch of that value that does not return, and binds that branch's value:

     let y : int = match x { Some(n) => n, None() => early_return(0) };
     y + 1

   becomes

     match x { Some(n) => let y : int = n in y + 1, None() => 0 }

   An early_return whose argument is the function's result in all cases (it is in tail position after the
   rewrite) becomes its argument; code after it is dropped, as it never runs. A branch that always returns,
   exits or throws gets no copy of the rest of the block. A branch that does not return gets a copy of it,
   so the rest is duplicated when several branches do not return.

   A pattern of an arm can bind a variable that the rest of the block also uses for another variable:

     match x { Some(y) => early_return(y), None() => () };
     ...
     match z { Some(y) => (), None() => early_return(0) };
     y + 1          (* the y outside both matches *)

   Moved into the arm Some(y), the y in y + 1 would refer to the arm's y. The arm's variable is
   therefore renamed (y_1, the first such name that is not used in the function or globally) in its
   pattern, guard and body, so that the moved code keeps referring to the outer y. The same holds
   for the variables of a let or var, and for a branch of a bound value that the let moves into.

   Returns that are not reached this way (inside a loop, in an argument, in the condition of an if,
   in the value assigned to a variable, ...) remain calls to early_return.

   The rewrite type-checks each function it changes; a function that fails to type-check keeps its
   original definition, with a warning. recheck_defs must follow, as with Sail's own rewrites.
*)
open ExtBase

module S        = Libsail.Ast
module U        = Libsail.Ast_util
module IdSet    = Libsail.Ast_compare.IdSet
module Rewriter = Libsail.Rewriter
module TC       = Libsail.Type_check
module Env      = Libsail.Type_check.Env


let is_early_return (identifier : S.id) : bool =
  String.equal (U.string_of_id identifier) "early_return"


(*
   The forms of expressions that the rewrite looks into; every other form is Other.
*)
type 'a view =
  | Return  of 'a S.exp                          (* early_return(v) *)
  | Diverge                                      (* exit or throw: no code after it runs *)
  | Unit                                         (* () *)
  | Cast    of S.typ * 'a S.exp
  | Block   of 'a S.exp list
  | If      of 'a S.exp * 'a S.exp * 'a S.exp
  | Match   of 'a S.exp * 'a S.pexp list
  | Let     of 'a S.pat * 'a S.exp * 'a S.exp
  | Var     of 'a S.lexp * 'a S.exp * 'a S.exp
  | Other


let view (expression : 'a S.exp) : 'a view =
  let S.E_aux (unwrapped, _) = expression
  in
  match unwrapped with
  | E_app (identifier, [ value ]) when is_early_return identifier -> Return value
  | E_exit _                          -> Diverge
  | E_throw _                         -> Diverge
  | E_typ (typ, inner)                -> Cast (typ, inner)
  | E_block statements                -> Block statements
  | E_if (condition, when_true, when_false) -> If (condition, when_true, when_false)
  | E_match (matched, cases)          -> Match (matched, cases)
  | E_let (pattern, binding, body)    -> Let (pattern, binding, body)
  | E_var (target, binding, body)     -> Var (target, binding, body)
  | E_app (_, _)                      -> Other
  | E_id _                            -> Other
  | E_lit (L_aux (L_unit, _))         -> Unit
  | E_lit (L_aux (L_true, _))         -> Other
  | E_lit (L_aux (L_false, _))        -> Other
  | E_lit (L_aux (L_num _, _))        -> Other
  | E_lit (L_aux (L_hex _, _))        -> Other
  | E_lit (L_aux (L_bin _, _))        -> Other
  | E_lit (L_aux (L_string _, _))     -> Other
  | E_lit (L_aux (L_real _, _))       -> Other
  | E_tuple _                         -> Other
  | E_loop (_, _, _, _)               -> Other
  | E_for (_, _, _, _, _, _)          -> Other
  | E_vector _                        -> Other
  | E_vector_append (_, _)            -> Other
  | E_list _                          -> Other
  | E_cons (_, _)                     -> Other
  | E_struct (_, _)                   -> Other
  | E_struct_update (_, _)            -> Other
  | E_field (_, _)                    -> Other
  | E_assign (_, _)                   -> Other
  | E_sizeof _                        -> Other
  | E_return _                        -> Other
  | E_config _                        -> Other
  | E_ref _                           -> Other
  | E_try (_, _)                      -> Other
  | E_assert (_, _)                   -> Other
  | E_undef                           -> Other
  | E_internal_plet (_, _, _)         -> Other
  | E_internal_return _               -> Other
  | E_internal_value _                -> Other
  | E_internal_assume (_, _)          -> Other
  | E_constraint _                    -> Other


let case_body (case : 'a S.pexp) : 'a S.exp =
  let S.Pat_aux (unwrapped, _) = case
  in
  match unwrapped with
  | Pat_exp (_, body)     -> body
  | Pat_when (_, _, body) -> body


(*
   Whether the expression contains an early_return that the rewrite can remove:
   one reached through blocks, the branches of ifs, the arms of matches, and the bodies of lets and vars.
*)
let rec has_removable_return (expression : 'a S.exp) : bool =
  match view expression with
  | Return _                     -> true
  | Diverge                      -> false
  | Cast (_, inner)              -> has_removable_return inner
  | Block statements             -> List.exists statements ~f:has_removable_return
  | If (_, when_true, when_false) -> has_removable_return when_true || has_removable_return when_false
  | Match (_, cases)             -> List.exists cases ~f:(fun case -> has_removable_return (case_body case))
  | Let (_, binding, body)       -> has_removable_return binding || has_removable_return body
  | Var (_, binding, body)       -> has_removable_return binding || has_removable_return body
  | Unit                         -> false
  | Other                        -> false


(*
   Whether no code after the expression runs: it returns (early_return), exits or throws in all cases.
*)
let rec never_finishes (expression : 'a S.exp) : bool =
  match view expression with
  | Return _                     -> true
  | Diverge                      -> true
  | Cast (_, inner)              -> never_finishes inner
  | Block statements             -> List.exists statements ~f:never_finishes
  | If (_, when_true, when_false) -> never_finishes when_true && never_finishes when_false
  | Match (_, cases)             -> not (List.is_empty cases) && List.for_all cases ~f:(fun case -> never_finishes (case_body case))
  | Let (_, binding, body)       -> never_finishes binding || never_finishes body
  | Var (_, binding, body)       -> never_finishes binding || never_finishes body
  | Unit                         -> false
  | Other                        -> false


(*
   Free and bound identifiers, as a fold over expressions.
   The free identifiers are those an expression uses but does not bind;
   the bound identifiers are only meaningful for patterns and the targets of var.
*)
type free_and_bound = { free : IdSet.t; bound : IdSet.t }

let union_all (sets : IdSet.t list) : IdSet.t =
  List.fold sets ~init:IdSet.empty ~f:IdSet.union

let nothing : free_and_bound = { free = IdSet.empty; bound = IdSet.empty }

let union (left : free_and_bound) (right : free_and_bound) : free_and_bound =
  { free = IdSet.union left.free right.free; bound = IdSet.union left.bound right.bound }

let free_only (free : IdSet.t) : free_and_bound =
  { free; bound = IdSet.empty }

(* An algebra whose every result is a free_and_bound *)
type 'a free_and_bound_algebra =
  ('a,
   free_and_bound, free_and_bound,   (* expressions *)
   free_and_bound, free_and_bound,   (* targets of assignments and vars *)
   free_and_bound, free_and_bound,   (* fields of structs *)
   free_and_bound, free_and_bound,   (* match arms *)
   free_and_bound, free_and_bound)   (* patterns *)
    Rewriter.exp_alg

let free_and_bound_algebra : TC.tannot free_and_bound_algebra =
  let pattern_algebra : (TC.tannot, free_and_bound, free_and_bound) Rewriter.pat_alg =
    {
      (Rewriter.pure_pat_alg nothing union) with
      p_id              = (fun identifier -> { nothing with bound = IdSet.singleton identifier });
      p_as              = (fun (pattern, identifier) -> { pattern with bound = IdSet.add identifier pattern.bound });
      p_vector_subrange = (fun (identifier, _, _) -> { nothing with bound = IdSet.singleton identifier });
    }
  in
  let binding
      (bound   : free_and_bound)
      (binding : free_and_bound)
      (body    : free_and_bound) : free_and_bound
    =
    free_only @@ IdSet.union binding.free (IdSet.diff body.free bound.bound)
  in
  {
    (Rewriter.pure_exp_alg nothing union) with
    e_id            = (fun identifier -> free_only @@ IdSet.singleton identifier);
    e_ref           = (fun identifier -> free_only @@ IdSet.singleton identifier);
    e_let           = (fun (pattern, bound_value, body) -> binding pattern bound_value body);
    e_internal_plet = (fun (pattern, bound_value, body) -> binding pattern bound_value body);
    e_var           = (fun (target, bound_value, body) -> binding target bound_value body);
    e_assign        = (fun (target, value) -> free_only @@ IdSet.union target.free value.free);
    e_for           = (fun (variable, start, stop, step, _, body) ->
                         free_only @@ union_all [ start.free; stop.free; step.free; IdSet.remove variable body.free ]);
    le_id           = (fun identifier -> { free = IdSet.singleton identifier; bound = IdSet.singleton identifier });
    le_typ          = (fun (_, identifier) -> { free = IdSet.singleton identifier; bound = IdSet.singleton identifier });
    pat_exp         = (fun (pattern, body) -> free_only @@ IdSet.diff body.free pattern.bound);
    pat_when        = (fun (pattern, guard, body) -> free_only @@ IdSet.diff (IdSet.union guard.free body.free) pattern.bound);
    pat_alg         = pattern_algebra;
  }

let free_identifiers (expressions : 'a S.exp list) : IdSet.t =
  union_all @@ List.map expressions ~f:(fun expression -> (Rewriter.fold_exp free_and_bound_algebra expression).free)


(* Every identifier that occurs in the expression: variables, called functions, constructors, fields, ... *)
let all_identifiers (expression : 'a S.exp) : IdSet.t =
  let add (identifier : S.id) : IdSet.t = IdSet.singleton identifier
  in
  let pattern_algebra : ('a, IdSet.t, IdSet.t) Rewriter.pat_alg =
    {
      (Rewriter.pure_pat_alg IdSet.empty IdSet.union) with
      p_id              = add;
      p_as              = (fun (identifiers, identifier) -> IdSet.add identifier identifiers);
      p_vector_subrange = (fun (identifier, _, _) -> add identifier);
      p_app             = (fun (identifier, patterns) -> IdSet.add identifier (union_all patterns));
    }
  in
  let algebra : ('a, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t, IdSet.t) Rewriter.exp_alg =
    {
      (Rewriter.pure_exp_alg IdSet.empty IdSet.union) with
      e_id     = add;
      e_ref    = add;
      e_app    = (fun (identifier, arguments) -> IdSet.add identifier (union_all arguments));
      e_for    = (fun (variable, start, stop, step, _, body) -> IdSet.add variable (union_all [ start; stop; step; body ]));
      e_field  = (fun (record, field) -> IdSet.add field record);
      le_id    = add;
      le_typ   = (fun (_, identifier) -> add identifier);
      pat_alg  = pattern_algebra;
    }
  in
  Rewriter.fold_exp algebra expression


(*
   Fresh names for renamed variables: x_1, x_2, ... The first name that is neither in use
   (in the function, or by an earlier renaming) nor known to the environment (a top-level value,
   function, register, enum member, constructor, ...).
*)
type naming = {
  environment : Env.t;
  mutable in_use : IdSet.t;
}

(* The type of the function with the given name, if it has one *)
let val_spec (environment : Env.t) (identifier : S.id) : (S.typquant * S.typ) option =
  try Some (Env.get_val_spec identifier environment) with
  | Libsail.Type_error.Type_error (_, _) -> None

let is_known_globally (environment : Env.t) (identifier : S.id) : bool =
  let is_bound =
    match Env.lookup_id identifier environment with
    | Unbound _ -> false
    | Local _   -> true
    | Register _ -> true
    | Enum _    -> true
  in
  is_bound
  || Option.is_some (val_spec environment identifier)
  || Env.is_union_constructor identifier environment

let fresh_name (naming : naming) (identifier : S.id) : S.id =
  let rec find (index : int) : S.id =
    let candidate = U.mk_id (Printf.sprintf "%s_%d" (U.string_of_id identifier) index)
    in
    if IdSet.mem candidate naming.in_use || is_known_globally naming.environment candidate
    then find (index + 1)
    else candidate
  in
  let name = find 1
  in
  naming.in_use <- IdSet.add name naming.in_use;
  name


(*
   Renaming of variables bound by a pattern (or a var target) and of their uses in the scope of the binding.
*)
let rename_in_pattern
    (renaming : (S.id * S.id) list)
    (pattern  : 'a S.pat          ) : 'a S.pat
  =
  let rename (identifier : S.id) : S.id =
    match List.Assoc.find renaming identifier ~equal:(fun x y -> Int.equal (Libsail.Ast_compare.Id.compare x y) 0) with
    | Some renamed -> renamed
    | None         -> identifier
  in
  let algebra =
    {
      Rewriter.id_pat_alg with
      p_id              = (fun identifier -> S.P_id (rename identifier));
      p_as              = (fun (pattern, identifier) -> S.P_as (pattern, rename identifier));
      p_vector_subrange = (fun (identifier, low, high) -> S.P_vector_subrange (rename identifier, low, high));
    }
  in
  Rewriter.fold_pat algebra pattern

let rename_in_expression
    (renaming   : (S.id * S.id) list)
    (expression : 'a S.exp          ) : 'a S.exp
  =
  let S.E_aux (_, annotation) = expression
  in
  List.fold renaming ~init:expression ~f:(fun expression (original, renamed) ->
      U.subst original (S.E_aux (E_id renamed, annotation)) expression)

let rename_in_target
    (renaming : (S.id * S.id) list)
    (target   : 'a S.lexp         ) : 'a S.lexp
  =
  let rename (identifier : S.id) : S.id =
    match List.Assoc.find renaming identifier ~equal:(fun x y -> Int.equal (Libsail.Ast_compare.Id.compare x y) 0) with
    | Some renamed -> renamed
    | None         -> identifier
  in
  let S.LE_aux (unwrapped, annotation) = target
  in
  match unwrapped with
  | LE_id identifier        -> S.LE_aux (LE_id (rename identifier), annotation)
  | LE_typ (typ, identifier) -> S.LE_aux (LE_typ (typ, rename identifier), annotation)
  | LE_deref _              -> target
  | LE_tuple _              -> target
  | LE_vector_concat _      -> target
  | LE_vector (_, _)        -> target
  | LE_vector_range (_, _, _) -> target
  | LE_field (_, _)         -> target

(* The variables a var target binds *)
let target_identifiers (target : 'a S.lexp) : IdSet.t =
  let S.LE_aux (unwrapped, _) = target
  in
  match unwrapped with
  | LE_id identifier        -> IdSet.singleton identifier
  | LE_typ (_, identifier)  -> IdSet.singleton identifier
  | LE_deref _              -> IdSet.empty
  | LE_tuple _              -> IdSet.empty
  | LE_vector_concat _      -> IdSet.empty
  | LE_vector (_, _)        -> IdSet.empty
  | LE_vector_range (_, _, _) -> IdSet.empty
  | LE_field (_, _)         -> IdSet.empty

(*
   The renaming for the variables (among bound) that the moved code uses,
   so that the moved code does not refer to them after it is moved into their scope.
*)
let capture_avoiding_renaming
    (naming : naming     )
    (bound  : IdSet.t    )
    (rest   : 'a S.exp list) : (S.id * S.id) list
  =
  let captured = IdSet.inter bound (free_identifiers rest)
  in
  List.map (IdSet.elements captured) ~f:(fun identifier -> (identifier, fresh_name naming identifier))


let wrap (annotation : 'a S.annot) (unwrapped : 'a S.exp_aux) : 'a S.exp =
  S.E_aux (unwrapped, annotation)

(* A block of the statements; a single statement needs no block *)
let block (annotation : 'a S.annot) (statements : 'a S.exp list) : 'a S.exp =
  match statements with
  | [ statement ] -> statement
  | []            -> wrap annotation @@ E_block statements
  | _ :: _ :: _   -> wrap annotation @@ E_block statements

let annotation_of (expression : 'a S.exp) : 'a S.annot =
  let S.E_aux (_, annotation) = expression
  in
  annotation

(*
   The code that uses the value of an expression, as in let x = value in body:
   plug value is that code with the value in place, and uses the identifiers that code uses,
   other than the ones it binds itself.
*)
type 'a context = {
  plug : 'a S.exp -> 'a S.exp;
  uses : IdSet.t Lazy.t;
}

let unit_literal (annotation : 'a S.annot) : 'a S.exp =
  wrap annotation @@ E_lit (L_aux (L_unit, Libsail.Parse_ast.Unknown))

(* The context whose code is built by plug; plug only builds the code, so it can also find the identifiers *)
let context_of
    (annotation : 'a S.annot          )
    (plug       : 'a S.exp -> 'a S.exp) : 'a context
  =
  { plug; uses = lazy (free_identifiers [ plug (unit_literal annotation) ]) }

(*
   The context that binds the value with a let (or var) whose body's value goes to the outer context.
   The let and the outer context are rewritten when plugged; their identifiers are found without rewriting them,
   which can count identifiers in code the rewrite drops: these only cause unneeded renamings.
*)
let binding_context
    (annotation : 'a S.annot          )
    (bind       : 'a S.exp -> 'a S.exp)
    (outer      : 'a context          )
    (continue   : 'a S.exp -> 'a context -> 'a S.exp) : 'a context
  =
  {
    plug = (fun value -> continue (bind value) outer);
    uses = lazy (IdSet.union (free_identifiers [ bind (unit_literal annotation) ]) (Lazy.force outer.uses));
  }

(*
   The expression, which is in tail position (its value is the function's result),
   with its removable early returns removed.
*)
let rec remove_in_tail
    (naming     : naming  )
    (expression : 'a S.exp) : 'a S.exp
  =
  if
    not (has_removable_return expression)
  then
    expression
  else
    let annotation = annotation_of expression
    in
    match view expression with
    | Return value                   -> remove_in_tail naming value
    | Cast (typ, inner)              -> wrap annotation @@ E_typ (typ, remove_in_tail naming inner)
    | Block statements               -> remove_in_block naming annotation statements
    | If (condition, when_true, when_false) ->
       wrap annotation @@ E_if (condition, remove_in_tail naming when_true, remove_in_tail naming when_false)
    | Match (matched, cases)         ->
       wrap annotation @@ E_match (matched, List.map cases ~f:(fun case -> continue_case naming case []))
    | Let (pattern, binding, body) when has_removable_return binding ->
       continue_value naming binding (context_of annotation (fun value -> wrap annotation @@ E_let (pattern, value, body)))
    | Let (pattern, binding, body)   -> wrap annotation @@ E_let (pattern, binding, remove_in_tail naming body)
    | Var (target, binding, body) when has_removable_return binding ->
       continue_value naming binding (context_of annotation (fun value -> wrap annotation @@ E_var (target, value, body)))
    | Var (target, binding, body)    -> wrap annotation @@ E_var (target, binding, remove_in_tail naming body)
    | Diverge                        -> expression
    | Unit                           -> expression
    | Other                          -> expression


(*
   The block, which is in tail position, with its removable early returns removed:
   the first statement with a removable return takes the statements after it.
*)
and remove_in_block
    (naming     : naming          )
    (annotation : 'a S.annot      )
    (statements : 'a S.exp list   ) : 'a S.exp
  =
  let rec split (before : 'a S.exp list) (statements : 'a S.exp list) : 'a S.exp =
    match statements with
    | [] -> block annotation (List.rev before)
    | [ last ] -> block annotation (List.rev (remove_in_tail naming last :: before))
    | statement :: rest when has_removable_return statement -> begin
        let continued = continue_with naming statement rest
        in
        block annotation (List.rev (continued :: before))
      end
    | statement :: rest -> split (statement :: before) rest
  in
  split [] statements


(*
   The statement, followed by the statements rest, as one expression in tail position:
   rest moves into the branches of the statement that do not return.
*)
and continue_with
    (naming    : naming        )
    (statement : 'a S.exp      )
    (rest      : 'a S.exp list ) : 'a S.exp
  =
  let annotation = annotation_of statement
  in
  match view statement with
  | Return value                    -> remove_in_tail naming value     (* rest never runs *)
  | Cast (_, inner)                 -> continue_with naming inner rest (* the cast of a statement, to unit *)
  | Block statements                -> remove_in_block naming annotation (statements @ rest)
  | If (condition, when_true, when_false) ->
     wrap annotation @@ E_if (condition, continue_branch naming when_true rest, continue_branch naming when_false rest)
  | Match (matched, cases)          ->
     wrap annotation @@ E_match (matched, List.map cases ~f:(fun case -> continue_case naming case rest))
  | Let (pattern, binding, body) when has_removable_return binding ->
     continue_value naming binding (context_of annotation (fun value -> block annotation (wrap annotation (E_let (pattern, value, body)) :: rest)))
  | Var (target, binding, body) when has_removable_return binding ->
     continue_value naming binding (context_of annotation (fun value -> block annotation (wrap annotation (E_var (target, value, body)) :: rest)))
  | Let (pattern, binding, body)    -> begin
      let renaming = if never_finishes body then [] else capture_avoiding_renaming naming (variables_of_pattern naming pattern) rest
      in
      let pattern = rename_in_pattern renaming pattern
      and body    = rename_in_expression renaming body
      in
      wrap annotation @@ E_let (pattern, binding, continue_branch naming body rest)
    end
  | Var (target, binding, body)     -> begin
      let renaming = if never_finishes body then [] else capture_avoiding_renaming naming (target_identifiers target) rest
      in
      let target = rename_in_target renaming target
      and body   = rename_in_expression renaming body
      in
      wrap annotation @@ E_var (target, binding, continue_branch naming body rest)
    end
  | Diverge                         -> statement
  | Unit                            -> remove_in_block naming annotation rest
  | Other                           -> remove_in_block naming annotation (statement :: rest)


(*
   The expression, whose value the context uses (see context). The result, in tail position, has the context in each branch
   of the expression that does not return, applied to that branch's value:

     let x = match m { Ok(v) => v, Err(e) => early_return(e) } in body

   becomes

     match m { Ok(v) => let x = v in body, Err(e) => e }

   The variables that a branch binds, and that the context uses, are renamed in that branch.
*)
and continue_value
    (naming     : naming                   )
    (expression : 'a S.exp                 )
    (context    : 'a context               ) : 'a S.exp
  =
  let annotation = annotation_of expression
  in
  let renaming (bound : IdSet.t) (body : 'a S.exp) : (S.id * S.id) list =
    if
      never_finishes body
    then
      []
    else
      List.map (IdSet.elements (IdSet.inter bound (Lazy.force context.uses))) ~f:(fun identifier -> (identifier, fresh_name naming identifier))
  in
  let continue_in (branch : 'a S.exp) : 'a S.exp =
    if
      never_finishes branch
    then
      remove_in_tail naming branch
    else
      continue_value naming branch context
  in
  if
    not (has_removable_return expression)
  then
    remove_in_tail naming (context.plug expression)
  else
    match view expression with
    | Return value                   -> remove_in_tail naming value     (* the context never runs *)
    | Cast (typ, inner)              ->
       continue_value naming inner { context with plug = (fun value -> context.plug (wrap annotation @@ E_typ (typ, value))) }
    | Block statements               -> begin
        (* the value is that of the last statement *)
        match List.rev statements with
        | []             -> remove_in_tail naming (context.plug expression)
        | last :: before -> remove_in_block naming annotation (List.rev before @ [ continue_value naming last context ])
      end
    | If (condition, when_true, when_false) ->
       wrap annotation @@ E_if (condition, continue_in when_true, continue_in when_false)
    | Match (matched, cases)         -> begin
        let continue_case (case : 'a S.pexp) : 'a S.pexp =
          let S.Pat_aux (unwrapped, case_annotation) = case
          in
          match unwrapped with
          | Pat_exp (pattern, body) -> begin
              let renaming = renaming (variables_of_pattern naming pattern) body
              in
              let pattern = rename_in_pattern renaming pattern
              and body    = rename_in_expression renaming body
              in
              S.Pat_aux (Pat_exp (pattern, continue_in body), case_annotation)
            end
          | Pat_when (pattern, guard, body) -> begin
              let renaming = renaming (variables_of_pattern naming pattern) body
              in
              let pattern = rename_in_pattern renaming pattern
              and guard   = rename_in_expression renaming guard
              and body    = rename_in_expression renaming body
              in
              S.Pat_aux (Pat_when (pattern, guard, continue_in body), case_annotation)
            end
        in
        wrap annotation @@ E_match (matched, List.map cases ~f:continue_case)
      end
    | Let (pattern, binding, body) when has_removable_return binding ->
       continue_value naming binding
         (binding_context annotation (fun value -> wrap annotation @@ E_let (pattern, value, body)) context (continue_value naming))
    | Let (pattern, binding, body)   -> begin
        let renaming = renaming (variables_of_pattern naming pattern) body
        in
        let pattern = rename_in_pattern renaming pattern
        and body    = rename_in_expression renaming body
        in
        wrap annotation @@ E_let (pattern, binding, continue_in body)
      end
    | Var (target, binding, body) when has_removable_return binding ->
       continue_value naming binding
         (binding_context annotation (fun value -> wrap annotation @@ E_var (target, value, body)) context (continue_value naming))
    | Var (target, binding, body)    -> begin
        let renaming = renaming (target_identifiers target) body
        in
        let target = rename_in_target renaming target
        and body   = rename_in_expression renaming body
        in
        wrap annotation @@ E_var (target, binding, continue_in body)
      end
    | Diverge                        -> expression
    | Unit                           -> remove_in_tail naming (context.plug expression)
    | Other                          -> remove_in_tail naming (context.plug expression)


(*
   The branch followed by rest, in tail position. A branch that never finishes does not take rest.
*)
and continue_branch
    (naming : naming        )
    (branch : 'a S.exp      )
    (rest   : 'a S.exp list ) : 'a S.exp
  =
  if
    List.is_empty rest || never_finishes branch
  then
    remove_in_tail naming branch
  else
    let annotation = annotation_of branch
    in
    match view branch with
    | Block statements -> remove_in_block naming annotation (statements @ rest)
    | Return _         -> remove_in_tail naming branch
    | Diverge          -> branch
    | Cast (_, _)      -> remove_in_block naming annotation (branch :: rest)
    | If (_, _, _)     -> remove_in_block naming annotation (branch :: rest)
    | Match (_, _)     -> remove_in_block naming annotation (branch :: rest)
    | Let (_, _, _)    -> remove_in_block naming annotation (branch :: rest)
    | Var (_, _, _)    -> remove_in_block naming annotation (branch :: rest)
    | Unit             -> remove_in_block naming annotation rest
    | Other            -> remove_in_block naming annotation (branch :: rest)


(*
   The arm of a match followed by rest, with the arm's variables renamed when rest uses them.
*)
and continue_case
    (naming : naming        )
    (case   : 'a S.pexp     )
    (rest   : 'a S.exp list ) : 'a S.pexp
  =
  let S.Pat_aux (unwrapped, annotation) = case
  in
  let renaming (pattern : 'a S.pat) (body : 'a S.exp) : (S.id * S.id) list =
    if
      List.is_empty rest || never_finishes body
    then
      []
    else
      capture_avoiding_renaming naming (variables_of_pattern naming pattern) rest
  in
  match unwrapped with
  | Pat_exp (pattern, body) -> begin
      let renaming = renaming pattern body
      in
      let pattern = rename_in_pattern renaming pattern
      and body    = rename_in_expression renaming body
      in
      S.Pat_aux (Pat_exp (pattern, continue_branch naming body rest), annotation)
    end
  | Pat_when (pattern, guard, body) -> begin
      let renaming = renaming pattern body
      in
      let pattern = rename_in_pattern renaming pattern
      and guard   = rename_in_expression renaming guard
      and body    = rename_in_expression renaming body
      in
      S.Pat_aux (Pat_when (pattern, guard, continue_branch naming body rest), annotation)
    end


(* The variables a pattern binds: identifiers in patterns can also be enum members *)
and variables_of_pattern
    (naming  : naming  )
    (pattern : 'a S.pat) : IdSet.t
  =
  IdSet.filter (fun identifier ->
      match Env.lookup_id identifier naming.environment with
      | Enum _     -> false
      | Unbound _  -> true
      | Local _    -> true
      | Register _ -> true)
    (U.pat_ids pattern)


(*
   The function clause with its removable early returns removed, if it has any and the result type-checks.
*)
let rewrite_clause
    (environment : Env.t              )
    (function_type : S.typquant * S.typ)
    (clause      : TC.tannot S.funcl  ) : TC.tannot S.funcl option
  =
  let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (pexp, pexp_annotation)), clause_annotation) = clause
  in
  let body =
    match pexp with
    | Pat_exp (_, body)     -> body
    | Pat_when (_, _, body) -> body
  in
  if
    not (has_removable_return body)
  then
    None
  else begin
    let naming = { environment; in_use = all_identifiers body }
    in
    let pexp =
      match pexp with
      | Pat_exp (pattern, body)         -> S.Pat_exp (pattern, remove_in_tail naming body)
      | Pat_when (pattern, guard, body) -> S.Pat_when (pattern, guard, remove_in_tail naming body)
    in
    let rewritten = S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (pexp, pexp_annotation)), clause_annotation)
    in
    let type_quantifier, typ = function_type
    in
    let location = U.id_loc identifier
    in
    try
      let clause_environment = Env.add_typquant location type_quantifier environment
      in
      Some (TC.check_funcl clause_environment (TC.strip_funcl rewritten) typ)
    with
    | Libsail.Type_error.Type_error (_, error) -> begin
        Logging.warning [%here] @@ lazy begin
          PP.format "Kept the early returns of %s: without them, it does not type-check (%s)"
            (U.string_of_id identifier)
            (fst (Libsail.Type_error.string_of_type_error error))
        end;
        None
      end
  end


(*
   The rewrite, with the signature of Sail's rewrites (Libsail.Rewrites.rewrite_sequence).
   env is the type environment of the whole model, against which the rewritten functions are type-checked.
*)
let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Env.t                             )
    (ast         : TC.typed_ast                      ) : Libsail.Initial_check.ctx * TC.typed_ast * Libsail.Effects.side_effect_info * Env.t
  =
  let rewrite_definition (definition : TC.typed_def) : TC.typed_def =
    let S.DEF_aux (unwrapped, definition_annotation) = definition
    in
    match unwrapped with
    | DEF_fundef (FD_aux (FD_function (recursion, type_annotation, clauses), annotation)) -> begin
        let identifier = U.id_of_fundef (S.FD_aux (FD_function (recursion, type_annotation, clauses), annotation))
        in
        match val_spec env identifier with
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

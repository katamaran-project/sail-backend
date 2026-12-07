(*
   A Sail-to-Sail rewrite that enumerates sizes known only at run time, when the configuration asks for it
   (enumerate-runtime-sizes, see Configuration.runtime_size_enumeration).

   muSail types are indexed by constants and by the function's own size variables (implicit arguments in Rocq):
   ty.bvec 8, ty.bvec (8 * kid__n). A size known only at run time has no such name. sail-riscv's LOAD instruction
   has its width as a field of type word_width = {1, 2, 4, 8}:

     function clause execute LOAD(imm, rs1, rd, is_unsigned, width) = {
       ...
       match vmem_read(rs1, offset, width, Load(Data), false, false, false) {     // bits(8 * width)
         Ok(data) => { X(rd) = extend_value(is_unsigned, data); RETIRE_SUCCESS },
         Err(e) => e,
       }
     }

   Sail types width as int('ex#) with 'ex# in {1, 2, 4, 8}: an existential size variable (Sail names these with
   a #), which the translation would make an implicit argument {kid__ex# : nat} that no caller can supply.
   This rewrite copies the code that depends on such a size once per value the size can take, with the value
   in place of the variable, as Katamaran's hand-written RiscvPmp does.

   A size is enumerated when a variable has an integer type int(e) whose numeric expression e mentions an
   existential size variable (int('ex#), or int(if 'b then 'p else 'width) for a size chosen at run time), a size
   variable that a pattern in the body names ('bytes in let ('n, 'bytes) = split(width), see pattern_kids), or
   contains an if, and that existential size variable (or an if) appears in the type of an expression that is
   not an integer or a boolean (a bitvector, a call's result, ...). A size used only as an integer needs no
   copies: muSail's ty.int has no index. The values are those Sail's solver finds for the size (see values).

   How the code is copied depends on what binds the variable.

   * A function parameter: the function becomes a dispatcher over helper functions, one per value, named after
     the function, the parameter and the value. Each helper is the function's body with the value in place of
     the parameter, which it no longer takes:

       function execute_LOAD(imm, rs1, rd, is_unsigned, width) =
         if eq_int(width, 1) then execute_LOAD_width_1(imm, rs1, rd, is_unsigned)
         else if eq_int(width, 2) then execute_LOAD_width_2(imm, rs1, rd, is_unsigned)
         else if ...
         else { assert(false, "unreachable: width has no other value"); exit(()) }

     Each helper is a function of its own: a contract can be given per value, and no definition holds all copies.
     A function with several clauses or a guard, or whose parameters are not all variables (pm_transform_VA takes
     Virtaddr(vaddr), which the dispatcher cannot pass on), is not split: its parameter is enumerated in place,
     as a let is below.

     A parameter whose size is the function's own size variable ('width in int('width)) is a size Rocq can
     name, and is split this way only when a size inside the function depends on it: fixing 'width changes the
     values that size can take (see find_split). sail-riscv's vmem_read_addr does

       let (in_page_bytes, next_page_bytes) = split_on_page_boundary(vaddr_bits, width);    // 0 < 'p <= 'width
       ... data[8 * width - 1 .. 8 * in_page_bytes] = v ...

     where in_page_bytes can take the values 1 to 'width: vmem_read_addr gets the helpers vmem_read_addr_width_1,
     vmem_read_addr_width_2, ..., with 'width, and the size variables it fixes, replaced by their values in their
     signatures (bits(8 * 'width) becomes bits(8), bits(16), ...), and in_page_bytes is enumerated inside each.

   * A let or a match arm inside a body: the statements that depend on the size are copied in place,

       if eq_int(in_page_bytes, 1) then { statements[in_page_bytes := 1] }
       else if eq_int(in_page_bytes, 2) then { statements[in_page_bytes := 2] }
       else ...
       else { assert(false, "unreachable: in_page_bytes has no other value"); exit(()) }

     The copies cover the statements of the binder's body from the first one that uses the variable to the end
     of the one that contains its last use. When all uses are inside one let, block, if or match (and not in its
     bound value, condition or matched value), the copies are made inside it instead: inside each branch of an if,
     each with the facts Sail knows in that branch. A size that can take only one value is replaced without copies.

     One variable is enumerated at a time, and the function is type-checked again before the next one, so that
     each size is enumerated with what Sail knows in its copy: in vmem_read_addr_width_4's copy for
     in_page_bytes == 1, next_page_bytes can only be 3.

   A size with more values than enumerate-runtime-sizes-max-values, without bounds, or whose variable is bound again
   or assigned in the copied statements is left as it is. When a size is left as it is or the copies do not
   type-check, the whole function keeps its original code (without helpers), with a warning; the reason is also
   added to the message of the function if it is not translated (see failure_of).
*)
open ExtBase

module S        = Libsail.Ast
module U        = Libsail.Ast_util
module IdSet    = Libsail.Ast_compare.IdSet
module KidSet   = Libsail.Ast_compare.KidSet
module KBindings = Libsail.Ast_compare.KBindings
module Rewriter = Libsail.Rewriter
module TC       = Libsail.Type_check
module Env      = Libsail.Type_check.Env


(* Why the sizes of a function were left as they are, by function name; read by the translation for its messages *)
let failures : (string, string) Base.Hashtbl.t = Base.Hashtbl.create (module Base.String)

let failure_of (function_name : string) : string option =
  Base.Hashtbl.find failures function_name


(* A problem that keeps a function's sizes as they are, with the reason *)
exception Left_as_is of string


(*
   The variable enumerated in the current round of enumerate_inner_sizes, if any: at most one per round
   (see the comment at the top). Once enumerated, a variable is used only in its copies' conditions
   (if eq_int(x, 1) ...), so a later round does not pick it again (see uses_outside_copy_conditions).
*)
let enumerated_variable : S.id option ref = ref None


(* What the rewrite distinguishes in an expression: a use of a variable (x), an expression it can descend into, or anything else *)
type shape =
  | Variable_use of S.id
  | Nested                 (* a let, block, if or match: the copies can be made inside it *)
  | Other

let shape (unwrapped : 'a S.exp_aux) : shape =
  match unwrapped with
  | E_id identifier -> Variable_use identifier
  | E_let _ | E_block _ | E_if _ | E_match _ -> Nested
  | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _ | E_cons _
  | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _ | E_assert _
  | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _ | E_constraint _
  | E_exit _ | E_throw _ | E_typ _ | E_var _ | E_try _ -> Other

let same_identifier (identifier_1 : S.id) (identifier_2 : S.id) : bool =
  Int.equal (Libsail.Ast_compare.Id.compare identifier_1 identifier_2) 0

let same_kid (kid_1 : S.kid) (kid_2 : S.kid) : bool =
  Int.equal (Libsail.Ast_compare.Kid.compare kid_1 kid_2) 0


(*
   The size variables that patterns in the body of the function being rewritten name, as 'p and 'q in

     let ('p, 'q) = split(width);

   Like the existentials Sail introduces ('ex#), they are sizes of a let or a match arm, not of the function,
   and so known only at run time. Set by rewrite for each function (see pattern_kids_of_body).
*)
let pattern_kids : KidSet.t ref = ref KidSet.empty


(* The size variables that the patterns in the body name (see pattern_kids) *)
let pattern_kids_of_body (body : TC.tannot S.exp) : KidSet.t =
  let rec kids_of_type_pattern (S.TP_aux (unwrapped, _) : S.typ_pat) : KidSet.t =
    match unwrapped with
    | TP_wild                -> KidSet.empty
    | TP_var kid             -> KidSet.singleton kid
    | TP_app (_, arguments)  -> List.fold arguments ~init:KidSet.empty ~f:(fun kids argument -> KidSet.union kids (kids_of_type_pattern argument))
  in
  let pattern_algebra =
    {
      (Rewriter.pure_pat_alg KidSet.empty KidSet.union) with
      p_var = (fun (inner, type_pattern) -> KidSet.union inner (kids_of_type_pattern type_pattern));
    }
  in
  Rewriter.fold_exp { (Rewriter.pure_exp_alg KidSet.empty KidSet.union) with pat_alg = pattern_algebra } body


(* The size variables that the patterns in the bodies of the function's clauses name *)
let pattern_kids_of_fundef (fundef : TC.tannot S.fundef) : KidSet.t =
  let S.FD_aux (FD_function (_, _, clauses), _) = fundef
  in
  List.fold clauses ~init:KidSet.empty ~f:(fun kids (S.FCL_aux (FCL_funcl (_, S.Pat_aux (pexp, _)), _)) ->
      match pexp with
      | Pat_exp (_, body)     -> KidSet.union kids (pattern_kids_of_body body)
      | Pat_when (_, _, body) -> KidSet.union kids (pattern_kids_of_body body))


(* Whether the size variable is known only at run time: an existential (with a # in its name) or named by a pattern in the body *)
let is_runtime_kid (kid : S.kid) : bool =
  String.contains (U.string_of_kid kid) '#' || KidSet.mem kid !pattern_kids


(* The size variables known only at run time that a numeric expression mentions *)
let runtime_kids (nexp : S.nexp) : S.kid list =
  List.filter ~f:is_runtime_kid @@ KidSet.elements (U.tyvars_of_nexp nexp)


(* Whether the numeric expression contains an if *)
let rec contains_conditional (nexp : S.nexp) : bool =
  let S.Nexp_aux (unwrapped, _) = nexp
  in
  match unwrapped with
  | Nexp_if (_, _, _)            -> true
  | Nexp_id _ | Nexp_var _ | Nexp_constant _ -> false
  | Nexp_app (_, arguments)      -> List.exists arguments ~f:contains_conditional
  | Nexp_times (left, right)
  | Nexp_sum (left, right)
  | Nexp_minus (left, right)     -> contains_conditional left || contains_conditional right
  | Nexp_exp operand
  | Nexp_neg operand             -> contains_conditional operand


(* Whether the numeric expression has the size as a part (after simplification): 8 * (if 'b then 2 else 4) has if 'b then 2 else 4 *)
let rec nexp_contains (size : S.nexp) (nexp : S.nexp) : bool =
  U.nexp_identical (U.nexp_simp nexp) size
  ||
  let S.Nexp_aux (unwrapped, _) = nexp
  in
  match unwrapped with
  | Nexp_id _ | Nexp_var _ | Nexp_constant _ -> false
  | Nexp_if (_, when_true, when_false) -> nexp_contains size when_true || nexp_contains size when_false
  | Nexp_app (_, arguments)      -> List.exists arguments ~f:(nexp_contains size)
  | Nexp_times (left, right)
  | Nexp_sum (left, right)
  | Nexp_minus (left, right)     -> nexp_contains size left || nexp_contains size right
  | Nexp_exp operand
  | Nexp_neg operand             -> nexp_contains size operand


(* Whether a numeric expression in the type has the size as a part (see nexp_contains) *)
let rec type_contains_size (size : S.nexp) (typ : S.typ) : bool =
  let S.Typ_aux (unwrapped, _) = typ
  in
  let in_argument (S.A_aux (argument, _) : S.typ_arg) : bool =
    match argument with
    | A_nexp nexp -> nexp_contains size nexp
    | A_typ inner -> type_contains_size size inner
    | A_bool _    -> false
  in
  match unwrapped with
  | Typ_app (_, arguments)         -> List.exists arguments ~f:in_argument
  | Typ_tuple types                -> List.exists types ~f:(type_contains_size size)
  | Typ_exist (_, _, inner)        -> type_contains_size size inner
  | Typ_fn (arguments, result)     -> List.exists (result :: arguments) ~f:(type_contains_size size)
  | Typ_bidir (left, right)        -> type_contains_size size left || type_contains_size size right
  | Typ_internal_unknown | Typ_id _ | Typ_var _ -> false


(*
   The size e of an integer type int(e) that is known only at run time: e mentions an existential size variable,
   as in int('ex#) or int(if 'b then 'p else 'width), or contains an if, as in int(if 'b then 2 else 2) when
   'b is fixed
*)
let runtime_size (environment : Env.t) (typ : S.typ) : S.nexp option =
  match TC.destruct_atom_nexp environment typ with
  | Some nexp when not (List.is_empty (runtime_kids nexp)) || contains_conditional nexp -> Some nexp
  | Some _ | None                                                                           -> None
  | exception _                                                                             -> None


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


(*
   Whether the size matters in the expression: the type of an expression in it that is not an integer or a boolean
   mentions an existential size variable of the size, or, for a size with an if, has the size as a part
   (bits(8 * access_width) has the type bits(8 * (if 'b then 'p else 'width)))
*)
let size_matters (size : S.nexp) (expression : TC.tannot S.exp) : bool =
  let kids = runtime_kids size
  and conditional = contains_conditional size
  and simplified = U.nexp_simp size
  in
  let algebra =
    {
      (Rewriter.pure_exp_alg false ( || )) with
      e_aux = (fun (matters, annotation) ->
          matters
          ||
          let typ = TC.typ_of_annot annotation
          in
          not (is_integer_or_boolean typ)
          && (List.exists kids ~f:(fun kid -> KidSet.mem kid (U.tyvars_of_typ typ)) || (conditional && type_contains_size simplified typ)));
    }
  in
  Rewriter.fold_exp algebra expression


(* Whether the expression uses the variable (free occurrences, see EarlyReturns.free_identifiers) *)
let uses (variable : S.id) (expression : TC.tannot S.exp) : bool =
  IdSet.mem variable (EarlyReturns.free_identifiers [ expression ])


(*
   Whether the expression uses the variable other than in the conditions eq_int(x, v) of the variable's own copies.
   Once a variable is enumerated, it is used only there, so a later round does not enumerate it again.
*)
let uses_outside_copy_conditions (variable : S.id) (expression : TC.tannot S.exp) : bool =
  let without_conditions =
    Rewriter.fold_exp
      {
        Rewriter.id_exp_alg with
        e_app = (fun (function_identifier, arguments) ->
            match arguments with
            | [ S.E_aux (E_id argument, _); S.E_aux (E_lit _, literal_annotation) ]
              when String.equal (U.string_of_id function_identifier) "eq_int" && same_identifier argument variable ->
               S.E_lit (S.L_aux (L_true, fst literal_annotation))
            | [] | [ _ ] | [ _; _ ] | _ :: _ :: _ :: _ -> S.E_app (function_identifier, arguments));
      }
      expression
  in
  uses variable without_conditions


(* Whether the pattern binds the variable *)
let pattern_binds (variable : S.id) (pattern : 'a S.pat) : bool =
  IdSet.mem variable (U.pat_ids pattern)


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


(*
   The size known only at run time of the variable, with the environment of its scope: the variable's type
   where its binder puts it in scope, the environment of the scope (the body of the let, the match arm or
   the function). Its uses are not consulted: a use can be of another variable of the same name, bound inside
   the scope (match instr { LOAD(width) => ... }).
*)
let size_of_variable (variable : S.id) (scope : TC.tannot S.exp) : (S.nexp * Env.t) option =
  let environment = TC.env_of scope
  in
  match Env.lookup_id variable environment with
  | Local (_, typ)                    -> Option.map (runtime_size environment typ) ~f:(fun size -> (size, environment))
  | Register _ | Enum _ | Unbound _   -> None


(* The variable's size, if it is known only at run time and matters (see size_matters) in its scope, the expression *)
let enumerable_size (variable : S.id) (expression : TC.tannot S.exp) : (S.nexp * Env.t) option =
  match size_of_variable variable expression with
  | Some (size, environment) when size_matters size expression && uses_outside_copy_conditions variable expression -> Some (size, environment)
  | Some _ | None                                                                                                   -> None


(*
   The values the size can take, in increasing order, found by Sail's solver (as Type_check.solve_unique does):
   a value of the size under the environment's constraints, then another one, different from those found, and so
   on, until the solver shows there is none left. Raises Left_as_is if there are more values than the maximum
   (or no bounds), or if the solver fails. In an environment whose constraints contradict each other, there are none.

   Each value costs one solver call, and the end two more (one that finds no value, and the check): the 8 values
   of in_page_bytes in vmem_read_addr_width_8 take 10 calls.
*)
let values
    ~(maximum     : int    )
    (environment  : Env.t  )
    (size         : S.nexp ) : Z.t list
  =
  let location = U.nexp_loc size
  and solved = U.mk_kid "size#"
  in
  let environment = Env.add_typ_var location (U.mk_kopt K_int solved) environment
  in
  let abstract = Env.get_abstract_typs environment
  in
  let constraints = List.fold (Env.get_constraints environment) ~init:(U.nc_eq (U.nvar solved) size) ~f:U.nc_and
  in
  let excluding (found : Z.t list) : S.n_constraint =
    List.fold found ~init:constraints ~f:(fun constraints value -> U.nc_and constraints (U.nc_neq (U.nvar solved) (U.nconstant value)))
  in
  let name = U.string_of_nexp size
  in
  (* a failure of the solver (it cannot encode a constraint, its temporary file cannot be written, ...) leaves the function as it is *)
  let solver : 'a. (unit -> 'a) -> 'a = fun call ->
    try call () with
    | exception_ -> raise (Left_as_is (Printf.sprintf "Sail's solver failed on the size %s (%s)" name (Stdlib.Printexc.to_string exception_)))
  in
  let rec search (found : Z.t list) : Z.t list =
    if List.length found > maximum
    then raise (Left_as_is (Printf.sprintf "the size %s can take more than %d values (enumerate-runtime-sizes-max-values)" name maximum));
    match solver (fun () -> Libsail.Constraint.solve_smt location abstract (excluding found) solved) with
    | Some value -> search (value :: found)
    | None       -> begin
        match solver (fun () -> Libsail.Constraint.call_smt location abstract (excluding found)) with
        | Unsat              -> found
        | Sat | Unknown      -> raise (Left_as_is (Printf.sprintf "Sail's solver cannot list the values of the size %s" name))
      end
  in
  List.sort ~compare:Z.compare (search [])


let wrap (annotation : 'a S.annot) (unwrapped : 'a S.exp_aux) : 'a S.exp =
  S.E_aux (unwrapped, annotation)

let annotation_of (expression : 'a S.exp) : 'a S.annot =
  let S.E_aux (_, annotation) = expression
  in
  annotation

let number (value : Z.t) : S.lit =
  S.L_aux (L_num value, Libsail.Parse_ast.Unknown)


(* The expression with each use of the variable replaced by the literal *)
let substitute (variable : S.id) (value : Z.t) (expression : TC.tannot S.exp) : TC.tannot S.exp =
  Rewriter.fold_exp
    {
      Rewriter.id_exp_alg with
      e_aux = (fun (unwrapped, annotation) ->
          match shape unwrapped with
          | Variable_use identifier when same_identifier identifier variable -> wrap annotation @@ E_lit (number value)
          | Variable_use _ | Nested | Other -> wrap annotation unwrapped);
    }
    expression


(* The message of the last branch of a copy, which Sail's typing rules out *)
let unreachable_message (variable : S.id) : string =
  Printf.sprintf "unreachable: %s has no other value" (U.string_of_id variable)


(*
   The statements, copied once per value of the variable's size:
   if eq_int(x, v1) then { statements[x := v1] } else if ... else { assert(false, ...); exit(()) }
   A size with one value is replaced without copies: statements[x := v1].
*)
let enumerate
    ~(maximum   : int                     )
    (variable   : S.id                    )
    (size       : S.nexp                  )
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
  let values = values ~maximum (TC.env_of first) size
  in
  enumerated_variable := Some variable;
  match values with
  | [ value ]          -> substitute variable value segment
  | [] | _ :: _ :: _   -> begin
      let unreachable =
        wrap annotation @@ E_block [
          wrap annotation @@ E_assert (wrap annotation @@ E_lit (L_aux (L_false, Libsail.Parse_ast.Unknown)), wrap annotation @@ E_lit (L_aux (L_string (unreachable_message variable), Libsail.Parse_ast.Unknown)));
          wrap annotation @@ E_exit (wrap annotation @@ E_lit (L_aux (L_unit, Libsail.Parse_ast.Unknown)));
        ]
      in
      List.fold_right values ~init:unreachable ~f:(fun value otherwise ->
          let condition =
            wrap annotation @@ E_app (U.mk_id "eq_int", [ wrap annotation @@ E_id variable; wrap annotation @@ E_lit (number value) ])
          in
          wrap annotation @@ E_if (condition, substitute variable value segment, otherwise))
    end


(*
   The body of a binder of the variable, with the statements that depend on its size enumerated:
   from the first statement that uses it to the end of the one with its last use, or inside the let, block, if
   or match that contains all uses (in each branch that uses it), see the comment at the top.
*)
let rec enumerate_in
    ~(maximum : int                )
    (variable : S.id               )
    (size     : S.nexp             )
    (body     : TC.tannot S.exp    ) : TC.tannot S.exp
  =
  let S.E_aux (unwrapped, annotation) = body
  in
  let recurse = enumerate_in ~maximum variable size
  in
  let in_branch (branch : TC.tannot S.exp) : TC.tannot S.exp =
    if uses variable branch then recurse branch else branch
  in
  let in_arm (S.Pat_aux (unwrapped_arm, arm_annotation) as arm : TC.tannot S.pexp) : TC.tannot S.pexp =
    match unwrapped_arm with
    | Pat_exp (pattern, arm_body)         -> S.Pat_aux (Pat_exp (pattern, in_branch arm_body), arm_annotation)
    | Pat_when (pattern, guard, arm_body) -> if uses variable guard then arm else S.Pat_aux (Pat_when (pattern, guard, in_branch arm_body), arm_annotation)
  in
  let arm_pattern (S.Pat_aux (unwrapped_arm, _) : TC.tannot S.pexp) : TC.tannot S.pat =
    match unwrapped_arm with
    | Pat_exp (pattern, _)     -> pattern
    | Pat_when (pattern, _, _) -> pattern
  in
  let arm_guard_uses (S.Pat_aux (unwrapped_arm, _) : TC.tannot S.pexp) : bool =
    match unwrapped_arm with
    | Pat_exp (_, _)         -> false
    | Pat_when (_, guard, _) -> uses variable guard
  in
  match unwrapped with
  | E_let (pattern, bound_value, let_body) when not (uses variable bound_value) && not (pattern_binds variable pattern) ->
     wrap annotation @@ E_let (pattern, bound_value, recurse let_body)
  | E_if (condition, when_true, when_false) when not (uses variable condition) ->
     wrap annotation @@ E_if (condition, in_branch when_true, in_branch when_false)
  | E_match (matched, arms)
    when not (uses variable matched)
      && not (List.exists arms ~f:(fun arm -> pattern_binds variable (arm_pattern arm) || arm_guard_uses arm)) ->
     wrap annotation @@ E_match (matched, List.map arms ~f:in_arm)
  | E_block statements -> begin
      let indexed = List.mapi statements ~f:(fun index statement -> (index, statement))
      in
      let using = List.filter indexed ~f:(fun (_, statement) -> uses variable statement)
      in
      match using, List.last using with
      | [], _ | _, None -> body
      | [ (index, (S.E_aux (unwrapped_statement, _) as statement)) ], Some _ when (match shape unwrapped_statement with Nested -> true | Variable_use _ | Other -> false) -> begin
          wrap annotation @@ E_block (List.mapi statements ~f:(fun position statement' ->
              if Int.equal position index then recurse statement else statement'))
        end
      | (first, _) :: _, Some (last, _) -> begin
          let before = List.filteri statements ~f:(fun index _ -> index < first)
          and segment = List.filteri statements ~f:(fun index _ -> index >= first && index <= last)
          and after = List.filteri statements ~f:(fun index _ -> index > last)
          in
          wrap annotation @@ E_block (List.concat [ before; [ enumerate ~maximum variable size segment ]; after ])
        end
    end
  | E_let _ | E_if _ | E_match _
  | E_id _ | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _
  | E_cons _ | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _
  | E_assert _ | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _
  | E_constraint _ | E_exit _ | E_throw _ | E_typ _ | E_var _ | E_try _ -> enumerate ~maximum variable size [ body ]


(*
   One round: the first variable bound by a let or a match arm in the body whose size is enumerable is
   enumerated in its scope; the rest of the body is left as it is.
   enumerated_variable tells which variable, if any.
*)
let rec enumerate_binder
    ~(maximum  : int             )
    (variables : S.id list       )
    (body      : TC.tannot S.exp ) : TC.tannot S.exp
  =
  let enumerable =
    List.find_map variables ~f:(fun variable ->
        Option.map (enumerable_size variable body) ~f:(fun (size, _) -> (variable, size)))
  in
  match enumerable with
  | Some (variable, size) -> enumerate_in ~maximum variable size body
  | None                  -> enumerate_inner_binders ~maximum body

and enumerate_inner_binders
    ~(maximum : int             )
    (body     : TC.tannot S.exp ) : TC.tannot S.exp
  =
  let S.E_aux (unwrapped, annotation) = body
  in
  (* after the round's variable is enumerated, the rest of the body is left as it is *)
  let recurse (expression : TC.tannot S.exp) : TC.tannot S.exp =
    if Option.is_some !enumerated_variable then expression else enumerate_inner_binders ~maximum expression
  and binder (variables : S.id list) (scope : TC.tannot S.exp) : TC.tannot S.exp =
    if Option.is_some !enumerated_variable then scope else enumerate_binder ~maximum variables scope
  in
  let arm (S.Pat_aux (unwrapped_arm, arm_annotation) : TC.tannot S.pexp) : TC.tannot S.pexp =
    match unwrapped_arm with
    | Pat_exp (pattern, arm_body)         -> S.Pat_aux (Pat_exp (pattern, binder (IdSet.elements (U.pat_ids pattern)) arm_body), arm_annotation)
    | Pat_when (pattern, guard, arm_body) -> S.Pat_aux (Pat_when (pattern, guard, binder (IdSet.elements (U.pat_ids pattern)) arm_body), arm_annotation)
  in
  match unwrapped with
  | E_let (pattern, bound_value, let_body) -> begin
      let bound_value = recurse bound_value
      in
      wrap annotation @@ E_let (pattern, bound_value, binder (IdSet.elements (U.pat_ids pattern)) let_body)
    end
  | E_match (matched, arms) -> begin
      let matched = recurse matched
      in
      wrap annotation @@ E_match (matched, List.map arms ~f:arm)
    end
  | E_block statements -> wrap annotation @@ E_block (List.map statements ~f:recurse)
  | E_if (condition, when_true, when_false) -> begin
      let condition = recurse condition
      in
      let when_true = recurse when_true
      in
      wrap annotation @@ E_if (condition, when_true, recurse when_false)
    end
  | E_typ (typ, inner) -> wrap annotation @@ E_typ (typ, recurse inner)
  | E_var (target, bound_value, var_body) -> begin
      let bound_value = recurse bound_value
      in
      wrap annotation @@ E_var (target, bound_value, recurse var_body)
    end
  | E_try (tried, arms) -> begin
      let tried = recurse tried
      in
      wrap annotation @@ E_try (tried, List.map arms ~f:arm)
    end
  | E_id _ | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _ | E_cons _
  | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _ | E_assert _
  | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _ | E_constraint _
  | E_exit _ | E_throw _ -> body


(*
   The variables bound by lets and match arms in the body whose sizes are enumerable, each with its size and
   the environment of its first use, in the order enumerate_binder meets them (used to decide whether a
   parameter must be split first, see find_split)
*)
let rec inner_sizes (body : TC.tannot S.exp) : (S.id * S.nexp * Env.t) list =
  let S.E_aux (unwrapped, _) = body
  in
  let in_scope (variables : S.id list) (scope : TC.tannot S.exp) : (S.id * S.nexp * Env.t) list =
    List.append
      (List.filter_map variables ~f:(fun variable ->
           Option.map (enumerable_size variable scope) ~f:(fun (size, environment) -> (variable, size, environment))))
      (inner_sizes scope)
  in
  let in_arm (S.Pat_aux (unwrapped_arm, _) : TC.tannot S.pexp) : (S.id * S.nexp * Env.t) list =
    match unwrapped_arm with
    | Pat_exp (pattern, arm_body)     -> in_scope (IdSet.elements (U.pat_ids pattern)) arm_body
    | Pat_when (pattern, _, arm_body) -> in_scope (IdSet.elements (U.pat_ids pattern)) arm_body
  in
  match unwrapped with
  | E_let (pattern, bound_value, let_body)  -> List.append (inner_sizes bound_value) (in_scope (IdSet.elements (U.pat_ids pattern)) let_body)
  | E_match (matched, arms)                 -> List.append (inner_sizes matched) (List.concat_map arms ~f:in_arm)
  | E_block statements                      -> List.concat_map statements ~f:inner_sizes
  | E_if (condition, when_true, when_false) -> List.concat_map [ condition; when_true; when_false ] ~f:inner_sizes
  | E_typ (_, inner)                        -> inner_sizes inner
  | E_var (_, bound_value, var_body)        -> List.append (inner_sizes bound_value) (inner_sizes var_body)
  | E_try (tried, arms)                     -> List.append (inner_sizes tried) (List.concat_map arms ~f:in_arm)
  | E_id _ | E_lit _ | E_app _ | E_tuple _ | E_loop _ | E_for _ | E_vector _ | E_vector_append _ | E_list _ | E_cons _
  | E_struct _ | E_struct_update _ | E_field _ | E_assign _ | E_sizeof _ | E_return _ | E_config _ | E_ref _ | E_assert _
  | E_undef | E_internal_plet _ | E_internal_return _ | E_internal_value _ | E_internal_assume _ | E_constraint _
  | E_exit _ | E_throw _ -> []


(* The maximum number of rounds (variables enumerated) in one function, against a rewrite that would not stop *)
let maximum_rounds = 64


(* The clause type-checked again; raises Left_as_is if it does not type-check *)
let check_clause
    (environment   : Env.t              )
    (function_type : S.typquant * S.typ )
    (clause        : TC.tannot S.funcl  ) : TC.tannot S.funcl
  =
  let type_quantifier, typ = function_type
  in
  let S.FCL_aux (FCL_funcl (identifier, _), _) = clause
  in
  let clause_environment = Env.add_typquant (U.id_loc identifier) type_quantifier environment
  in
  try
    TC.check_funcl clause_environment (TC.strip_funcl clause) typ
  with
  | Libsail.Type_error.Type_error (_, error) ->
     raise (Left_as_is (Printf.sprintf "the copies in %s do not type-check (%s)" (U.string_of_id identifier) (fst (Libsail.Type_error.string_of_type_error error))))


(*
   The clause with the sizes of its variables enumerated in place, one variable per round, type-checked after
   each round (see the comment at the top); None if nothing was enumerated. The variables are those bound inside
   its body, and its parameters: a parameter that could be split into helpers has been (see rewrite_function),
   and one that cannot, such as a parameter of a function with several clauses, is enumerated in place.
*)
let enumerate_inner_sizes
    (environment   : Env.t              )
    (function_type : S.typquant * S.typ )
    (clause        : TC.tannot S.funcl  ) : TC.tannot S.funcl option
  =
  let maximum = Configuration.(get runtime_size_maximum_values)
  in
  let round (clause : TC.tannot S.funcl) : TC.tannot S.funcl option =
    let S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (pexp, pexp_annotation)), clause_annotation) = clause
    in
    enumerated_variable := None;
    let rewritten_pexp =
      match pexp with
      | Pat_exp (pattern, body)         -> S.Pat_exp (pattern, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) body)
      | Pat_when (pattern, guard, body) -> S.Pat_when (pattern, guard, enumerate_binder ~maximum (IdSet.elements (U.pat_ids pattern)) body)
    in
    match !enumerated_variable with
    | None   -> None
    | Some _ -> Some (check_clause environment function_type (S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (rewritten_pexp, pexp_annotation)), clause_annotation)))
  in
  let rec rounds (count : int) (clause : TC.tannot S.funcl) (changed : bool) : TC.tannot S.funcl option =
    if count > maximum_rounds
    then raise (Left_as_is (Printf.sprintf "more than %d sizes to enumerate" maximum_rounds));
    match round clause with
    | Some rewritten -> rounds (count + 1) rewritten true
    | None           -> if changed then Some clause else None
  in
  rounds 1 clause false


(* The argument types and the result type of a function type *)
let function_type_parts (typ : S.typ) : S.typ list * S.typ =
  match typ with
  | S.Typ_aux (Typ_fn (arguments, result), _) -> (arguments, result)
  | S.Typ_aux ((Typ_internal_unknown | Typ_id _ | Typ_var _ | Typ_bidir _ | Typ_tuple _ | Typ_app _ | Typ_exist _), _) ->
     raise (Left_as_is "the function's type is not a function type")


(*
   The patterns of the parameters of a clause, one per argument type; None if the clause's pattern is not a tuple
   with one per argument (no parameter of such a function is split)
*)
let parameter_patterns (pattern : 'a S.pat) (argument_count : int) : 'a S.pat list option =
  let rec without_annotations (pattern : 'a S.pat) : 'a S.pat =
    match pattern with
    | S.P_aux (P_typ (_, inner), _) -> without_annotations inner
    | S.P_aux ((P_lit _ | P_wild | P_or _ | P_not _ | P_as _ | P_id _ | P_var _ | P_app _ | P_vector _ | P_vector_concat _
               | P_vector_subrange _ | P_tuple _ | P_list _ | P_cons _ | P_string_append _ | P_struct _), _) -> pattern
  in
  if
    Int.equal argument_count 1
  then
    Some [ pattern ]
  else
    match without_annotations pattern with
    | S.P_aux (P_tuple patterns, _) when Int.equal (List.length patterns) argument_count -> Some patterns
    | S.P_aux ((P_lit _ | P_wild | P_or _ | P_not _ | P_as _ | P_typ _ | P_id _ | P_var _ | P_app _ | P_vector _ | P_vector_concat _
               | P_vector_subrange _ | P_tuple _ | P_list _ | P_cons _ | P_string_append _ | P_struct _), _) -> None


(* The variable that a parameter pattern binds, if it is one variable (possibly with a type annotation) *)
let rec parameter_variable (pattern : 'a S.pat) : S.id option =
  match pattern with
  | S.P_aux (P_id identifier, _)  -> Some identifier
  | S.P_aux (P_typ (_, inner), _) -> parameter_variable inner
  | S.P_aux ((P_lit _ | P_wild | P_or _ | P_not _ | P_as _ | P_var _ | P_app _ | P_vector _ | P_vector_concat _
             | P_vector_subrange _ | P_tuple _ | P_list _ | P_cons _ | P_string_append _ | P_struct _), _) -> None


(* The size variables that the type quantifier introduces *)
let quantified_kids (type_quantifier : S.typquant) : S.kid list =
  List.map ~f:U.kopt_kid (U.quant_kopts type_quantifier)


(*
   A parameter whose size is enumerated by splitting the function into helpers (see the comment at the top):
   which one (and where in the parameters), the size variable of the function's quantifier that is its size
   ('width of int('width), or the 'fv1#ex2# that Sail gives a parameter of type word_width), and its values.
   The helpers have that size variable, and those it fixes, replaced by the value (see fixed_kids).
*)
type split =
  {
    parameter : S.id;
    position  : int;
    kid       : S.kid;
    values    : Z.t list;
  }


(*
   The parameter to split the function on, if any:
   * the first one whose size is known only at run time (int('ex#)), and a size variable of the function
     (as Sail gives a parameter of type word_width), and matters in the body;
   * otherwise, the first parameter of type int('w), with 'w a size variable of the function, that a size inside
     the body depends on: fixing 'w to each of its values bounds that size, and changes the values it can take
     (or gives it values, when it has none without). In vmem_read_addr, in_page_bytes can take the values 1 to 8
     ('width in {1, 2, 4, 8}), but only 1 when 'width is 1, 1 and 2 when 'width is 2, ...
*)
let find_split
    ~(maximum          : int                   )
    (clause_environment : Env.t                )
    (type_quantifier   : S.typquant            )
    (argument_types    : S.typ list            )
    (patterns          : TC.tannot S.pat list  )
    (body              : TC.tannot S.exp       ) : split option
  =
  let parameters : (int * S.id * S.typ) list =
    List.filter_mapi (List.zip_exn patterns argument_types) ~f:(fun position (pattern, typ) ->
        Option.map (parameter_variable pattern) ~f:(fun variable -> (position, variable, typ)))
  in
  (*
     The size variable of the function that is the size of a parameter of type int('w). Sail's val spec gives
     a parameter of an existential type such as word_width one too: it lifts {'n, 'n in {1, 2, 4, 8}. int('n)}
     into the quantifier as 'fv1#ex2# with the constraint 'fv1#ex2# in {1, 2, 4, 8}.
  *)
  let function_kid (typ : S.typ) : S.kid option =
    match TC.destruct_atom_nexp clause_environment typ with
    | Some (S.Nexp_aux (Nexp_var kid, _)) when List.exists (quantified_kids type_quantifier) ~f:(same_kid kid) -> Some kid
    | Some _ | None                                                                                         -> None
    | exception _                                                                                           -> None
  in
  (*
     The values are those of the parameter's declared type, in the clause's environment: the environment of a use
     can know more. In

       function f(addr, width) = if width == 1 then g() else read_mem(addr, width)

     the use in read_mem is where width != 1, and a dispatcher over 2, 4 and 8 only would fail for width = 1.
     A parameter whose size is not a size variable of the function is not split (see rewrite_function).
  *)
  let existential =
    List.find_map parameters ~f:(fun (position, parameter, typ) ->
        match enumerable_size parameter body, function_kid typ with
        | Some _, Some kid -> Some { parameter; position; kid; values = values ~maximum clause_environment (U.nvar kid) }
        | Some _, None | None, (Some _ | None) -> None)
  in
  match existential with
  | Some split -> Some split
  | None       -> begin
      let values_or_none (environment : Env.t) (size : S.nexp) : Z.t list option =
        match values ~maximum environment size with
        | possible               -> Some possible
        | exception Left_as_is _ -> None
      in
      (* whether the size depends on the size variable kid, which can take the values kid_values *)
      let depends_on (kid : S.kid) (kid_values : Z.t list) ((_, size, environment) : S.id * S.nexp * Env.t) : bool =
        let unfixed = values_or_none environment size
        in
        let fixed =
          List.map kid_values ~f:(fun value ->
              values_or_none (Env.add_constraint (U.nc_eq (U.nvar kid) (U.nconstant value)) environment) size)
        in
        List.for_all fixed ~f:Option.is_some
        &&
        List.exists fixed ~f:(fun fixed_values ->
            not (Option.equal (List.equal Z.equal) fixed_values unfixed))
      in
      (* the solver is asked about 'w only if the body has sizes to enumerate *)
      match inner_sizes body with
      | []    -> None
      | sizes -> begin
          List.find_map parameters ~f:(fun (position, parameter, typ) ->
              match function_kid typ with
              | None     -> None
              | Some kid -> begin
                  match values_or_none clause_environment (U.nvar kid) with
                  | Some kid_values when List.exists sizes ~f:(depends_on kid kid_values) -> Some { parameter; position; kid; values = kid_values }
                  | Some _ | None                                                       -> None
                end)
        end
    end


(* The name of the helper for the value of the parameter: execute_LOAD_width_1 *)
let helper_name (function_identifier : S.id) (split : split) (value : Z.t) : S.id =
  let value_name =
    if Z.lt value Z.zero
    then "minus_" ^ Z.to_string (Z.neg value)
    else Z.to_string value
  in
  U.mk_id (Printf.sprintf "%s_%s_%s" (U.string_of_id function_identifier) (U.string_of_id split.parameter) value_name)


(*
   The size variables of the type quantifier that the value of the split parameter fixes, each with its value:
   'w itself, and those that a constraint then makes equal to a constant. Sail's toplevel_nexps rewrite gives
   a result type bits(8 * 'width) its own size variable,

     forall 'width 'p8_times_width, 'width in {1, 2, 4, 8} & 'p8_times_width == 8 * 'width. ... -> bits('p8_times_width)

   and 'width = 2 fixes 'p8_times_width to 16: the helper's result type is bits(16).
*)
let fixed_kids
    (type_quantifier : S.typquant )
    (split           : split      )
    (value           : Z.t        ) : S.nexp KBindings.t
  =
  let constraints =
    List.concat_map type_quantifier ~f:(fun (S.QI_aux (item, _)) ->
        match item with
        | QI_constraint numeric_constraint -> U.constraint_conj numeric_constraint
        | QI_id _                          -> [])
  in
  let quantified = quantified_kids type_quantifier
  in
  (* a constraint 'k == e, with 'k a quantified size variable not fixed yet and e without size variables once those fixed are replaced *)
  let fixes (bindings : S.nexp KBindings.t) (numeric_constraint : S.n_constraint) : (S.kid * S.nexp) option =
    let solve (variable_side : S.typ_arg) (other_side : S.typ_arg) : (S.kid * S.nexp) option =
      match variable_side, other_side with
      | S.A_aux (A_nexp (S.Nexp_aux (Nexp_var kid, _)), _), S.A_aux (A_nexp other, _)
        when List.exists quantified ~f:(same_kid kid) && not (KBindings.mem kid bindings) -> begin
          let other = U.nexp_simp (U.subst_kids_nexp bindings other)
          in
          if KidSet.is_empty (U.tyvars_of_nexp other) then Some (kid, other) else None
        end
      | S.A_aux ((A_nexp _ | A_typ _ | A_bool _), _), S.A_aux ((A_nexp _ | A_typ _ | A_bool _), _) -> None
    in
    match U.unaux_constraint numeric_constraint with
    | NC_equal (left, right) -> Option.first_some (solve left right) (solve right left)
    | NC_not_equal _ | NC_ge _ | NC_gt _ | NC_le _ | NC_lt _ | NC_set _ | NC_or _ | NC_and _ | NC_app _ | NC_id _ | NC_var _ | NC_true | NC_false -> None
  in
  let rec close (bindings : S.nexp KBindings.t) : S.nexp KBindings.t =
    match List.find_map constraints ~f:(fixes bindings) with
    | Some (kid, fixed_value) -> close (KBindings.add kid fixed_value bindings)
    | None                    -> bindings
  in
  close (KBindings.singleton split.kid (U.nconstant value))


(* The type with its numeric expressions simplified: bits(8 * 1) becomes bits(8) *)
let rec simplify_type (typ : S.typ) : S.typ =
  let S.Typ_aux (unwrapped, location) = typ
  in
  let simplified : S.typ_aux =
    match unwrapped with
    | Typ_internal_unknown | Typ_id _ | Typ_var _ -> unwrapped
    | Typ_fn (arguments, result)      -> Typ_fn (List.map ~f:simplify_type arguments, simplify_type result)
    | Typ_bidir (left, right)         -> Typ_bidir (simplify_type left, simplify_type right)
    | Typ_tuple types                 -> Typ_tuple (List.map ~f:simplify_type types)
    | Typ_app (identifier, arguments) -> Typ_app (identifier, List.map ~f:simplify_type_argument arguments)
    | Typ_exist (kinded_ids, numeric_constraint, inner) -> Typ_exist (kinded_ids, U.constraint_simp numeric_constraint, simplify_type inner)
  in
  S.Typ_aux (simplified, location)

and simplify_type_argument (argument : S.typ_arg) : S.typ_arg =
  let S.A_aux (unwrapped, location) = argument
  in
  let simplified : S.typ_arg_aux =
    match unwrapped with
    | A_typ typ                -> A_typ (simplify_type typ)
    | A_nexp nexp              -> A_nexp (U.nexp_simp nexp)
    | A_bool numeric_constraint -> A_bool (U.constraint_simp numeric_constraint)
  in
  S.A_aux (simplified, location)


(*
   The val spec and function of the helper for one value of the split parameter (untyped): the function's
   signature without the parameter, with the size variables the value fixes (see fixed_kids) replaced by their
   values, in the types, the constraints and the annotations of the body; its body with the value in place of
   the parameter. Constraints left without size variables hold for the value and are left out.
*)
let helper_definitions
    (helper          : S.id                  )
    (split           : split                 )
    (value           : Z.t                   )
    (type_quantifier : S.typquant            )
    (argument_types  : S.typ list            )
    (result_type     : S.typ                 )
    (patterns        : TC.tannot S.pat list  )
    (body            : TC.tannot S.exp       ) : U.untyped_def list
  =
  let without_parameter : 'a. 'a list -> 'a list = fun items ->
    List.filteri items ~f:(fun position _ -> not (Int.equal position split.position))
  in
  let bindings = fixed_kids type_quantifier split value
  in
  let substitute_type (typ : S.typ) : S.typ =
    simplify_type (U.subst_kids_typ bindings typ)
  in
  let quantifier : S.typquant =
    List.filter_map type_quantifier ~f:(fun (S.QI_aux (item, location)) ->
        match item with
        | QI_id kinded_id when KBindings.mem (U.kopt_kid kinded_id) bindings -> None
        | QI_id _                                                            -> Some (S.QI_aux (item, location))
        | QI_constraint numeric_constraint -> begin
            let substituted = U.constraint_simp (U.subst_kids_nc bindings numeric_constraint)
            in
            if KidSet.is_empty (U.tyvars_of_constraint substituted)
            then None
            else Some (S.QI_aux (QI_constraint substituted, location))
          end)
  in
  let argument_types =
    match without_parameter argument_types with
    | []    -> [ U.unit_typ ]
    | types -> List.map types ~f:substitute_type
  in
  let val_spec =
    U.mk_val_spec (VS_val_spec (U.mk_typschm quantifier (U.function_typ argument_types (substitute_type result_type)), helper, None))
  in
  let substitute_annotations (expression : TC.tannot S.exp) : TC.tannot S.exp =
    Libsail.Spec_analysis.nexp_subst_exp bindings expression
  and substitute_pattern_annotations (pattern : TC.tannot S.pat) : TC.tannot S.pat =
    Libsail.Spec_analysis.nexp_subst_pat bindings pattern
  in
  let pattern : U.uannot S.pat =
    match List.map (without_parameter patterns) ~f:(fun pattern -> TC.strip_pat (substitute_pattern_annotations pattern)) with
    | []          -> U.mk_pat (P_lit (U.mk_lit L_unit))
    | [ pattern ] -> pattern
    | patterns    -> U.mk_pat (P_tuple patterns)
  in
  let helper_body =
    TC.strip_exp @@ substitute_annotations @@ substitute split.parameter value body
  in
  [ val_spec; U.mk_fundef [ U.mk_funcl helper pattern helper_body ] ]


(*
   The body of the function split into helpers (untyped):
   if eq_int(x, v1) then f_x_v1(other parameters) else if ... else { assert(false, ...); exit(()) }
*)
let dispatcher_body
    (helpers  : (Z.t * S.id) list )
    (split    : split             )
    (patterns : 'a S.pat list     ) : U.uannot S.exp
  =
  let arguments =
    match List.filteri patterns ~f:(fun position _ -> not (Int.equal position split.position)) with
    | []       -> [ U.mk_lit_exp L_unit ]
    | patterns -> List.map patterns ~f:(fun pattern ->
                      match parameter_variable pattern with
                      | Some variable -> U.mk_exp (E_id variable)
                      | None          -> raise (Left_as_is "a parameter that is not a variable"))
  in
  let unreachable =
    U.mk_exp (E_block [
                  U.mk_exp (E_assert (U.mk_lit_exp L_false, U.mk_lit_exp (L_string (unreachable_message split.parameter))));
                  U.mk_exp (E_exit (U.mk_lit_exp L_unit));
                ])
  in
  List.fold_right helpers ~init:unreachable ~f:(fun (value, helper) otherwise ->
      let condition = U.mk_exp (E_app (U.mk_id "eq_int", [ U.mk_exp (E_id split.parameter); U.mk_lit_exp (L_num value) ]))
      in
      U.mk_exp (E_if (condition, U.mk_exp (E_app (helper, arguments)), otherwise)))


(*
   The definitions that replace the definition of a function (its DEF_fundef), and the environment with the
   helpers' val specs: the dispatcher's helpers (each rewritten in turn) and the dispatcher, if a parameter is
   split; otherwise, or if splitting fails, the function with its sizes enumerated in place. None if nothing
   changes. Raises Left_as_is.
*)
let rec rewrite_function
    (environment          : Env.t              )
    (function_type        : S.typquant * S.typ )
    (definition_annotation : Env.t S.def_annot )
    (fundef               : TC.tannot S.fundef )
  : (TC.typed_def list * Env.t) option
  =
  let maximum = Configuration.(get runtime_size_maximum_values)
  in
  let S.FD_aux (FD_function (recursion, type_annotation, clauses), fundef_annotation) = fundef
  in
  let as_definitions (clauses : TC.tannot S.funcl list) : TC.typed_def list =
    [ S.DEF_aux (DEF_fundef (FD_aux (FD_function (recursion, type_annotation, clauses), fundef_annotation)), definition_annotation) ]
  in
  match clauses with
  | [ S.FCL_aux (FCL_funcl (identifier, S.Pat_aux (Pat_exp (pattern, body), _)), _) as clause ] -> begin
      let type_quantifier, typ = function_type
      in
      let argument_types, result_type = function_type_parts typ
      in
      let clause_environment = Env.add_typquant (U.id_loc identifier) type_quantifier environment
      in
      (* the dispatcher passes the other parameters on to the helpers: each must be a variable *)
      let find_split () : (split * TC.tannot S.pat list) option =
        match parameter_patterns pattern (List.length argument_types) with
        | Some patterns when List.for_all patterns ~f:(fun pattern -> Option.is_some (parameter_variable pattern)) ->
           Option.map (find_split ~maximum clause_environment type_quantifier argument_types patterns body) ~f:(fun split -> (split, patterns))
        | Some _ | None -> None
      in
      (* the helpers (each rewritten in turn) and the dispatcher, type-checked; raises Left_as_is *)
      let split_into_helpers (split : split) (patterns : TC.tannot S.pat list) : TC.typed_def list * Env.t =
        if binds_or_assigns split.parameter body
        then raise (Left_as_is (Printf.sprintf "%s is bound again or assigned in the function" (U.string_of_id split.parameter)));
        let helpers = List.map split.values ~f:(fun value -> (value, helper_name identifier split value))
        in
        List.iter helpers ~f:(fun (_, helper) ->
            if Option.is_some (EarlyReturns.val_spec environment helper)
            then raise (Left_as_is (Printf.sprintf "the name of the helper %s is taken" (U.string_of_id helper))));
        (* the helpers, type-checked one after the other, each rewritten in turn *)
        let helper_definitions, environment =
          List.fold helpers ~init:([], environment) ~f:(fun (definitions, environment) (value, helper) ->
              let untyped = helper_definitions helper split value type_quantifier argument_types result_type patterns body
              in
              let checked, environment =
                try TC.check_defs environment untyped with
                | Libsail.Type_error.Type_error (_, error) ->
                   raise (Left_as_is (Printf.sprintf "the helper %s does not type-check (%s)" (U.string_of_id helper) (fst (Libsail.Type_error.string_of_type_error error))))
              in
              let rewritten, environment =
                List.fold checked ~init:([], environment) ~f:(fun (rewritten, environment) definition ->
                    match definition with
                    | S.DEF_aux (DEF_fundef helper_fundef, helper_annotation) -> begin
                        match rewrite_function environment (Env.get_val_spec helper environment) helper_annotation helper_fundef with
                        | Some (replacement, environment) -> (List.append rewritten replacement, environment)
                        | None                            -> (List.append rewritten [ definition ], environment)
                      end
                    | S.DEF_aux (_, _) -> (List.append rewritten [ definition ], environment))
              in
              (List.append definitions rewritten, environment))
        in
        let dispatcher =
          let untyped = U.mk_funcl identifier (TC.strip_pat pattern) (dispatcher_body helpers split patterns)
          in
          try TC.check_funcl (Env.add_typquant (U.id_loc identifier) type_quantifier environment) untyped typ with
          | Libsail.Type_error.Type_error (_, error) ->
             raise (Left_as_is (Printf.sprintf "the dispatcher of %s does not type-check (%s)" (U.string_of_id identifier) (fst (Libsail.Type_error.string_of_type_error error))))
        in
        (List.append helper_definitions (as_definitions [ dispatcher ]), environment)
      in
      let in_place () : (TC.typed_def list * Env.t) option =
        Option.map (enumerate_inner_sizes environment function_type clause) ~f:(fun rewritten -> (as_definitions [ rewritten ], environment))
      in
      (*
         A split that fails (a parameter with more values than the maximum, or helpers or a dispatcher that do not
         type-check) falls back to enumerating in place, the parameter included, as for a function that cannot be split
      *)
      match Option.map (find_split ()) ~f:(fun (split, patterns) -> split_into_helpers split patterns) with
      | None                              -> in_place ()
      | Some split                        -> Some split
      | exception Left_as_is split_reason -> begin
          match in_place () with
          | Some rewritten              -> Some rewritten
          | None                        -> raise (Left_as_is split_reason)
          | exception Left_as_is reason -> raise (Left_as_is (Printf.sprintf "%s (splitting it into helpers: %s)" reason split_reason))
        end
    end
  | [] | [ S.FCL_aux (FCL_funcl (_, S.Pat_aux (Pat_when _, _)), _) ] | _ :: _ :: _ -> begin
      (* several clauses, or a guard: no parameter is split, all sizes are enumerated in place *)
      let rewritten = List.map clauses ~f:(enumerate_inner_sizes environment function_type)
      in
      if
        List.for_all rewritten ~f:Option.is_none
      then
        None
      else
        Some (as_definitions (List.map2_exn clauses rewritten ~f:(fun original rewritten -> Option.value rewritten ~default:original)), environment)
    end


(*
   The rewrite, with the signature of Sail's rewrites (Libsail.Rewrites.rewrite_sequence).
   It changes only the functions that enumerate-runtime-sizes selects; without that option, nothing.
   The environment it returns has the helpers' val specs.
*)
let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Env.t                             )
    (ast         : TC.typed_ast                      ) : Libsail.Initial_check.ctx * TC.typed_ast * Libsail.Effects.side_effect_info * Env.t
  =
  let enumeration = Configuration.(get runtime_size_enumeration)
  in
  let rewrite_definition (environment : Env.t) (definition : TC.typed_def) : TC.typed_def list * Env.t =
    let S.DEF_aux (unwrapped, definition_annotation) = definition
    in
    match unwrapped with
    | DEF_fundef fundef -> begin
        let identifier = U.id_of_fundef fundef
        in
        let function_name = U.string_of_id identifier
        in
        if
          not (Configuration.RuntimeSizeEnumeration.applies_to enumeration function_name)
        then
          ([ definition ], environment)
        else
          match EarlyReturns.val_spec environment identifier with
          | None               -> ([ definition ], environment)
          | Some function_type -> begin
              pattern_kids := pattern_kids_of_fundef fundef;
              match rewrite_function environment function_type definition_annotation fundef with
              | Some (replacement, environment) -> (replacement, environment)
              | None                            -> ([ definition ], environment)
              | exception Left_as_is reason     -> begin
                  Logging.warning [%here] @@ lazy (PP.format "Kept the sizes of %s that are known only at run time: %s" function_name reason);
                  Base.Hashtbl.set failures ~key:function_name ~data:reason;
                  ([ definition ], environment)
                end
            end
      end
    | DEF_type _                  -> ([ definition ], environment)
    | DEF_constraint _            -> ([ definition ], environment)
    | DEF_val _                   -> ([ definition ], environment)
    | DEF_register _              -> ([ definition ], environment)
    | DEF_internal_mutrec _       -> ([ definition ], environment)
    | DEF_let (_, _)              -> ([ definition ], environment)
    | DEF_impl _                  -> ([ definition ], environment)
    | DEF_mapdef _                -> ([ definition ], environment)
    | DEF_outcome (_, _)          -> ([ definition ], environment)
    | DEF_scattered _             -> ([ definition ], environment)
    | DEF_measure (_, _, _)       -> ([ definition ], environment)
    | DEF_loop_measures (_, _)    -> ([ definition ], environment)
    | DEF_instantiation (_, _)    -> ([ definition ], environment)
    | DEF_overload (_, _)         -> ([ definition ], environment)
    | DEF_fixity (_, _, _)        -> ([ definition ], environment)
    | DEF_default _               -> ([ definition ], environment)
    | DEF_pragma (_, _)           -> ([ definition ], environment)
  in
  let definitions, env =
    List.fold ast.defs ~init:([], env) ~f:(fun (definitions, environment) definition ->
        let replacement, environment = rewrite_definition environment definition
        in
        (List.rev_append replacement definitions, environment))
  in
  (context, { ast with defs = List.rev definitions }, effect_info, env)

(*
   Whether a let that only names the value a match matches on can be left out. In

     let x = S in match x { ... }        (Sail's ANF names every matched value)

   the let can be left out when the cases do not use x: muSail matches on a statement, so this is

     match S { ... }

   which has the same meaning. It matters for Rocq: each let extends the context of everything after it.
   A decoder written as a chain of such matches, one per encoding, each nested in the previous one's
   last case, puts every earlier let in the context of every later match, and coqc slows down a lot.

   This module decides; Translation.of_statement makes the match with S as its scrutinee.
*)
open ExtBase

module Statement = Nanosail.Ast.Statement
module Type      = Nanosail.Ast.Type


(* The variable a match matches on: x in match x { ... } *)
let matched_variable (match_pattern : Statement.match_pattern) : Identifier.t =
  match match_pattern with
  | MatchList { matched; _ }      -> matched
  | MatchProduct { matched; _ }   -> matched
  | MatchTuple { matched; _ }     -> matched
  | MatchBool { condition; _ }    -> condition
  | MatchEnum { matched; _ }      -> matched
  | MatchVariant { matched; _ }   -> matched
  | MatchSum { matched; _ }       -> matched


(*
   Whether the cases of a match use the variable, other than as the matched value.
   A case that binds a variable of the same name hides it: in match x { Some(x) => x, None => 0 } the
   cases do not use the outer x.
*)
let match_cases_use (variable : Identifier.t) (match_pattern : Statement.match_pattern) : bool =
  let uses (statement : Statement.t) (binders : Identifier.t list) : bool =
    Identifier.Set.mem (Statement.free_variables statement) variable
    && not (List.mem binders variable ~equal:Identifier.equal)
  in
  match match_pattern with
  | MatchList { when_cons = (id_head, id_tail, when_cons); when_nil; _ } -> uses when_nil [] || uses when_cons [ id_head; id_tail ]
  | MatchProduct { id_fst; id_snd; body; _ }                             -> uses body [ id_fst; id_snd ]
  | MatchTuple { binders; body; _ }                                      -> uses body (List.map ~f:fst binders)
  | MatchBool { when_true; when_false; _ }                               -> uses when_true [] || uses when_false []
  | MatchEnum { cases; _ }                                               -> List.exists (Identifier.Map.data cases) ~f:(fun clause -> uses clause [])
  | MatchVariant { cases; _ }                                            -> List.exists (Identifier.Map.data cases) ~f:(fun (binders, clause) -> uses clause binders)
  | MatchSum { when_left = (id_left, when_left); when_right = (id_right, when_right); _ } -> uses when_left [ id_left ] || uses when_right [ id_right ]


(*
   A width family (a union with one size parameter, such as union ast('n : Int)) is matched on with the
   width as _ in its union tag, so only the let's type determines the width: the let must stay.
*)
let is_width_family (typ : Type.t) : bool =
  match Type.strip_aliases typ with
  | Application (Variant _, [ NumericExpression _ ]) -> true
  | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _)
  | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ | Alias (_, _) -> false


(*
   The match that let binder : binding_statement_type = S in body becomes, matching on S, if the let can
   be left out. The body may be wrapped in Located. A match on unit is left alone: it is printed as its
   only case, without the matched value.
*)
let of_let
    ~(binder                 : Identifier.t)
    ~(binding_statement_type : Type.t      )
    ~(body_statement         : Statement.t ) : Statement.match_pattern option
  =
  let rec of_body (body_statement : Statement.t) : Statement.match_pattern option =
    match body_statement with
    | Located (_, inner)  -> of_body inner
    | Match match_pattern -> begin
        let is_unit_match =
          match match_pattern with
          | MatchEnum { matched_type; _ } -> Identifier.equal matched_type (Identifier.mk "unit")
          | MatchList _ | MatchProduct _ | MatchTuple _ | MatchBool _ | MatchVariant _ | MatchSum _ -> false
        in
        if
          Identifier.equal (matched_variable match_pattern) binder
          && not (match_cases_use binder match_pattern)
          && not is_unit_match
        then Some match_pattern
        else None
      end
    | Expression _ | Call (_, _) | Let _ | Seq (_, _) | ReadRegister _ | WriteRegister _ | AssignVariable _
    | DestructureRecord _ | Cast (_, _) | Fail (_, _) | Unconstrained _ | Specialize _ | Throw _ | Try _ -> None
  in
  if is_width_family binding_statement_type
  then None
  else of_body body_statement

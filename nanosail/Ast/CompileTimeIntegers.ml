(*
   The value of an integer expression or statement, if it is known at compile time. Some builtins are
   translated differently when an argument is known: in

     let n = 8 in sail_zeros(n)

   n is 8, so the call becomes a bitvector literal of 8 zeros.

   Known are integer literals, + - * and negation over known values, local variables bound to a known
   value, and top-level values (let width = 32). This module evaluates, and decides what each binder
   binds (of_let_binder, bind_unknown). calls_of_body walks a function body and gives the scope at each
   call; the printer still keeps its own scope while it prints (GenerationContext.with_compile_time_integers),
   following the same rules.
*)
open ExtBase


(*
   The local variables in scope, the innermost binding of each. A variable bound to None is local but
   unknown: it hides a top-level value of the same name. In

     let n = f() in sail_zeros(n)

   n is bound to None, even if the program also has let n = 32.
*)
type scope = Z.t option Identifier.Map.t

(* The program's top-level integer values: let width = 32 *)
type top_level = Z.t Identifier.Map.t


(* The top-level values whose value is an integer (see Program.unique_values) *)
let top_level_of_program (program : Program.t) : top_level =
  Identifier.Map.filter_map (Program.unique_values program) ~f:(fun (value : Value.t) ->
      match value with
      | Int value -> Some value
      | Unit
      | Bool _
      | String _
      | Bit _
      | Bitvector _
      | Prod _
      | Record _
      | Enum _
      | Union _
      | Sum _     -> None
    )


let rec of_expression
    ~(scope      : scope       )
    ~(top_level  : top_level   )
    (expression  : Expression.t) : Z.t option
  =
  let evaluate (expression : Expression.t) : Z.t option =
    of_expression ~scope ~top_level expression
  in
  let binary (operator : Z.t -> Z.t -> Z.t) (left : Expression.t) (right : Expression.t) : Z.t option =
    match evaluate left with
    | None      -> None
    | Some left -> Option.map (evaluate right) ~f:(fun right -> operator left right)
  in
  match expression with
  | Value (Int value)                    -> Some value
  | Value (Unit | Bool _ | String _ | Bit _ | Bitvector _ | Prod _ | Record _ | Enum _ | Union _ | Sum _) -> None
  | UnaryOperation (Neg, operand)        -> Option.map (evaluate operand) ~f:Z.neg
  | UnaryOperation (Not, _)              -> None
  | BinaryOperation (Plus , left, right) -> binary Z.add left right
  | BinaryOperation (Minus, left, right) -> binary Z.sub left right
  | BinaryOperation (Times, left, right) -> binary Z.mul left right
  | BinaryOperation ((And | Or | Pair | Cons | Append | EqualTo | NotEqualTo | StandardComparison _ | BitvectorComparison _), _, _) -> None
  | Variable (identifier, _typ)          -> begin
      match Identifier.Map.find scope identifier with
      (* locally bound: the local binding decides, even when it is unknown *)
      | Some value -> value
      (* not locally bound: fall back on the top-level values *)
      | None       -> Identifier.Map.find top_level identifier
    end
  | TopLevelValue (identifier, _typ)     -> Identifier.Map.find top_level identifier
  | List _
  | Record _
  | Enum _
  | Variant _
  | Injection _
  | Tuple _
  | Bitvector _                          -> None


(*
   The value of a statement, looking through what Sail's rewrites wrap around a value: locations, casts,
   make_the_value and size_itself_int (the identity as far as the value is concerned), and lets:

     let x = 4 in make_the_value(x + 4)     is 8
*)
let rec of_statement
    ~(scope     : scope      )
    ~(top_level : top_level  )
    (statement  : Statement.t) : Z.t option
  =
  match statement with
  | Located (_, inner)    -> of_statement ~scope ~top_level inner
  | Cast (inner, _typ)    -> of_statement ~scope ~top_level inner
  | Expression expression -> of_expression ~scope ~top_level expression
  | Call (function_identifier, arguments) -> begin
      let is_identity =
        Identifier.equal function_identifier (Identifier.mk "make_the_value")
        || Identifier.equal function_identifier (Identifier.mk "size_itself_int")
      in
      match arguments with
      | [ argument ] when is_identity -> of_expression ~scope ~top_level argument
      | []
      | [ _ ]
      | _ :: _ :: _                   -> None
    end
  (* the bound value is evaluated in the enclosing scope; the body sees the binder, even when it is unknown *)
  | Let { binder; binding_statement; body_statement; _ } -> begin
      let value = of_statement ~scope ~top_level binding_statement
      in
      of_statement ~scope:(Identifier.Map.set scope ~key:binder ~data:value) ~top_level body_statement
    end
  | Match _
  | Seq (_, _)
  | ReadRegister _
  | WriteRegister _
  | AssignVariable _
  | DestructureRecord _
  | Fail (_, _)
  | Unconstrained _
  | Specialize _
  | Throw _
  | Try _                 -> None


(*
   The value a let binds its binder to in its body: the value of the bound statement, evaluated in the
   enclosing scope, or None if the body assigns to the binder (a Sail var has no fixed value). In

     let x = 4 in { x = x + 1; sail_zeros(x) }

   x is bound to None.
*)
let of_let_binder
    ~(scope             : scope       )
    ~(top_level         : top_level   )
    ~(binder            : Identifier.t)
    ~(binding_statement : Statement.t )
    ~(body_statement    : Statement.t ) : Z.t option
  =
  if
    Identifier.Set.mem (Statement.assigned_variables body_statement) binder
  then
    None
  else
    of_statement ~scope ~top_level binding_statement


(*
   The scope with the binders bound to None: pattern variables, whose values are not known, hide any
   outer binding of the same name.
*)
let bind_unknown (scope : scope) (binders : Identifier.t list) : scope =
  List.fold binders ~init:scope ~f:(fun scope binder -> Identifier.Map.set scope ~key:binder ~data:None)


(*
   A call in a function body, with the local variables in scope where it is: in

     let n = 8 in match v { (a, b) => f(n, a) }

   f(n, a) has the scope n = 8, a and b unknown.
*)
type call = {
  scope      : scope            ;
  identifier : Identifier.t     ;
  arguments  : Expression.t list;
}


(*
   The calls in a function body, each with its scope, as NanosailToMicrosail.Statements sees them when
   it prints the body: a let binds its binder in its body (see of_let_binder), except a let that only
   names a match's scrutinee (see InlinedScrutinee), which disappears; pattern variables and the
   variables of a record destructuring are unknown (see bind_unknown). The body starts with no local
   variables in scope.
*)
let calls_of_body (body : Statement.t) ~(top_level : top_level) : call list =
  let rec of_statement' (scope : scope) (statement : Statement.t) : call list =
    match statement with
    | Call (identifier, arguments) -> [ { scope; identifier; arguments } ]
    | Let { binder; binding_statement_type; binding_statement; body_statement } -> begin
        let binding_calls = of_statement' scope binding_statement
        in
        match InlinedScrutinee.of_let ~binder ~binding_statement_type ~body_statement with
        | Some match_pattern -> binding_calls @ of_match scope match_pattern
        | None -> begin
            let value = of_let_binder ~scope ~top_level ~binder ~binding_statement ~body_statement
            in
            binding_calls @ of_statement' (Identifier.Map.set scope ~key:binder ~data:value) body_statement
          end
      end
    | Match match_pattern                                   -> of_match scope match_pattern
    | DestructureRecord { binders; destructured_record; body; _ } -> begin
        of_statement' scope destructured_record @ of_statement' (bind_unknown scope binders) body
      end
    | Seq (left, right)                                     -> of_statement' scope left @ of_statement' scope right
    | AssignVariable { assigned_value; _ }                  -> of_statement' scope assigned_value
    | Cast (inner, _typ)                                    -> of_statement' scope inner
    | Located (_, inner)                                    -> of_statement' scope inner
    | Specialize { body; _ }                                -> of_statement' scope body
    | Try { body; exception_binder; handler; _ }            -> of_statement' scope body @ of_statement' (bind_unknown scope [ exception_binder ]) handler
    | Expression _
    | ReadRegister _
    | WriteRegister _
    | Fail (_, _)
    | Unconstrained _
    | Throw _                                               -> []
  and of_match (scope : scope) (match_pattern : Statement.match_pattern) : call list =
    match match_pattern with
    | MatchList { when_cons = (id_head, id_tail, when_cons); when_nil; _ } -> begin
        of_statement' scope when_nil @ of_statement' (bind_unknown scope [ id_head; id_tail ]) when_cons
      end
    | MatchProduct { id_fst; id_snd; body; _ } -> of_statement' (bind_unknown scope [ id_fst; id_snd ]) body
    | MatchTuple { binders; body; _ }          -> of_statement' (bind_unknown scope (List.map binders ~f:fst)) body
    | MatchBool { when_true; when_false; _ }   -> of_statement' scope when_true @ of_statement' scope when_false
    | MatchEnum { cases; _ }                   -> List.concat_map (Identifier.Map.data cases) ~f:(of_statement' scope)
    | MatchVariant { cases; _ } -> begin
        List.concat_map (Identifier.Map.data cases) ~f:(fun (binders, body) -> of_statement' (bind_unknown scope binders) body)
      end
    | MatchSum { when_left = (left_binder, when_left); when_right = (right_binder, when_right); _ } -> begin
        of_statement' (bind_unknown scope [ left_binder ]) when_left @ of_statement' (bind_unknown scope [ right_binder ]) when_right
      end
  in
  of_statement' Identifier.Map.empty body

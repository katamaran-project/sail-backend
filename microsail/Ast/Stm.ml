(*
   muSail statements (Katamaran's Stm), as the translation decides them. Rocq.Statements
   prints them.

     let x = f(4) in x + 1     becomes   Let { binder = x; typ = int; bound = Call f(4); body = Expression (x + 1) }
                               printed   stm_let "x" ty.int (call f (exp_int 4%Z)) (stm_exp (...))

   A call to a builtin is an expression with muSail's operators (see Exp), or an assertion. A branch that
   Sail's flow typing specialises is made of decisions (DecideEquality, DecideFacts), lets and casts (see
   Exp.Cast). Types are muSail's (see Ty).
*)
open ExtBase

module Identifier = Nanosail.Ast.Identifier


(*
   The callee of a call to a function of the program: its name and the size variables that the call passes
   by name (see Translation.NamedSizeArguments):

     read                                  no named size arguments
     (read (kid__p := 16) (kid__n := 2))   two named size arguments
*)

(*
   One size variable passed by name, with its size decided as a size inside a type (see Ty.size), possibly
   divided: (kid__n := 2), or (kid__n := (w / 8)).
*)
type named_size_argument = {
  parameter  : Identifier.t;
  size       : Ty.size     ;
  divided_by : Z.t option  ;
}

let equal_named_size_argument (argument : named_size_argument) (argument' : named_size_argument) : bool =
  Identifier.equal argument.parameter argument'.parameter
  && Ty.equal_size argument.size argument'.size
  && Option.equal Z.equal argument.divided_by argument'.divided_by

let named_size_argument_to_string (argument : named_size_argument) : string =
  let size =
    match argument.divided_by with
    | None         -> Ty.size_to_string argument.size
    | Some divisor -> Printf.sprintf "(%s / %s)" (Ty.size_to_string argument.size) (Z.to_string divisor)
  in
  Printf.sprintf "(%s := %s)" (Identifier.to_string argument.parameter) size

type callee = {
  name                 : Identifier.t;
  named_size_arguments : named_size_argument list;
}

let equal_callee (callee : callee) (callee' : callee) : bool =
  Identifier.equal callee.name callee'.name && List.equal equal_named_size_argument callee.named_size_arguments callee'.named_size_arguments


(*
   A match matches on a statement, matched: a variable, stm_exp (exp_var "x"), or the statement that computes
   the matched value (see Translation.InlinedScrutinee).
*)
type t =
  | Expression    of Exp.t                                                                 (* stm_exp e *)
  | Call          of { callee : callee; arguments : Exp.t list }                           (* stm_call *)
  (* stm_foreign, of an extern that becomes a foreign function (see Nanosail.Ast.Extern) *)
  | ForeignCall   of { foreign_function : Identifier.t; arguments : Exp.t list }
  (*
     An operator builtin called with the wrong number of arguments (see Translation.BuiltinCalls.WrongArgumentCount):
     a call to the builtin, with an annotation that it expects the given number of arguments
  *)
  | CallWithWrongArgumentCount of { callee : callee; arguments : Exp.t list; expected : int }
  | Assert        of { condition : Exp.t; message : string }                               (* stm_assert *)
  | Let           of { binder : Identifier.t; typ : Ty.t; bound : t; body : t }      (* stm_let *)
  (*
     stm_seq; with discarded_type when nothing determines the type of the left statement's value, which is
     discarded (see Nanosail.Ast.TypeLevelParameters.result_only_parameters)
  *)
  | Sequence      of { left : t; right : t; discarded_type : Ty.t option }
  | ReadRegister  of Identifier.t                                                          (* stm_read_register *)
  | WriteRegister of { register_identifier : Identifier.t; written_value : Identifier.t }  (* stm_write_register *)
  | Assign        of { variable_identifier : Identifier.t; assigned_value : t }            (* stm_assign *)
  | MatchList     of { matched : t; when_nil : t; head : Identifier.t; tail : Identifier.t; when_cons : t }
  | MatchProduct  of { matched : t; first : Identifier.t; second : Identifier.t; body : t }
  | MatchTuple    of { matched : t; binders : Identifier.t list; body : t }
  | If            of { condition : t; when_true : t; when_false : t }
  | MatchEnum     of { matched : t; enum_identifier : Identifier.t; cases : (Identifier.t * t) list }
  (* stm_match_union_alt_list, with each constructor's binders *)
  | MatchUnion    of { matched : t; tag : Exp.tag; cases : (Identifier.t * Identifier.t list * t) list }
  | MatchSum      of { matched : t; left_binder : Identifier.t; when_left : t; right_binder : Identifier.t; when_right : t }
  (* stm_match_record, with the (field, binder) pairs *)
  | MatchRecord   of { record : t; tag : Exp.tag; bindings : (Identifier.t * Identifier.t) list; body : t }
  | Fail          of { typ : Ty.t; message : string }                               (* stm_fail *)
  | Unconstrained of Ty.t                                     (* stm_foreign (unconstrained σ) env.nil *)
  (*
     match PeanoNat.Nat.eq_dec kid__n 8 with left Heq_kid__n => <when_equal> | right _ => <otherwise> end:
     Rocq decides an equality that Sail's flow typing knows (see Translation.Specialization); when_equal may cast
     with the proof Heq_kid__n (see Exp.Cast)
  *)
  | DecideEquality of { variable : Identifier.t; value : Z.t; when_equal : t; otherwise : t }
  (* match sail_decide (c1 && c2)%Z with left Hfact => <when_true> | right _ => <otherwise> end, for the facts *)
  | DecideFacts    of { facts : Nanosail.Ast.Numeric.Constraint.t list; when_true : t; otherwise : t }
  | Located       of { location : Libsail.Parse_ast.l; statement : t }                   (* the Sail location of the statement *)
  (* a hole: a statement the translation cannot express, such as sail_zeros(n) with n not known *)
  | Hole          of { message : string }
  (* a statement the translation rejects: the translation fails with the message *)
  | Failure       of string


(* Locations are ignored: Located compares as the statement it wraps *)
let rec equal (statement : t) (statement' : t) : bool =
  let identifiers = List.equal Identifier.equal
  in
  match statement, statement' with
  | Located { statement; _ }, _ -> equal statement statement'
  | _, Located { statement = statement'; _ } -> equal statement statement'
  | Expression expression, Expression expression' -> Exp.equal expression expression'
  | Call { callee; arguments }, Call { callee = callee'; arguments = arguments' } -> begin
      equal_callee callee callee' && List.equal Exp.equal arguments arguments'
    end
  | ForeignCall { foreign_function; arguments }, ForeignCall { foreign_function = foreign_function'; arguments = arguments' } -> begin
      Identifier.equal foreign_function foreign_function' && List.equal Exp.equal arguments arguments'
    end
  | CallWithWrongArgumentCount { callee; arguments; expected }, CallWithWrongArgumentCount { callee = callee'; arguments = arguments'; expected = expected' } -> begin
      equal_callee callee callee' && List.equal Exp.equal arguments arguments' && Int.equal expected expected'
    end
  | Assert { condition; message }, Assert { condition = condition'; message = message' } -> Exp.equal condition condition' && String.equal message message'
  | Hole { message }, Hole { message = message' } -> String.equal message message'
  | Let { binder; typ; bound; body }, Let { binder = binder'; typ = typ'; bound = bound'; body = body' } -> begin
      Identifier.equal binder binder' && Ty.equal typ typ' && equal bound bound' && equal body body'
    end
  | Sequence { left; right; discarded_type }, Sequence { left = left'; right = right'; discarded_type = discarded_type' } -> begin
      equal left left' && equal right right' && Option.equal Ty.equal discarded_type discarded_type'
    end
  | ReadRegister register, ReadRegister register' -> Identifier.equal register register'
  | WriteRegister { register_identifier; written_value }, WriteRegister { register_identifier = register_identifier'; written_value = written_value' } -> begin
      Identifier.equal register_identifier register_identifier' && Identifier.equal written_value written_value'
    end
  | Assign { variable_identifier; assigned_value }, Assign { variable_identifier = variable_identifier'; assigned_value = assigned_value' } -> begin
      Identifier.equal variable_identifier variable_identifier' && equal assigned_value assigned_value'
    end
  | MatchList { matched; when_nil; head; tail; when_cons }, MatchList { matched = matched'; when_nil = when_nil'; head = head'; tail = tail'; when_cons = when_cons' } -> begin
      equal matched matched' && equal when_nil when_nil' && Identifier.equal head head' && Identifier.equal tail tail' && equal when_cons when_cons'
    end
  | MatchProduct { matched; first; second; body }, MatchProduct { matched = matched'; first = first'; second = second'; body = body' } -> begin
      equal matched matched' && Identifier.equal first first' && Identifier.equal second second' && equal body body'
    end
  | MatchTuple { matched; binders; body }, MatchTuple { matched = matched'; binders = binders'; body = body' } -> begin
      equal matched matched' && identifiers binders binders' && equal body body'
    end
  | If { condition; when_true; when_false }, If { condition = condition'; when_true = when_true'; when_false = when_false' } -> begin
      equal condition condition' && equal when_true when_true' && equal when_false when_false'
    end
  | MatchEnum { matched; enum_identifier; cases }, MatchEnum { matched = matched'; enum_identifier = enum_identifier'; cases = cases' } -> begin
      equal matched matched'
      && Identifier.equal enum_identifier enum_identifier'
      && List.equal (fun (constructor, clause) (constructor', clause') -> Identifier.equal constructor constructor' && equal clause clause') cases cases'
    end
  | MatchUnion { matched; tag; cases }, MatchUnion { matched = matched'; tag = tag'; cases = cases' } -> begin
      let equal_case (constructor, binders, clause) (constructor', binders', clause') =
        Identifier.equal constructor constructor' && identifiers binders binders' && equal clause clause'
      in
      equal matched matched' && Exp.equal_tag tag tag' && List.equal equal_case cases cases'
    end
  | MatchSum { matched; left_binder; when_left; right_binder; when_right },
    MatchSum { matched = matched'; left_binder = left_binder'; when_left = when_left'; right_binder = right_binder'; when_right = when_right' } -> begin
      equal matched matched'
      && Identifier.equal left_binder left_binder' && equal when_left when_left'
      && Identifier.equal right_binder right_binder' && equal when_right when_right'
    end
  | MatchRecord { record; tag; bindings; body }, MatchRecord { record = record'; tag = tag'; bindings = bindings'; body = body' } -> begin
      equal record record'
      && Exp.equal_tag tag tag'
      && List.equal (fun (field, binder) (field', binder') -> Identifier.equal field field' && Identifier.equal binder binder') bindings bindings'
      && equal body body'
    end
  | Fail { typ; message }, Fail { typ = typ'; message = message' } -> Ty.equal typ typ' && String.equal message message'
  | Unconstrained typ, Unconstrained typ' -> Ty.equal typ typ'
  | DecideEquality { variable; value; when_equal; otherwise },
    DecideEquality { variable = variable'; value = value'; when_equal = when_equal'; otherwise = otherwise' } -> begin
      Identifier.equal variable variable' && Z.equal value value' && equal when_equal when_equal' && equal otherwise otherwise'
    end
  | DecideFacts { facts; when_true; otherwise }, DecideFacts { facts = facts'; when_true = when_true'; otherwise = otherwise' } -> begin
      List.equal Nanosail.Ast.Numeric.Constraint.equal facts facts' && equal when_true when_true' && equal otherwise otherwise'
    end
  | Failure message, Failure message' -> String.equal message message'
  | Expression _, _    -> false
  | Call _, _          -> false
  | ForeignCall _, _   -> false
  | CallWithWrongArgumentCount _, _ -> false
  | Assert _, _        -> false
  | Hole _, _          -> false
  | Let _, _           -> false
  | Sequence _, _      -> false
  | ReadRegister _, _  -> false
  | WriteRegister _, _ -> false
  | Assign _, _        -> false
  | MatchList _, _     -> false
  | MatchProduct _, _  -> false
  | MatchTuple _, _    -> false
  | If _, _            -> false
  | MatchEnum _, _     -> false
  | MatchUnion _, _    -> false
  | MatchSum _, _      -> false
  | MatchRecord _, _   -> false
  | Fail _, _          -> false
  | Unconstrained _, _ -> false
  | DecideEquality _, _ -> false
  | DecideFacts _, _  -> false
  | Failure _, _       -> false


(* A readable form, for tests: let x = f(4) in (x + 1) *)
let rec to_string (statement : t) : string =
  let identifier = Identifier.to_string
  in
  let identifiers (identifiers : Identifier.t list) : string =
    String.concat ~sep:", " @@ List.map identifiers ~f:identifier
  in
  let arguments_to_string (arguments : Exp.t list) : string =
    String.concat ~sep:", " @@ List.map arguments ~f:Exp.to_string
  in
  let matched_to_string (matched : t) : string =
    Printf.sprintf "(%s)" (to_string matched)
  in
  match statement with
  | Expression expression -> Exp.to_string expression
  | Call { callee; arguments } -> begin
      let callee =
        match callee.named_size_arguments with
        | []     -> identifier callee.name
        | _ :: _ -> Printf.sprintf "%s {%s}" (identifier callee.name) (String.concat ~sep:", " @@ List.map callee.named_size_arguments ~f:named_size_argument_to_string)
      in
      Printf.sprintf "%s(%s)" callee (arguments_to_string arguments)
    end
  | ForeignCall { foreign_function; arguments } -> Printf.sprintf "foreign %s(%s)" (identifier foreign_function) (arguments_to_string arguments)
  | CallWithWrongArgumentCount { callee; arguments; expected } -> begin
      Printf.sprintf "%s(%s), which expects %d arguments" (identifier callee.name) (arguments_to_string arguments) expected
    end
  | Assert { condition; message } -> Printf.sprintf "assert(%s, %S)" (Exp.to_string condition) message
  | Hole { message } -> Printf.sprintf "Hole(%s)" message
  | Let { binder; typ; bound; body } -> Printf.sprintf "let %s : %s = %s in %s" (identifier binder) (Ty.to_string typ) (to_string bound) (to_string body)
  | Sequence { left; right; discarded_type = None } -> Printf.sprintf "%s; %s" (to_string left) (to_string right)
  | Sequence { left; right; discarded_type = Some typ } -> Printf.sprintf "(%s : %s); %s" (to_string left) (Ty.to_string typ) (to_string right)
  | ReadRegister register -> Printf.sprintf "read %s" (identifier register)
  | WriteRegister { register_identifier; written_value } -> Printf.sprintf "write %s := %s" (identifier register_identifier) (identifier written_value)
  | Assign { variable_identifier; assigned_value } -> Printf.sprintf "%s := %s" (identifier variable_identifier) (to_string assigned_value)
  | MatchList { matched; when_nil; head; tail; when_cons } -> begin
      Printf.sprintf "match %s { [] => %s, %s :: %s => %s }" (matched_to_string matched) (to_string when_nil) (identifier head) (identifier tail) (to_string when_cons)
    end
  | MatchProduct { matched; first; second; body } -> begin
      Printf.sprintf "match %s { (%s, %s) => %s }" (matched_to_string matched) (identifier first) (identifier second) (to_string body)
    end
  | MatchTuple { matched; binders; body } -> Printf.sprintf "match %s { (%s) => %s }" (matched_to_string matched) (identifiers binders) (to_string body)
  | If { condition; when_true; when_false } -> Printf.sprintf "if %s then %s else %s" (matched_to_string condition) (to_string when_true) (to_string when_false)
  | MatchEnum { matched; enum_identifier; cases } -> begin
      let case (constructor, clause) = Printf.sprintf "%s => %s" (identifier constructor) (to_string clause)
      in
      Printf.sprintf "match %s : %s { %s }" (matched_to_string matched) (identifier enum_identifier) (String.concat ~sep:", " @@ List.map cases ~f:case)
    end
  | MatchUnion { matched; tag; cases } -> begin
      let case (constructor, binders, clause) = Printf.sprintf "%s(%s) => %s" (identifier constructor) (identifiers binders) (to_string clause)
      in
      Printf.sprintf "match %s : %s[%s] { %s }"
        (matched_to_string matched) (identifier tag.type_identifier) (identifiers tag.parameters) (String.concat ~sep:", " @@ List.map cases ~f:case)
    end
  | MatchSum { matched; left_binder; when_left; right_binder; when_right } -> begin
      Printf.sprintf "match %s { inl %s => %s, inr %s => %s }"
        (matched_to_string matched) (identifier left_binder) (to_string when_left) (identifier right_binder) (to_string when_right)
    end
  | MatchRecord { record; tag; bindings; body } -> begin
      let binding (field, binder) = Printf.sprintf "%s = %s" (identifier field) (identifier binder)
      in
      Printf.sprintf "match %s : %s[%s] { {%s} => %s }"
        (to_string record) (identifier tag.type_identifier) (identifiers tag.parameters) (String.concat ~sep:", " @@ List.map bindings ~f:binding) (to_string body)
    end
  | Fail { typ; message } -> Printf.sprintf "fail %S : %s" message (Ty.to_string typ)
  | Unconstrained typ -> Printf.sprintf "unconstrained %s" (Ty.to_string typ)
  | DecideEquality { variable; value; when_equal; otherwise } -> begin
      Printf.sprintf "if %s == %s then %s else %s" (identifier variable) (Z.to_string value) (to_string when_equal) (to_string otherwise)
    end
  | DecideFacts { facts; when_true; otherwise } -> begin
      Printf.sprintf "if %s then %s else %s"
        (String.concat ~sep:" && " @@ List.map facts ~f:Nanosail.Ast.Numeric.Constraint.to_string)
        (to_string when_true)
        (to_string otherwise)
    end
  | Located { statement; _ } -> to_string statement
  | Failure message -> Printf.sprintf "Failure(%s)" message


(*
   The foreign functions the statement calls (stm_foreign), in the order of the calls, with repeats:
   in  let x = gcd_int(a, b) in gcd_int(x, c)  gcd_int twice.
*)
let rec foreign_functions (statement : t) : Identifier.t list =
  match statement with
  | ForeignCall { foreign_function; arguments = _ }                    -> [ foreign_function ]
  | Expression _
  | Call _
  | CallWithWrongArgumentCount _
  | Assert _
  | ReadRegister _
  | WriteRegister _
  | Fail _
  | Unconstrained _
  | Hole _
  | Failure _                                                          -> []
  | Let { binder = _; typ = _; bound; body }                           -> foreign_functions bound @ foreign_functions body
  | Sequence { left; right; discarded_type = _ }                       -> foreign_functions left @ foreign_functions right
  | Assign { variable_identifier = _; assigned_value }                 -> foreign_functions assigned_value
  | MatchList { matched; when_nil; head = _; tail = _; when_cons }     -> List.concat_map ~f:foreign_functions [ matched; when_nil; when_cons ]
  | MatchProduct { matched; first = _; second = _; body }              -> foreign_functions matched @ foreign_functions body
  | MatchTuple { matched; binders = _; body }                          -> foreign_functions matched @ foreign_functions body
  | If { condition; when_true; when_false }                            -> List.concat_map ~f:foreign_functions [ condition; when_true; when_false ]
  | MatchEnum { matched; enum_identifier = _; cases }                  -> foreign_functions matched @ List.concat_map cases ~f:(fun (_, body) -> foreign_functions body)
  | MatchUnion { matched; tag = _; cases }                             -> foreign_functions matched @ List.concat_map cases ~f:(fun (_, _, body) -> foreign_functions body)
  | MatchSum { matched; left_binder = _; when_left; right_binder = _; when_right } -> List.concat_map ~f:foreign_functions [ matched; when_left; when_right ]
  | MatchRecord { record; tag = _; bindings = _; body }                -> foreign_functions record @ foreign_functions body
  | DecideEquality { variable = _; value = _; when_equal; otherwise }  -> foreign_functions when_equal @ foreign_functions otherwise
  | DecideFacts { facts = _; when_true; otherwise }                    -> foreign_functions when_true @ foreign_functions otherwise
  | Located { location = _; statement }                                -> foreign_functions statement

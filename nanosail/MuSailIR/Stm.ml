(*
   muSail statements (Katamaran's Stm), as the translation decides them. NanosailToMicrosail.Statements
   prints them.

     let x = f(4) in x + 1     becomes   Let { binder = x; typ = int; bound = Call f(4); body = Expression (x + 1) }
                               printed   stm_let "x" ty.int (call f (exp_int 4%Z)) (stm_exp (...))

   A call is a call, a foreign call or a builtin; a builtin keeps what Ast.BuiltinCalls decided, and a
   Specialize what Ast.Specialization needs. Types are still nanosail's (Ast.Type.t).
*)
open ExtBase

module Identifier = Ast.Identifier


(*
   The callee of a call to a function of the program: its name and the size variables that the call passes
   by name (see Ast.NamedSizeArguments):

     read                                  no named size arguments
     (read (kid__p := 16) (kid__n := 2))   two named size arguments
*)
type callee = {
  name                 : Identifier.t;
  named_size_arguments : Ast.NamedSizeArguments.t list;
}

let equal_callee (callee : callee) (callee' : callee) : bool =
  Identifier.equal callee.name callee'.name && List.equal Ast.NamedSizeArguments.equal callee.named_size_arguments callee'.named_size_arguments


(* The value a match matches on *)
type scrutinee =
  | Variable  of Identifier.t   (* a variable: stm_exp (exp_var "x") *)
  | Statement of t              (* the statement that computes it (see Ast.InlinedScrutinee) *)

and t =
  | Expression    of Exp.t                                                                 (* stm_exp e *)
  | Call          of { callee : callee; arguments : Exp.t list }                           (* stm_call *)
  (* stm_foreign, of an extern that becomes a foreign function (see Ast.Extern) *)
  | ForeignCall   of { foreign_function : Identifier.t; arguments : Exp.t list }
  (*
     A call to a builtin, as Ast.BuiltinCalls decides it (never a ForeignCall or a Call: those are the nodes
     above), with the call's arguments
  *)
  | Builtin       of { function_identifier : Identifier.t; arguments : Exp.t list; call : Ast.BuiltinCalls.t }
  | Let           of { binder : Identifier.t; typ : Ast.Type.t; bound : t; body : t }      (* stm_let *)
  (*
     stm_seq; with discarded_type when nothing determines the type of the left statement's value, which is
     discarded (see Ast.TypeLevelParameters.result_only_parameters)
  *)
  | Sequence      of { left : t; right : t; discarded_type : Ast.Type.t option }
  | ReadRegister  of Identifier.t                                                          (* stm_read_register *)
  | WriteRegister of { register_identifier : Identifier.t; written_value : Identifier.t }  (* stm_write_register *)
  | Assign        of { variable_identifier : Identifier.t; assigned_value : t }            (* stm_assign *)
  | MatchList     of { scrutinee : scrutinee; when_nil : t; head : Identifier.t; tail : Identifier.t; when_cons : t }
  | MatchProduct  of { scrutinee : scrutinee; first : Identifier.t; second : Identifier.t; body : t }
  | MatchTuple    of { scrutinee : scrutinee; binders : Identifier.t list; body : t }
  | If            of { condition : scrutinee; when_true : t; when_false : t }
  | MatchEnum     of { scrutinee : scrutinee; enum_identifier : Identifier.t; cases : (Identifier.t * t) list }
  (* stm_match_union_alt_list, with each constructor's binders *)
  | MatchUnion    of { scrutinee : scrutinee; tag : Exp.tag; cases : (Identifier.t * Identifier.t list * t) list }
  | MatchSum      of { scrutinee : scrutinee; left_binder : Identifier.t; when_left : t; right_binder : Identifier.t; when_right : t }
  (* stm_match_record, with the (field, binder) pairs *)
  | MatchRecord   of { record : t; tag : Exp.tag; bindings : (Identifier.t * Identifier.t) list; body : t }
  | Fail          of { typ : Ast.Type.t; message : string }                               (* stm_fail *)
  | Unconstrained of Ast.Type.t                                     (* stm_foreign (unconstrained σ) env.nil *)
  (* a branch in which Sail's flow typing fixes size variables (see Ast.Statement.Specialize) *)
  | Specialize    of { equalities : (Identifier.t * Z.t) list; facts : Ast.Numeric.Constraint.t list; rebinds : (Identifier.t * Ast.Type.t) list; result_type : Ast.Type.t; body : t }
  | Located       of { location : Libsail.Parse_ast.l; statement : t }                   (* the Sail location of the statement *)
  (* a statement the translation rejects: the translation fails with the message *)
  | Failure       of string


let rec equal_scrutinee (scrutinee : scrutinee) (scrutinee' : scrutinee) : bool =
  match scrutinee, scrutinee' with
  | Variable identifier, Variable identifier' -> Identifier.equal identifier identifier'
  | Statement statement, Statement statement' -> equal statement statement'
  | Variable _, _                             -> false
  | Statement _, _                            -> false

(* Locations are ignored: Located compares as the statement it wraps *)
and equal (statement : t) (statement' : t) : bool =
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
  | Builtin { function_identifier; arguments; call }, Builtin { function_identifier = function_identifier'; arguments = arguments'; call = call' } -> begin
      Identifier.equal function_identifier function_identifier' && List.equal Exp.equal arguments arguments' && Ast.BuiltinCalls.equal call call'
    end
  | Let { binder; typ; bound; body }, Let { binder = binder'; typ = typ'; bound = bound'; body = body' } -> begin
      Identifier.equal binder binder' && Ast.Type.equal typ typ' && equal bound bound' && equal body body'
    end
  | Sequence { left; right; discarded_type }, Sequence { left = left'; right = right'; discarded_type = discarded_type' } -> begin
      equal left left' && equal right right' && Option.equal Ast.Type.equal discarded_type discarded_type'
    end
  | ReadRegister register, ReadRegister register' -> Identifier.equal register register'
  | WriteRegister { register_identifier; written_value }, WriteRegister { register_identifier = register_identifier'; written_value = written_value' } -> begin
      Identifier.equal register_identifier register_identifier' && Identifier.equal written_value written_value'
    end
  | Assign { variable_identifier; assigned_value }, Assign { variable_identifier = variable_identifier'; assigned_value = assigned_value' } -> begin
      Identifier.equal variable_identifier variable_identifier' && equal assigned_value assigned_value'
    end
  | MatchList { scrutinee; when_nil; head; tail; when_cons }, MatchList { scrutinee = scrutinee'; when_nil = when_nil'; head = head'; tail = tail'; when_cons = when_cons' } -> begin
      equal_scrutinee scrutinee scrutinee' && equal when_nil when_nil' && Identifier.equal head head' && Identifier.equal tail tail' && equal when_cons when_cons'
    end
  | MatchProduct { scrutinee; first; second; body }, MatchProduct { scrutinee = scrutinee'; first = first'; second = second'; body = body' } -> begin
      equal_scrutinee scrutinee scrutinee' && Identifier.equal first first' && Identifier.equal second second' && equal body body'
    end
  | MatchTuple { scrutinee; binders; body }, MatchTuple { scrutinee = scrutinee'; binders = binders'; body = body' } -> begin
      equal_scrutinee scrutinee scrutinee' && identifiers binders binders' && equal body body'
    end
  | If { condition; when_true; when_false }, If { condition = condition'; when_true = when_true'; when_false = when_false' } -> begin
      equal_scrutinee condition condition' && equal when_true when_true' && equal when_false when_false'
    end
  | MatchEnum { scrutinee; enum_identifier; cases }, MatchEnum { scrutinee = scrutinee'; enum_identifier = enum_identifier'; cases = cases' } -> begin
      equal_scrutinee scrutinee scrutinee'
      && Identifier.equal enum_identifier enum_identifier'
      && List.equal (fun (constructor, clause) (constructor', clause') -> Identifier.equal constructor constructor' && equal clause clause') cases cases'
    end
  | MatchUnion { scrutinee; tag; cases }, MatchUnion { scrutinee = scrutinee'; tag = tag'; cases = cases' } -> begin
      let equal_case (constructor, binders, clause) (constructor', binders', clause') =
        Identifier.equal constructor constructor' && identifiers binders binders' && equal clause clause'
      in
      equal_scrutinee scrutinee scrutinee' && Exp.equal_tag tag tag' && List.equal equal_case cases cases'
    end
  | MatchSum { scrutinee; left_binder; when_left; right_binder; when_right },
    MatchSum { scrutinee = scrutinee'; left_binder = left_binder'; when_left = when_left'; right_binder = right_binder'; when_right = when_right' } -> begin
      equal_scrutinee scrutinee scrutinee'
      && Identifier.equal left_binder left_binder' && equal when_left when_left'
      && Identifier.equal right_binder right_binder' && equal when_right when_right'
    end
  | MatchRecord { record; tag; bindings; body }, MatchRecord { record = record'; tag = tag'; bindings = bindings'; body = body' } -> begin
      equal record record'
      && Exp.equal_tag tag tag'
      && List.equal (fun (field, binder) (field', binder') -> Identifier.equal field field' && Identifier.equal binder binder') bindings bindings'
      && equal body body'
    end
  | Fail { typ; message }, Fail { typ = typ'; message = message' } -> Ast.Type.equal typ typ' && String.equal message message'
  | Unconstrained typ, Unconstrained typ' -> Ast.Type.equal typ typ'
  | Specialize { equalities; facts; rebinds; result_type; body },
    Specialize { equalities = equalities'; facts = facts'; rebinds = rebinds'; result_type = result_type'; body = body' } -> begin
      List.equal (fun (variable, value) (variable', value') -> Identifier.equal variable variable' && Z.equal value value') equalities equalities'
      && List.equal Ast.Numeric.Constraint.equal facts facts'
      && List.equal (fun (variable, typ) (variable', typ') -> Identifier.equal variable variable' && Ast.Type.equal typ typ') rebinds rebinds'
      && Ast.Type.equal result_type result_type'
      && equal body body'
    end
  | Failure message, Failure message' -> String.equal message message'
  | Expression _, _    -> false
  | Call _, _          -> false
  | ForeignCall _, _   -> false
  | Builtin _, _       -> false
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
  | Specialize _, _    -> false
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
  let scrutinee_to_string (scrutinee : scrutinee) : string =
    match scrutinee with
    | Variable variable   -> identifier variable
    | Statement statement -> Printf.sprintf "(%s)" (to_string statement)
  in
  match statement with
  | Expression expression -> Exp.to_string expression
  | Call { callee; arguments } -> begin
      let callee =
        match callee.named_size_arguments with
        | []     -> identifier callee.name
        | _ :: _ -> Printf.sprintf "%s {%s}" (identifier callee.name) (String.concat ~sep:", " @@ List.map callee.named_size_arguments ~f:Ast.NamedSizeArguments.to_string)
      in
      Printf.sprintf "%s(%s)" callee (arguments_to_string arguments)
    end
  | ForeignCall { foreign_function; arguments } -> Printf.sprintf "foreign %s(%s)" (identifier foreign_function) (arguments_to_string arguments)
  | Builtin { function_identifier; arguments; call } -> begin
      Printf.sprintf "builtin %s(%s) = %s" (identifier function_identifier) (arguments_to_string arguments) (Ast.BuiltinCalls.to_string call)
    end
  | Let { binder; typ; bound; body } -> Printf.sprintf "let %s : %s = %s in %s" (identifier binder) (Ast.Type.to_string typ) (to_string bound) (to_string body)
  | Sequence { left; right; discarded_type = None } -> Printf.sprintf "%s; %s" (to_string left) (to_string right)
  | Sequence { left; right; discarded_type = Some typ } -> Printf.sprintf "(%s : %s); %s" (to_string left) (Ast.Type.to_string typ) (to_string right)
  | ReadRegister register -> Printf.sprintf "read %s" (identifier register)
  | WriteRegister { register_identifier; written_value } -> Printf.sprintf "write %s := %s" (identifier register_identifier) (identifier written_value)
  | Assign { variable_identifier; assigned_value } -> Printf.sprintf "%s := %s" (identifier variable_identifier) (to_string assigned_value)
  | MatchList { scrutinee; when_nil; head; tail; when_cons } -> begin
      Printf.sprintf "match %s { [] => %s, %s :: %s => %s }" (scrutinee_to_string scrutinee) (to_string when_nil) (identifier head) (identifier tail) (to_string when_cons)
    end
  | MatchProduct { scrutinee; first; second; body } -> begin
      Printf.sprintf "match %s { (%s, %s) => %s }" (scrutinee_to_string scrutinee) (identifier first) (identifier second) (to_string body)
    end
  | MatchTuple { scrutinee; binders; body } -> Printf.sprintf "match %s { (%s) => %s }" (scrutinee_to_string scrutinee) (identifiers binders) (to_string body)
  | If { condition; when_true; when_false } -> Printf.sprintf "if %s then %s else %s" (scrutinee_to_string condition) (to_string when_true) (to_string when_false)
  | MatchEnum { scrutinee; enum_identifier; cases } -> begin
      let case (constructor, clause) = Printf.sprintf "%s => %s" (identifier constructor) (to_string clause)
      in
      Printf.sprintf "match %s : %s { %s }" (scrutinee_to_string scrutinee) (identifier enum_identifier) (String.concat ~sep:", " @@ List.map cases ~f:case)
    end
  | MatchUnion { scrutinee; tag; cases } -> begin
      let case (constructor, binders, clause) = Printf.sprintf "%s(%s) => %s" (identifier constructor) (identifiers binders) (to_string clause)
      in
      Printf.sprintf "match %s : %s[%s] { %s }"
        (scrutinee_to_string scrutinee) (identifier tag.type_identifier) (identifiers tag.parameters) (String.concat ~sep:", " @@ List.map cases ~f:case)
    end
  | MatchSum { scrutinee; left_binder; when_left; right_binder; when_right } -> begin
      Printf.sprintf "match %s { inl %s => %s, inr %s => %s }"
        (scrutinee_to_string scrutinee) (identifier left_binder) (to_string when_left) (identifier right_binder) (to_string when_right)
    end
  | MatchRecord { record; tag; bindings; body } -> begin
      let binding (field, binder) = Printf.sprintf "%s = %s" (identifier field) (identifier binder)
      in
      Printf.sprintf "match %s : %s[%s] { {%s} => %s }"
        (to_string record) (identifier tag.type_identifier) (identifiers tag.parameters) (String.concat ~sep:", " @@ List.map bindings ~f:binding) (to_string body)
    end
  | Fail { typ; message } -> Printf.sprintf "fail %S : %s" message (Ast.Type.to_string typ)
  | Unconstrained typ -> Printf.sprintf "unconstrained %s" (Ast.Type.to_string typ)
  | Specialize { body; _ } -> Printf.sprintf "specialize { %s }" (to_string body)
  | Located { statement; _ } -> to_string statement
  | Failure message -> Printf.sprintf "Failure(%s)" message

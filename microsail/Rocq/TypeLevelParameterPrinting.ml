(*
   Printing the type-level parameters of a function signature: the implicit arguments of its Fun or FunX
   constructor and of its definition, and the hypothesis its constraints become. Nanosail.Ast.TypeLevelParameters
   decides which they are; this module prints them:

     | store {kid__p : nat} {kid__n : nat}
         {H : IsTrue ((0 <? Z.of_nat kid__n) && (Z.of_nat kid__n <=? 8) && (Z.of_nat kid__p =? 8 * Z.of_nat kid__n))%Z} : Fun [...] ty.unit

   The hypothesis is a boolean over Z (Sail's integers), with Z.of_nat of each size variable.
   Rocq discharges it by type class search: Katamaran's IsTrue hint computes it at concrete widths,
   the hint sail_constraint (ProgramModule.FunDeclKit) proves it with lia from the hypotheses in scope.
*)
open ExtBase


(* The Rocq type of a parameter of the given kind *)
let pp_kind (kind : Nanosail.Ast.Kind.t) : PP.t =
  match kind with
  | Int  -> PP.string "nat"
  | Type -> PP.string "Ty"
  | Bool -> PP.string "bool"


(* {kid__n : nat} *)
let pp_binder ((identifier, kind) : Nanosail.Ast.Identifier.t * Nanosail.Ast.Kind.t) : PP.t =
  PP.(surround braces @@ separate_horizontally ~separator:space [ Identifier.pp identifier; colon; pp_kind kind ])


(* {kid__n : nat} {kid__m : nat}, the binders of a constructor *)
let pp_binders (parameters : (Nanosail.Ast.Identifier.t * Nanosail.Ast.Kind.t) list) : PP.t =
  PP.separate_horizontally ~separator:PP.space @@ List.map ~f:pp_binder parameters


(* The parameters as implicit parameters of Coq.pp_definition *)
let as_definition_parameters (parameters : (Nanosail.Ast.Identifier.t * Nanosail.Ast.Kind.t) list) : (PP.t * PP.t option) list =
  List.map parameters ~f:(fun (identifier, kind) -> (Identifier.pp identifier, Some (pp_kind kind)))


(* @name kid__n kid__m: the name applied to all its parameters explicitly, as a pattern or a term *)
let pp_explicit_application (name : PP.t) (parameters : (Nanosail.Ast.Identifier.t * Nanosail.Ast.Kind.t) list) : PP.t =
  match parameters with
  | []    -> name
  | _ :: _ -> PP.separate_horizontally ~separator:PP.space (PP.horizontal [ PP.string "@"; name ] :: List.map ~f:(Fn.compose Identifier.pp fst) parameters)

(* The name of the hypothesis in binders and patterns *)
let hypothesis_name : PP.t = PP.string "H"


(* A numeric expression over Z: Z.of_nat kid__n for a size variable or a constant (both are nat in Rocq) *)
let rec pp_z_expression (numeric_expression : Nanosail.Ast.Numeric.Expression.t) : PP.t =
  let binary (operator : string) (left : Nanosail.Ast.Numeric.Expression.t) (right : Nanosail.Ast.Numeric.Expression.t) : PP.t =
    PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ pp_z_expression left; PP.string operator; pp_z_expression right ]
  in
  match numeric_expression with
  | Constant value                         -> if Z.lt value Z.zero then PP.(surround parens) @@ PP.string (Z.to_string value) else PP.string (Z.to_string value)
  | BinaryOperation (Add, left, right)     -> binary "+" left right
  | BinaryOperation (Sub, left, right)     -> binary "-" left right
  | BinaryOperation (Mul, left, right)     -> binary "*" left right
  | BinaryOperation (Div, left, right)     -> binary "/" left right
  | BinaryOperation (Mod, left, right)     -> binary "mod" left right
  | Neg operand                            -> PP.(surround parens) @@ PP.horizontal [ PP.string "- "; pp_z_expression operand ]
  | PowerOf2 operand                       -> PP.(surround parens) @@ PP.horizontal [ PP.string "2 ^ "; pp_z_expression operand ]
  | Id identifier | Var identifier         -> PP.horizontal [ PP.string "Z.of_nat "; Identifier.pp identifier ]


(* A constraint as a boolean over Z (inside %Z); only called on constraints that Rocq can express (Nanosail.Ast.TypeLevelParameters.constraint_variables is Some) *)
let rec pp_constraint (numeric_constraint : Nanosail.Ast.Numeric.Constraint.t) : PP.t =
  let comparison (operator : string) (left : Nanosail.Ast.Numeric.Expression.t) (right : Nanosail.Ast.Numeric.Expression.t) : PP.t =
    PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ pp_z_expression left; PP.string operator; pp_z_expression right ]
  and connective (operator : string) (left : Nanosail.Ast.Numeric.Constraint.t) (right : Nanosail.Ast.Numeric.Constraint.t) : PP.t =
    PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ pp_constraint left; PP.string operator; pp_constraint right ]
  in
  match numeric_constraint with
  | True                                                       -> PP.string "true"
  | False                                                      -> PP.string "false"
  | Equal (NumericExpression left, NumericExpression right)    -> comparison "=?" left right
  | NotEqual (NumericExpression left, NumericExpression right) -> PP.(surround parens) @@ PP.horizontal [ PP.string "negb "; comparison "=?" left right ]
  | GreaterThanOrEqualTo (left, right)                         -> comparison "<=?" right left
  | GreaterThan (left, right)                                  -> comparison "<?" right left
  | LessThanOrEqualTo (left, right)                            -> comparison "<=?" left right
  | LessThan (left, right)                                     -> comparison "<?" left right
  | Set (identifier, [])                                       -> let _ = identifier in PP.string "false"
  | Set (identifier, values)                                   -> begin
      PP.(surround parens) @@ PP.separate_horizontally ~separator:(PP.string " || ") @@ List.map values ~f:(fun value ->
          comparison "=?" (Var identifier) (Constant value)
        )
    end
  | Or (left, right)                                           -> connective "||" left right
  | And (left, right)                                          -> connective "&&" left right
  | Equal ((Type _ | Bool _ | NumericExpression _), _)
  | NotEqual ((Type _ | Bool _ | NumericExpression _), _)
  | App (_, _)
  | Var _                                                      -> PP.string "true" (* excluded by Nanosail.Ast.TypeLevelParameters.constraint_variables *)


(* (c1 && c2 && ...)%Z; each conjunct is parenthesised *)
let pp_conjunction (constraints : Nanosail.Ast.Numeric.Constraint.t list) : PP.t =
  let conjunction =
    match constraints with
    | [ single ] -> pp_constraint single
    | _          -> PP.(surround parens) @@ PP.separate_horizontally ~separator:(PP.string " && ") @@ List.map ~f:pp_constraint constraints
  in
  PP.horizontal [ conjunction; PP.string "%Z" ]


(* IsTrue (c1 && c2 && ...)%Z *)
let pp_hypothesis_type (hypotheses : Nanosail.Ast.Numeric.Constraint.t list) : PP.t =
  PP.horizontal [ PP.string "IsTrue "; pp_conjunction hypotheses ]


(* {kid__n : nat} ... {H : IsTrue (...)%Z} *)
let pp_signature_binders (signature : Nanosail.Ast.TypeLevelParameters.signature) : PP.t =
  let hypothesis_binders =
    match signature.hypotheses with
    | []     -> []
    | _ :: _ -> [ PP.(surround braces @@ separate_horizontally ~separator:space [ hypothesis_name; colon; pp_hypothesis_type signature.hypotheses ]) ]
  in
  PP.separate_horizontally ~separator:PP.space (List.append (List.map ~f:pp_binder signature.parameters) hypothesis_binders)


(* The parameters and the hypothesis as implicit parameters of Coq.pp_definition *)
let signature_as_definition_parameters (signature : Nanosail.Ast.TypeLevelParameters.signature) : (PP.t * PP.t option) list =
  let hypothesis_parameters =
    match signature.hypotheses with
    | []     -> []
    | _ :: _ -> [ (hypothesis_name, Some (pp_hypothesis_type signature.hypotheses)) ]
  in
  List.append (as_definition_parameters signature.parameters) hypothesis_parameters


(* @name kid__n ... H *)
let pp_signature_explicit_application (name : PP.t) (signature : Nanosail.Ast.TypeLevelParameters.signature) : PP.t =
  let arguments =
    List.append
      (List.map ~f:(Fn.compose Identifier.pp fst) signature.parameters)
      (match signature.hypotheses with [] -> [] | _ :: _ -> [ hypothesis_name ])
  in
  match arguments with
  | []     -> name
  | _ :: _ -> PP.separate_horizontally ~separator:PP.space (PP.horizontal [ PP.string "@"; name ] :: arguments)



(*
   Type-level parameters of a function signature: which size variables (and type variables) a function's
   Fun or FunX constructor takes as implicit arguments, which of them Rocq can infer at a call, and which of
   its constraints become a hypothesis. This module decides; Microsail.Rocq.TypeLevelParameterPrinting prints.

   muSail types are first-order, but Rocq can index a family of functions by a value:
   Katamaran's own RiscvPmp declares read_ram (bytes : nat) : FunX [...] (ty_bytes bytes).
   A Sail function or extern that is polymorphic in the width of a bitvector, such as

     val sign_extend : forall 'n 'm, 'm >= 'n. (int('m), bits('n)) -> bits('m)

   becomes one Fun (or FunX) constructor with the width as an implicit argument:

     | sign_extend {kid__m : nat} {kid__n : nat} : Fun [ "m" ∷ ty.int; "v" ∷ ty.bvec (kid__n) ] (ty.bvec (kid__m))

   and its definition takes the same implicit arguments, so that one definition (and one contract)
   covers all widths. Rocq infers the arguments at each call from the types of the arguments and
   of the result. Type variables (kind Type) become implicit arguments of type Ty in the same way.

   Integer types do not mention their identifiers: muSail's ty.int has no index, so 'n in int('n)
   needs no parameter.
*)
open ExtBase


(* The identifiers a numeric expression mentions (Id and Var alike: both are printed as identifiers) *)
let rec numeric_identifiers (numeric_expression : Numeric.Expression.t) : Identifier.t list =
  match numeric_expression with
  | Constant _                       -> []
  | BinaryOperation (_, left, right) -> List.append (numeric_identifiers left) (numeric_identifiers right)
  | Neg operand                      -> numeric_identifiers operand
  | PowerOf2 operand                 -> numeric_identifiers operand
  | Id identifier                    -> [ identifier ]
  | Var identifier                   -> [ identifier ]


(*
   The type-level identifiers a type mentions once printed as a muSail type:
   the identifiers in bitvector widths (kind Int) and type variables (kind Type).
*)
let rec of_type (typ : Type.t) : (Identifier.t * Kind.t) list =
  match typ with
  | Unit                       -> []
  | Bool                       -> []
  | Int _                      -> []
  | String                     -> []
  | Bit                        -> []
  | Nat                        -> []
  | Range (_, _)               -> []
  | Enum _                     -> []
  | Record _                   -> []
  | Variant _                  -> []
  | Alias (_, _)               -> []
  | Bitvector width            -> List.map ~f:(fun id -> (id, Kind.Int)) @@ numeric_identifiers width
  | TypeVariable identifier    -> [ (identifier, Kind.Type) ]
  | List element_type          -> of_type element_type
  | Tuple element_types        -> List.concat_map ~f:of_type element_types
  | Sum (left, right)          -> List.append (of_type left) (of_type right)
  | Application (_, arguments) -> List.concat_map ~f:of_type_argument arguments
  | Vector (element_type, _)   -> of_type element_type
  | Implicit _                 -> []
  | Function _                 -> []

and of_type_argument (type_argument : TypeArgument.t) : (Identifier.t * Kind.t) list =
  match type_argument with
  | Type typ             -> of_type typ
  | NumericExpression e  -> List.map ~f:(fun id -> (id, Kind.Int)) @@ numeric_identifiers e
  | Bool _               -> []


(* The type-level parameters of a signature, without duplicates, in order of appearance *)
let of_types (types : Type.t list) : (Identifier.t * Kind.t) list =
  List.concat_map ~f:of_type types
  |> List.fold ~init:[] ~f:(fun seen (identifier, kind) ->
      if List.exists seen ~f:(fun (identifier', _) -> Identifier.equal identifier identifier')
      then seen
      else (identifier, kind) :: seen
    )
  |> List.rev


(*
   Sail's constraints on the size variables of a function become one implicit hypothesis
   (see case-studies/cheriot/docs/design.md):

     val store : forall 'n 'p, 0 < 'n <= 8 & 'p == 8 * 'n. (int('n), bits('p)) -> unit

     | store {kid__p : nat} {kid__n : nat}
         {H : IsTrue ((0 <? Z.of_nat kid__n) && (Z.of_nat kid__n <=? 8) && (Z.of_nat kid__p =? 8 * Z.of_nat kid__n))%Z} : Fun [...] ty.unit

   The constraint is a boolean over Z (Sail's integers), with Z.of_nat of each size variable.
   Rocq discharges it by type class search: Katamaran's IsTrue hint computes it at concrete widths,
   the hint sail_constraint (ProgramModule.FunDeclKit) proves it with lia from the hypotheses in scope.
*)
type signature =
  {
    parameters : (Identifier.t * Kind.t) list;   (* the implicit parameters, in order *)
    inferable  : Identifier.t list;              (* those that the types mention, which Rocq infers *)
    hypotheses : Numeric.Constraint.t list;      (* conjuncts, all over parameters *)

    (*
       Sail's constraints that bound the value of an argument, which the hypotheses leave out (see of_signature),
       with each such value written as a Var of the argument's name: of to_bits(l, n : int('x)) with 'x < 2 ^ 'l,
       n < 2 ^ 'l. The generated code shows them as a comment, as a contract would state them.
    *)
    argument_bounds : Numeric.Constraint.t list;
  }


(* The size variables (Var, not Id: an Id is a constant) of a numeric expression *)
let rec numeric_variables (numeric_expression : Numeric.Expression.t) : Identifier.t list =
  match numeric_expression with
  | Constant _                       -> []
  | BinaryOperation (_, left, right) -> List.append (numeric_variables left) (numeric_variables right)
  | Neg operand                      -> numeric_variables operand
  | PowerOf2 operand                 -> numeric_variables operand
  | Id _                             -> []
  | Var identifier                   -> [ identifier ]


(*
   The size variables of a constraint, if Rocq can express it as a boolean over Z
   (see Microsail.Rocq.TypeLevelParameterPrinting.pp_constraint); None otherwise
*)
let rec constraint_variables (numeric_constraint : Numeric.Constraint.t) : Identifier.t list option =
  match numeric_constraint with
  | True | False                                      -> Some []
  | Equal (NumericExpression left, NumericExpression right)
  | NotEqual (NumericExpression left, NumericExpression right)
  | GreaterThanOrEqualTo (left, right)
  | GreaterThan (left, right)
  | LessThanOrEqualTo (left, right)
  | LessThan (left, right)                            -> Some (List.append (numeric_variables left) (numeric_variables right))
  | Equal ((Type _ | Bool _ | NumericExpression _), _)
  | NotEqual ((Type _ | Bool _ | NumericExpression _), _) -> None
  | Set (identifier, _)                               -> Some [ identifier ]
  | Or (left, right) | And (left, right)              -> begin
      match constraint_variables left, constraint_variables right with
      | Some left, Some right -> Some (List.append left right)
      | None, _ | _, None     -> None
    end
  | App (_, _)                                        -> None
  | Var _                                             -> None


(*
   The constraints over the given size variables: those Rocq can express (see constraint_variables) whose size
   variables are all given, including those without size variables, such as 2 <= 4.
   With 'n and 'p given, of 0 < 'n <= 8 & 'p == 8 * 'n, 'm >= 'n and 2 <= 4, all but 'm >= 'n are kept.
   A loop helper keeps these of its enclosing function's constraints (see SailToNanosail.Translation).
*)
let constraints_within
    ~(is_variable : Identifier.t -> bool     )
    (constraints  : Numeric.Constraint.t list) : Numeric.Constraint.t list
  =
  List.filter constraints ~f:(fun numeric_constraint ->
      match constraint_variables numeric_constraint with
      | Some variables -> List.for_all variables ~f:is_variable
      | None           -> false
    )


(*
   The constraints that can be a hypothesis over the given size variables: those of constraints_within that
   have at least one size variable. A constraint without size variables, such as 2 <= 4, says nothing about them.
   With 'n and 'p given, of 0 < 'n <= 8 & 'p == 8 * 'n, 'm >= 'n and 2 <= 4, the first two are kept.
*)
let constraints_over
    ~(is_variable : Identifier.t -> bool     )
    (constraints  : Numeric.Constraint.t list) : Numeric.Constraint.t list
  =
  List.filter (constraints_within ~is_variable constraints) ~f:(fun numeric_constraint ->
      match constraint_variables numeric_constraint with
      | Some (_ :: _) -> true
      | Some [] | None -> false
    )


(*
   The size variables that integer types show: 'n of int('n), 'n and 'm of int('n + 'm).
   They are no parameters by themselves (ty.int has no index, see of_type), but a function's
   parameter of type int('n) shows its callers the size 'n.
*)
let integer_type_variables (types : Type.t list) : Identifier.t list =
  List.concat_map types ~f:(fun typ ->
      match Type.strip_aliases typ with
      | Int (Some size) -> numeric_variables size
      | Int None | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Variant _ | Record _
      | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> []
    )


(* The expression with each size variable that names maps to a name renamed *)
let rec rename_in_expression
    (names               : (Identifier.t * Identifier.t) list)
    (numeric_expression  : Numeric.Expression.t              ) : Numeric.Expression.t
  =
  let rename = rename_in_expression names
  in
  match numeric_expression with
  | Constant value                            -> Constant value
  | BinaryOperation (operator, left, right)   -> BinaryOperation (operator, rename left, rename right)
  | Neg operand                               -> Neg (rename operand)
  | PowerOf2 operand                          -> PowerOf2 (rename operand)
  | Id identifier                             -> Id identifier
  | Var identifier                            -> Var (Option.value ~default:identifier (List.Assoc.find names identifier ~equal:Identifier.equal))


(* The constraint with each size variable that names maps to a name renamed (see rename_in_expression) *)
let rec rename_in_constraint
    (names              : (Identifier.t * Identifier.t) list)
    (numeric_constraint : Numeric.Constraint.t              ) : Numeric.Constraint.t
  =
  let expression = rename_in_expression names
  and constraint' = rename_in_constraint names
  in
  let type_argument (type_argument : TypeArgument.t) : TypeArgument.t =
    match type_argument with
    | NumericExpression numeric_expression -> NumericExpression (expression numeric_expression)
    | Type typ                             -> Type typ
    | Bool boolean                         -> Bool boolean
  in
  match numeric_constraint with
  | Equal (left, right)                -> Equal (type_argument left, type_argument right)
  | NotEqual (left, right)             -> NotEqual (type_argument left, type_argument right)
  | GreaterThanOrEqualTo (left, right) -> GreaterThanOrEqualTo (expression left, expression right)
  | GreaterThan (left, right)          -> GreaterThan (expression left, expression right)
  | LessThanOrEqualTo (left, right)    -> LessThanOrEqualTo (expression left, expression right)
  | LessThan (left, right)             -> LessThan (expression left, expression right)
  | Set (identifier, values)           -> Set (Option.value ~default:identifier (List.Assoc.find names identifier ~equal:Identifier.equal), values)
  | Or (left, right)                   -> Or (constraint' left, constraint' right)
  | And (left, right)                  -> And (constraint' left, constraint' right)
  | App (identifier, arguments)        -> App (identifier, arguments)
  | Var identifier                     -> Var identifier
  | True                               -> True
  | False                              -> False


(*
   The signature of the types (a function's parameter and result types) under the constraints: the variables
   of the types (see of_types), then the value_parameters (size variables of int('n) parameters that are needed)
   that the types do not mention, then, until nothing changes, the size variables that an equality relates to
   a parameter. Its hypotheses are the constraints over these parameters (see constraints_over).
   Its argument bounds are the other constraints whose size variables are parameters or the values of arguments
   (argument_values maps such a size variable to the argument's name), with the arguments' names in place.
*)
let of_signature
    ~(argument_values  : (Identifier.t * Identifier.t) list      )
    ~(value_parameters : Identifier.t list                       )
    ~(types            : Type.t list                             )
    ~(constraints      : Numeric.Constraint.t list               ) : signature
  =
  let from_types = of_types types
  in
  (* size variables only an int('n) parameter mentions, but that the body needs (see of_function) *)
  let from_values =
    List.filter_map value_parameters ~f:(fun identifier ->
        if List.exists from_types ~f:(fun (identifier', _) -> Identifier.equal identifier identifier')
        then None
        else Some (identifier, Kind.Int))
    |> List.dedup_and_sort ~compare:(fun (x, _) (y, _) -> Identifier.compare x y)
  in
  (*
     The equalities, which determine a size variable from the others ('p == 8 * 'n).
     An inequality does not: the bound 'x < 2 ^ 'l of to_bits relates the value 'x of an argument to the width 'l,
     but a caller, such as one passing a register index known only at run time, has no number to pass for 'x.
  *)
  let equalities : Identifier.t list list =
    List.filter_map constraints ~f:(fun numeric_constraint ->
        match numeric_constraint with
        | Equal (NumericExpression _, NumericExpression _) -> constraint_variables numeric_constraint
        | Equal ((Type _ | Bool _), _) | Equal (NumericExpression _, (Type _ | Bool _))
        | NotEqual (_, _) | GreaterThanOrEqualTo (_, _) | GreaterThan (_, _) | LessThanOrEqualTo (_, _) | LessThan (_, _)
        | Set (_, _) | Or (_, _) | And (_, _) | App (_, _) | Var _ | True | False -> None
      )
  in
  let is_parameter (parameters : (Identifier.t * Kind.t) list) (identifier : Identifier.t) : bool =
    List.exists parameters ~f:(fun (identifier', _) -> Identifier.equal identifier identifier')
  in
  (* an equality that mentions a parameter makes its other size variables parameters too, until nothing changes *)
  let rec close (parameters : (Identifier.t * Kind.t) list) : (Identifier.t * Kind.t) list =
    let added =
      List.concat_map equalities ~f:(fun variables ->
          if List.exists variables ~f:(is_parameter parameters)
          then List.filter variables ~f:(fun identifier -> not (is_parameter parameters identifier))
          else []
        )
      |> List.dedup_and_sort ~compare:Identifier.compare
    in
    if List.is_empty added
    then parameters
    else close (List.append parameters (List.map added ~f:(fun identifier -> (identifier, Kind.Int))))
  in
  let parameters = close (List.append from_types from_values)
  in
  let hypotheses =
    constraints_over ~is_variable:(is_parameter parameters) constraints
  in
  (* the values of arguments that are no parameters: a parameter keeps its own name (kid__l) *)
  let argument_values =
    List.filter argument_values ~f:(fun (identifier, _) -> not (is_parameter parameters identifier))
  in
  let is_argument_value (identifier : Identifier.t) : bool =
    List.Assoc.mem argument_values identifier ~equal:Identifier.equal
  in
  let argument_bounds =
    List.filter constraints ~f:(fun numeric_constraint ->
        match constraint_variables numeric_constraint with
        | Some variables -> List.exists variables ~f:is_argument_value
                            && List.for_all variables ~f:(fun identifier -> is_parameter parameters identifier || is_argument_value identifier)
        | None           -> false
      )
    |> List.map ~f:(rename_in_constraint argument_values)
  in
  {
    parameters;
    inferable  = List.map ~f:fst from_types;
    hypotheses;
    argument_bounds;
  }


(*
   The signature of a function: the size variables of its parameter and result types, and
   those of its int('n) parameters that a type in its body mentions (bits(8 * 'n) for read(width)
   in read_is_val(width : int('n))), which callers pass by name; then those its constraints relate to them.
*)
let of_function (function_definition : Definition.Function.t) : signature =
  let parameter_types = List.map ~f:snd function_definition.function_type.parameters
  in
  let in_integer_parameters =
    integer_type_variables parameter_types
  in
  let in_body =
    List.concat_map (Statement.types function_definition.function_body) ~f:(fun typ -> List.map ~f:fst (of_type typ))
  in
  (* 'x of an argument n : int('x) is the value of n *)
  let argument_values : (Identifier.t * Identifier.t) list =
    List.filter_map function_definition.function_type.parameters ~f:(fun (name, typ) ->
        match Type.strip_aliases typ with
        | Int (Some (Var identifier)) -> Some (identifier, name)
        | Int (Some (Constant _ | BinaryOperation (_, _, _) | Neg _ | PowerOf2 _ | Id _))
        | Int None | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Variant _ | Record _
        | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> None
      )
  in
  of_signature
    ~argument_values
    ~value_parameters:(List.filter in_integer_parameters ~f:(fun identifier -> List.mem in_body identifier ~equal:Identifier.equal))
    ~types:(List.append parameter_types [ function_definition.function_type.return_type ])
    ~constraints:function_definition.type_constraints


(*
   The parameters of a function's signature (signature is of_function function_definition) that no
   parameter type mentions, so that Rocq cannot infer them from the arguments of a call. With

     val read : forall 'n 'p, 'n in {1, 2, 4} & 'p == 8 * 'n. int('n) -> option(bits('p))

   these are 'p, which only the result type mentions, and 'n, which only int('n) mentions:
   ty.int has no index (see of_type), and 'n is a parameter because the constraint relates it to 'p.
   A call passes them by name where it can (see NamedSizeArguments).
*)
let uninferable_parameters
    (function_definition : Definition.Function.t)
    (signature           : signature            ) : (Identifier.t * Kind.t) list
  =
  let in_parameter_types : (Identifier.t * Kind.t) list =
    of_types @@ List.map ~f:snd function_definition.function_type.parameters
  in
  List.filter signature.parameters ~f:(fun (identifier, _) ->
      not (List.exists in_parameter_types ~f:(fun (identifier', _) -> Identifier.equal identifier identifier'))
    )


(*
   The uninferable parameters (see uninferable_parameters) that the result type mentions: 'p for read above,
   and 'a for internal_error : forall ('a : Type). (string, int, string) -> 'a.
   Rocq can only infer them from the type the context of a call expects. A call whose value is discarded
   fixes no such type (NanosailToMicrosail.discards_ambiguous_type).
*)
let result_only_parameters
    (function_definition : Definition.Function.t)
    (signature           : signature            ) : (Identifier.t * Kind.t) list
  =
  List.filter (uninferable_parameters function_definition signature) ~f:(fun (identifier, _) ->
      List.mem signature.inferable identifier ~equal:Identifier.equal
    )


(*
   Of the equalities and facts of a branch that Sail's flow typing specialises (Statement.Specialize),
   the ones Rocq decides: the equalities on a parameter, and the facts over parameters (see constraints_over).
   The others are about size variables that appear in no muSail type. In f(n : int('n), v : bits('n)),
   the then-branch of if n == 8 & m > 2 has the equality 'n == 8, which is decided, and the fact 'm > 2,
   which is not: 'm is no parameter of f.
*)
let decided_in_rocq
    ~(is_parameter : Identifier.t -> bool          )
    (equalities    : (Identifier.t * Z.t) list     )
    (facts         : Numeric.Constraint.t list     ) : (Identifier.t * Z.t) list * Numeric.Constraint.t list
  =
  (
    List.filter equalities ~f:(fun (identifier, _) -> is_parameter identifier),
    constraints_over ~is_variable:is_parameter facts
  )


(*
   Whether the function's body decides a branch fact or equality in Rocq: a branch that Sail's flow typing
   specialises (Statement.Specialize) on a type-level parameter, such as 'n == 8 in the then-branch of
   if n == 8 for a function f(n : int('n)) with 'n a parameter. NanosailToMicrosail
   makes it a match on PeanoNat.Nat.eq_dec (an equality) or sail_decide (a fact).
*)
let decides_in_rocq
    ?(signature_of        : Definition.Function.t -> signature = of_function)
    (function_definition  : Definition.Function.t                          ) : bool
  =
  let parameters = List.map ~f:fst (signature_of function_definition).parameters
  in
  let is_parameter (identifier : Identifier.t) = List.mem parameters identifier ~equal:Identifier.equal
  in
  List.exists (Statement.specialisations function_definition.function_body) ~f:(fun (equalities, facts) ->
      let decided_equalities, decided_facts = decided_in_rocq ~is_parameter equalities facts
      in
      not (List.is_empty decided_equalities) || not (List.is_empty decided_facts)
    )


(*
   The names of the Rocq functions (the concrete instances, see Definition.Function.concrete_instances)
   whose body decides in Rocq (see decides_in_rocq), in order. vm_compute cannot reduce those decisions,
   so the proof of stm_bindfree unfolds these functions and case-splits the decisions first
   (see Microsail.Rocq.ProgramModule.fundef_bindfree). signature_of gives a function's signature
   (Signatures.find, to compute each once).
*)
let specialised_functions
    ?(signature_of         : Definition.Function.t -> signature = of_function)
    (function_definitions  : Definition.Function.t list                    ) : Identifier.t list
  =
  List.concat_map function_definitions ~f:Definition.Function.concrete_instances
  |> List.filter ~f:(decides_in_rocq ~signature_of)
  |> List.map ~f:(fun (function_definition : Definition.Function.t) -> function_definition.function_name)


(*
   Whether some function has a hypothesis (see of_signature) or a specialised branch (Statement.Specialize):
   then the program needs the support for them (Microsail.Rocq.ProgramModule.FunDeclKit.pp_hypothesis_support:
   the hint sail_constraint, sail_cast and sail_decide).
*)
let needs_hypothesis_support
    ?(signature_of         : Definition.Function.t -> signature = of_function)
    (function_definitions  : Definition.Function.t list                    ) : bool
  =
  List.exists function_definitions ~f:(fun (function_definition : Definition.Function.t) ->
      not (List.is_empty (signature_of function_definition).hypotheses)
      || Statement.contains_specialize function_definition.function_body
    )

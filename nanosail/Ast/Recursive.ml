(*
  Groups recursive modules
  Modules defined in here are aliased and should only be referred to by their alias.
*)

open ExtBase


module NumericExpression = struct
  type t =
    | Constant        of Z.t
    | BinaryOperation of binop * t * t
    | Neg             of t
    | PowerOf2        of t
    | Id              of Identifier.t
    | Var             of Identifier.t

  and binop =
    | Add
    | Sub
    | Mul
    | Div
    | Mod

  (*
     Returns identifiers id appearing as (Id id) inside the numeric expression.
     Identifiers are return in sorted order without duplicates.
  *)
  let identifiers (numeric_expression : t) : Identifier.t list =
    let rec aux (numeric_expression : t) : Identifier.t list =
      match numeric_expression with
      | Constant _                       -> []
      | BinaryOperation (_, left, right) -> List.append (aux left) (aux right)
      | Neg operand                      -> aux operand
      | PowerOf2 operand                 -> aux operand
      | Id id                            -> [id]
      | Var _                            -> [] (* todo check if this needs fixing *)
    in
    List.dedup_and_sort (aux numeric_expression) ~compare:Identifier.compare


  (*
     Replaces occurrences of Id id by the given numeric expression.
  *)
  let substitute_identifier (* todo remove this and replace it by substitute *)
      (identifier         : Identifier.t)
      (replace_by         : t           )
      (numeric_expression : t           ) : t
    =
    let rec aux (numeric_expression : t) : t
      =
      match numeric_expression with
      | Constant _                        -> numeric_expression
      | BinaryOperation (op, left, right) -> BinaryOperation (op, aux left, aux right)
      | Neg operand                       -> Neg (aux operand)
      | PowerOf2 operand                  -> PowerOf2 (aux operand)
      | Var _                             -> numeric_expression
      | Id id                             -> begin
          if
            Identifier.equal id identifier
          then
            replace_by
          else
            numeric_expression
        end
    in
    aux numeric_expression


  let substitute_multiple_identifiers (* todo remove this *)
      (substitutions      : (Identifier.t * t) list)
      (numeric_expression : t                      ) : t
    =
    List.fold_left
      substitutions
      ~init:numeric_expression
      ~f:(fun nexp (id, ne) -> substitute_identifier id ne nexp)


  (*
     Replaces each identifier (Var and Id alike) for which subst gives Some replacement.
     An identifier it gives None for is kept as it is: a size variable 'n (Var kid__n) stays a Var,
     a value identifier (Id) stays an Id.
  *)
  let substitute
      (subst              : Identifier.t -> t option)
      (numeric_expression : t                       ) : t
    =
    let rec aux (numeric_expression : t) : t
      =
      match numeric_expression with
      | Constant _                        -> numeric_expression
      | BinaryOperation (op, left, right) -> BinaryOperation (op, aux left, aux right)
      | Neg operand                       -> Neg (aux operand)
      | PowerOf2 operand                  -> PowerOf2 (aux operand)
      | Var id                            -> Option.value (subst id) ~default:numeric_expression
      | Id id                             -> Option.value (subst id) ~default:numeric_expression
    in
    aux numeric_expression


  (*
     Evaluates numeric expression to a Z.int, if possible (i.e., no unknowns appear in the numeric expression)
  *)
  let rec evaluate (numeric_expression : t) : Z.t option =
    let open Monads.OptionNotation
    in
    match numeric_expression with
     | Constant n -> Some n
     | Neg n      -> let=? n = evaluate n in Some (Z.neg n)
     | PowerOf2 n -> let=? n = evaluate n in Some (Z.shift_left Z.one (Z.to_int n))
     | Id _       -> None
     | Var _      -> None
     | BinaryOperation (operator, left_operand, right_operand) -> begin
         let=? left_operand  = evaluate left_operand
         and=? right_operand = evaluate right_operand
         in
         match operator with
         | Add -> Some (Z.add left_operand right_operand)
         | Sub -> Some (Z.sub left_operand right_operand)
         | Mul -> Some (Z.mul left_operand right_operand)
         | Div -> Some (Z.div left_operand right_operand)
         | Mod -> Some (Z.rem left_operand right_operand)
       end


  let rec simplify (numeric_expression : t) : t =
    match numeric_expression with
    | Constant _ -> numeric_expression
    | Id _       -> numeric_expression
    | Var _      -> numeric_expression
    | Neg n -> begin
        match simplify n with
        | Constant n -> Constant (Z.neg n)
        | simplified_expression -> Neg simplified_expression
      end
    | PowerOf2 n -> begin
        match simplify n with
        | Constant n -> Constant (Z.shift_left Z.one (Z.to_int n))
        | simplified_expression -> PowerOf2 simplified_expression
      end
    | BinaryOperation (operator, left_operand, right_operand) -> begin
        match simplify left_operand, simplify right_operand with
        | Constant left_value, Constant right_value -> begin
            let result =
              match operator with
              | Add -> Z.add left_value right_value
              | Sub -> Z.sub left_value right_value
              | Mul -> Z.mul left_value right_value
              | Div -> Z.div left_value right_value
              | Mod -> Z.rem left_value right_value
            in
            Constant result
          end
        (* (c * e) / c is e, for c <> 0 (Sail's 8 * 'n bytes as bits, divided back by 8) *)
        | BinaryOperation (Mul, Constant factor, operand), Constant divisor
          when (match operator with Div -> true | Add | Sub | Mul | Mod -> false)
            && Z.equal factor divisor && not (Z.equal divisor Z.zero) -> operand
        | BinaryOperation (Mul, operand, Constant factor), Constant divisor
          when (match operator with Div -> true | Add | Sub | Mul | Mod -> false)
            && Z.equal factor divisor && not (Z.equal divisor Z.zero) -> operand
        | simplified_left_operand, simplified_right_operand -> BinaryOperation (operator, simplified_left_operand, simplified_right_operand)
      end


  let rec to_string (numeric_expression : t) =
    let string_of_binop op e1 e2 =
      let op_string =
        match op with
        | Add -> "+"
        | Sub -> "-"
        | Mul -> "*"
        | Div -> "/"
        | Mod -> "%"
      in
      Printf.sprintf "(%s %s %s)" (to_string e1) op_string (to_string e2)
    in
    match numeric_expression with
    | Constant n                   -> Z.to_string n
    | BinaryOperation (op, e1, e2) -> string_of_binop op e1 e2
    | Neg e                        -> Printf.sprintf "-%s" (to_string e)
    | PowerOf2 e                   -> Printf.sprintf "2^(%s)" (to_string e)
    | Id id                        -> Identifier.to_string id
    | Var id                       -> Identifier.to_string id


  let rec equal
      (left  : t)
      (right : t) : bool
    =
    match left with
    | Constant value_1 -> begin
        match right with
        | Constant value_2 -> begin
            Z.equal
              value_1
              value_2
          end
        | _ -> false
      end

    | BinaryOperation (operator_1, x_1, y_1) -> begin
        match right with
        | BinaryOperation (operator_2, x_2, y_2) -> begin
            let equal_binary_operator
                (operator_1 : binop)
                (operator_2 : binop) : bool
              =
              match operator_1, operator_2 with
              | Add, Add -> true
              | Add, _   -> false
              | Sub, Sub -> true
              | Sub, _   -> false
              | Mul, Mul -> true
              | Mul, _   -> false
              | Div, Div -> true
              | Div, _   -> false
              | Mod, Mod -> true
              | Mod, _   -> false
            in
            equal_binary_operator
              operator_1
              operator_2
            &&
            equal
              x_1
              x_2
            &&
            equal
              y_1
              y_2
          end
        | _ -> false
      end

    | Neg operand_1 -> begin
        match right with
        | Neg operand_2 -> begin
            equal
              operand_1
              operand_2
          end
        | _ -> false
      end

    | PowerOf2 operand_1 -> begin
        match right with
        | PowerOf2 operand_2 -> begin
            equal
              operand_1
              operand_2
          end
        | _ -> false
      end

    | Id identifier_1 -> begin
        match right with
        | Id identifier_2 -> begin
            Identifier.equal
              identifier_1
              identifier_2
          end
        | _ -> false
      end

    | Var identifier_1 -> begin
        match right with
        | Var identifier_2 -> begin
            Identifier.equal
              identifier_1
              identifier_2
          end
        | _ -> false
      end


  (*
     A numeric expression without divisions, moduli or powers in normal form: the sum of its products of
     variables (Var or Id), each with its coefficient, and its constant. The products of two variables in
     the width of data[(8 * ('o + 1) * 's) - 1 .. 8 * 'o * 's], ((8 * ('o + 1) * 's) - 1) - (8 * 'o * 's) + 1,
     cancel, which leaves 8 * 's.

     The factors of a product are sorted by name ('m * 'n for 'n * 'm), so that equal products are written
     the same. The products keep the order in which they first appear, a product whose coefficients add up to
     0 disappears ('n * 'm - 'm * 'n is 0), and the constant comes last. None for an expression with a
     division, modulus or power: 'n / 2, 'n % 2, 2 ^ 'n.
  *)
  let normalise_polynomial_terms (expression : t) : ((t list * Z.t) list * Z.t) option =
    (* a product of variables, sorted by name *)
    let product (factors : t list) : t list =
      List.sort factors ~compare:(fun factor factor' -> String.compare (to_string factor) (to_string factor'))
    in
    let scale (factor : Z.t) ((terms, constant) : (t list * Z.t) list * Z.t) : (t list * Z.t) list * Z.t =
      (List.map terms ~f:(fun (factors, coefficient) -> (factors, Z.mul factor coefficient)), Z.mul factor constant)
    and add ((terms_1, constant_1) : (t list * Z.t) list * Z.t) ((terms_2, constant_2) : (t list * Z.t) list * Z.t) : (t list * Z.t) list * Z.t =
      (terms_1 @ terms_2, Z.add constant_1 constant_2)
    in
    (* (t1 + c1) * (t2 + c2) is t1 * c2 + t1 * t2 + c1 * t2 + c1 * c2 *)
    let multiply ((terms_1, constant_1) : (t list * Z.t) list * Z.t) ((terms_2, constant_2) : (t list * Z.t) list * Z.t) : (t list * Z.t) list * Z.t =
      let cross =
        List.concat_map terms_1 ~f:(fun (factors_1, coefficient_1) ->
            List.map terms_2 ~f:(fun (factors_2, coefficient_2) -> (product (factors_1 @ factors_2), Z.mul coefficient_1 coefficient_2)))
      in
      (* a product times a constant 0 is no product: it does not take a place in the order of first appearance *)
      let times (constant : Z.t) (terms : (t list * Z.t) list) : (t list * Z.t) list =
        if Z.equal constant Z.zero then [] else fst (scale constant (terms, Z.zero))
      in
      (times constant_2 terms_1 @ cross @ times constant_1 terms_2, Z.mul constant_1 constant_2)
    in
    let rec polynomial (expression : t) : ((t list * Z.t) list * Z.t) option =
      match expression with
      | Constant value -> Some ([], value)
      | Var _          -> Some ([ ([ expression ], Z.one) ], Z.zero)
      | Id _           -> Some ([ ([ expression ], Z.one) ], Z.zero)
      | Neg operand    -> Option.map (polynomial operand) ~f:(scale Z.minus_one)
      | PowerOf2 _     -> None
      | BinaryOperation (Add, left, right) -> Option.map2 (polynomial left) (polynomial right) ~f:add
      | BinaryOperation (Sub, left, right) -> Option.map2 (polynomial left) (polynomial right) ~f:(fun left right -> add left (scale Z.minus_one right))
      | BinaryOperation (Mul, left, right) -> Option.map2 (polynomial left) (polynomial right) ~f:multiply
      | BinaryOperation ((Div | Mod), _, _) -> None
    in
    let equal_product (factors : t list) (factors' : t list) : bool =
      List.equal equal factors factors'
    in
    match polynomial expression with
    | None                   -> None
    | Some (terms, constant) -> begin
        (* the coefficients of each product added up, in order of first appearance *)
        let collected : (t list * Z.t) list =
          List.fold terms ~init:[] ~f:(fun collected (factors, coefficient) ->
              match List.Assoc.find collected factors ~equal:equal_product with
              | Some _ -> List.map collected ~f:(fun (factors', sum) -> if equal_product factors factors' then (factors', Z.add sum coefficient) else (factors', sum))
              | None   -> collected @ [ (factors, coefficient) ]
            )
          |> List.filter ~f:(fun (_, coefficient) -> not (Z.equal coefficient Z.zero))
        in
        Some (collected, constant)
      end


  (* The normal form (see normalise_polynomial_terms) as an expression: c * ('n * 'm) + ... + constant *)
  let polynomial_of_terms ((terms, constant) : (t list * Z.t) list * Z.t) : t =
    let term ((factors, coefficient) : t list * Z.t) : t =
      let product =
        match factors with
        | first :: rest -> List.fold rest ~init:first ~f:(fun product factor -> BinaryOperation (Mul, product, factor))
        | []            -> Constant Z.one
      in
      if Z.equal coefficient Z.one then product else BinaryOperation (Mul, Constant coefficient, product)
    in
    match terms with
    | []            -> Constant constant
    | first :: rest -> begin
        let sum = List.fold rest ~init:(term first) ~f:(fun sum next -> BinaryOperation (Add, sum, term next))
        in
        if Z.equal constant Z.zero then sum
        else if Z.gt constant Z.zero then BinaryOperation (Add, sum, Constant constant)
        else BinaryOperation (Sub, sum, Constant (Z.neg constant))
      end


  let normalise_polynomial (expression : t) : t option =
    Option.map (normalise_polynomial_terms expression) ~f:polynomial_of_terms


  (*
     A linear numeric expression in normal form (see normalise_polynomial): the sum of its variables, each with
     its coefficient, and its constant. Sail's width of v[('n - 1) .. 0], ('n - 1) - (0 - 1), is 'n; 2 * 'n - 'n + 3
     is 'n + 3. None for an expression that is not linear: 'n * 'm, 'n / 2, 2 ^ 'n.
  *)
  let normalise_linear (expression : t) : t option =
    match normalise_polynomial_terms expression with
    | Some (terms, constant) when List.for_all terms ~f:(fun (factors, _) -> Int.equal (List.length factors) 1) -> Some (polynomial_of_terms (terms, constant))
    | Some _ | None -> None


  let rec to_fexpr (numeric_expression : t) : FExpr.t =
    let prefix head =
      String.append "NumExpr:" head
    in
    match numeric_expression with
    | Constant n -> FExpr.mk_int @@ Z.to_int n
    | BinaryOperation (operator, e1, e2) -> begin
        let positional =
          [
            (
              match operator with
              | Add -> FExpr.mk_string "Add"
              | Sub -> FExpr.mk_string "Sub"
              | Mul -> FExpr.mk_string "Mul"
              | Div -> FExpr.mk_string "Div"
              | Mod -> FExpr.mk_string "Mod"
            );
            to_fexpr e1;
            to_fexpr e2;
          ]
        in
        FExpr.mk_application ~positional @@ prefix "BinOp"
      end
    | Neg e          -> FExpr.mk_application ~positional:[to_fexpr e]                     @@ prefix "Neg"
    | PowerOf2 e     -> FExpr.mk_application ~positional:[to_fexpr e]                     @@ prefix "PowerOf2"
    | Id identifier  -> FExpr.mk_application ~positional:[Identifier.to_fexpr identifier] @@ prefix "Id"
    | Var identifier -> FExpr.mk_application ~positional:[Identifier.to_fexpr identifier] @@ prefix "Var"
end


(*
  Type, TypeArgument and NumericConstraint

  Put in same file because they are mutually recursive
*)

module rec Type : sig
  type t =
    | Int          of NumericExpression.t option
    | Bool
    | String
    | Bit
    | List         of t
    | Unit
    | Enum         of Identifier.t
    | Bitvector    of NumericExpression.t
    | Tuple        of t list
    | Sum          of t * t          (* muSail's ty.sum; see the translate-union-as-sum setting *)
    | Variant      of Identifier.t
    | Record       of Identifier.t
    | Application  of t * TypeArgument.t list
    | Alias        of Identifier.t * t
    | Range        of NumericExpression.t * NumericExpression.t
    | Function     of { parameter_types : t list; result_type : t }
    | TypeVariable of Identifier.t
    | Nat
    | Vector       of t * NumericExpression.t
    | Implicit     of Identifier.t (* should never be used *)

  val to_string : t -> string
  val to_fexpr  : t -> FExpr.t
  val equal     : t -> t -> bool

  val substitute_numeric_expression_identifier : (Identifier.t -> NumericExpression.t option) -> t -> t
  val substitute_type_variable                 : (Identifier.t -> t option) -> t -> t
  val simplify                                 : t -> t
  val strip_aliases                            : t -> t
  val strip_family                             : t -> t
end = struct
  type t =
    | Int          of NumericExpression.t option
    | Bool
    | String
    | Bit
    | List         of t
    | Unit
    | Enum         of Identifier.t
    | Bitvector    of NumericExpression.t
    | Tuple        of t list
    | Sum          of t * t          (* muSail's ty.sum; see the translate-union-as-sum setting *)
    | Variant      of Identifier.t
    | Record       of Identifier.t
    | Application  of t * TypeArgument.t list
    | Alias        of Identifier.t * t
    | Range        of NumericExpression.t * NumericExpression.t
    | Function     of { parameter_types : t list; result_type : t }
    | TypeVariable of Identifier.t
    | Nat
    | Vector       of t * NumericExpression.t
    | Implicit     of Identifier.t


  let substitute_numeric_expression_identifier
      (substitution : Identifier.t -> NumericExpression.t option)
      (typ          : t                                         ) : t
    =
    let rec subst (typ : t) : t =
      match (typ : t) with
      | Bool                                      -> typ
      | String                                    -> typ
      | Bit                                       -> typ
      | Unit                                      -> typ
      | Enum _                                    -> typ
      | Variant _                                 -> typ
      | Record _                                  -> typ
      | TypeVariable _                            -> typ
      | Nat                                       -> typ
      | Implicit _                                -> typ (* todo it would make sense to remove implicits after substitution *)
      | Int numeric_expression                    -> Int (Option.map numeric_expression ~f:(NumericExpression.substitute substitution))
      | List element_type                         -> List (subst element_type)
      | Bitvector numeric_expression              -> Bitvector (NumericExpression.substitute substitution numeric_expression)
      | Tuple element_types                       -> Tuple (List.map ~f:subst element_types)
      | Sum (left_type, right_type)               -> Sum (subst left_type, subst right_type)
      | Application (receiver, type_arguments)    -> Application (subst receiver, List.map type_arguments ~f:(TypeArgument.substitute_numeric_expression_identifier substitution))
      | Alias (identifier, t)                     -> Alias (identifier, subst t)
      | Range (lower, upper)                      -> Range (NumericExpression.substitute substitution lower, NumericExpression.substitute substitution upper)
      | Function { parameter_types; result_type } -> Function { parameter_types = List.map parameter_types ~f:subst; result_type = subst result_type }
      | Vector (element_type, numeric_expression) -> Vector (subst element_type, NumericExpression.substitute substitution numeric_expression)
    in
    subst typ


  (*
     Replaces type variables by types.
     The substitution returns None for type variables that should be left alone.
  *)
  let substitute_type_variable
      (substitution : Identifier.t -> t option)
      (typ          : t                       ) : t
    =
    let rec subst (typ : t) : t =
      match (typ : t) with
      | Bool                                      -> typ
      | String                                    -> typ
      | Bit                                       -> typ
      | Unit                                      -> typ
      | Enum _                                    -> typ
      | Variant _                                 -> typ
      | Record _                                  -> typ
      | Nat                                       -> typ
      | Implicit _                                -> typ
      | Int _                                     -> typ
      | Bitvector _                               -> typ
      | Range (_, _)                              -> typ
      | TypeVariable identifier                   -> Option.value (substitution identifier) ~default:typ
      | List element_type                         -> List (subst element_type)
      | Tuple element_types                       -> Tuple (List.map ~f:subst element_types)
      | Sum (left_type, right_type)               -> Sum (subst left_type, subst right_type)
      | Application (receiver, type_arguments)    -> Application (subst receiver, List.map type_arguments ~f:subst_type_argument)
      | Alias (identifier, t)                     -> Alias (identifier, subst t)
      | Function { parameter_types; result_type } -> Function { parameter_types = List.map parameter_types ~f:subst; result_type = subst result_type }
      | Vector (element_type, numeric_expression) -> Vector (subst element_type, numeric_expression)

    and subst_type_argument (type_argument : TypeArgument.t) : TypeArgument.t =
      match type_argument with
      | Type t              -> Type (subst t)
      | NumericExpression _ -> type_argument
      | Bool _              -> type_argument
    in
    subst typ


  let rec simplify (typ : t) : t =
    match (typ : t) with
    | Int numeric_expression                    -> Int (Option.map ~f:NumericExpression.simplify numeric_expression)
    | Bool                                      -> typ
    | String                                    -> typ
    | Bit                                       -> typ
    | List element_type                         -> List (simplify element_type)
    | Unit                                      -> typ
    | Enum _                                    -> typ
    | Bitvector numeric_expression              -> Bitvector (NumericExpression.simplify numeric_expression)
    | Tuple element_types                       -> Tuple (List.map ~f:simplify element_types)
    | Sum (left_type, right_type)               -> Sum (simplify left_type, simplify right_type)
    | Variant _                                 -> typ
    | Record _                                  -> typ
    | Application (receiver, type_arguments)    -> Application (simplify receiver, List.map ~f:TypeArgument.evaluate_numeric_expressions type_arguments)
    | Alias (identifier, typ)                   -> Alias (identifier, simplify typ)
    | Range (lower, upper)                      -> Range (NumericExpression.simplify lower, NumericExpression.simplify upper)
    | Function { parameter_types; result_type } -> Function { parameter_types = List.map ~f:simplify parameter_types;
                                                              result_type = simplify result_type }
    | TypeVariable _                            -> typ
    | Nat                                       -> typ
    | Vector (typ, numeric_expression)          -> Vector (simplify typ, NumericExpression.simplify numeric_expression)
    | Implicit _                                -> typ


  (*
     Removes the aliases around a type, e.g., Alias (xlenbits, Bitvector 32) becomes Bitvector 32.
     Only the outermost aliases are removed; aliases inside the type are kept.
  *)
  (*
     A width family at a width (Application (Variant U_bits, [width]), see SailToNanosail.UnionInstances)
     as the union, for what does not depend on the width (its constructors, matches on it); aliases are stripped too.
  *)
  let rec strip_family (typ : t) : t =
    match typ with
    | Application (Variant identifier, [ NumericExpression _ ]) -> Variant identifier
    | Alias (_identifier, aliased_type)                        -> strip_family aliased_type
    | Application (_, _) | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _)
    | Variant _ | Record _ | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> typ

  and strip_aliases (typ : t) : t =
    match typ with
    | Alias (_identifier, aliased_type) -> strip_aliases aliased_type
    | Int _                             -> typ
    | Bool                              -> typ
    | String                            -> typ
    | Bit                               -> typ
    | List _                            -> typ
    | Unit                              -> typ
    | Enum _                            -> typ
    | Bitvector _                       -> typ
    | Tuple _                           -> typ
    | Sum (_, _)                        -> typ
    | Variant _                         -> typ
    | Record _                          -> typ
    | Application (_, _)                -> typ
    | Range (_, _)                      -> typ
    | Function _                        -> typ
    | TypeVariable _                    -> typ
    | Nat                               -> typ
    | Vector (_, _)                     -> typ
    | Implicit _                        -> typ


  let rec to_string (t : t) : string =
    let format fmt =
      Printf.ksprintf (fun s -> "Type." ^ s) fmt
    in
    match t with
    | Int None             -> format "Int"
    | Int (Some numexp)    -> format "Int(%s)" (NumericExpression.to_string numexp)
    | Bool                 -> format "Bool"
    | String               -> format "String"
    | List _               -> format "List"
    | Bit                  -> format "Bit"
    | Nat                  -> format "Nat"
    | Unit                 -> format "Unit"
    | Bitvector numexp     -> format "Bitvector(%s)" (NumericExpression.to_string numexp)
    | Vector (typ, numexp) -> format "Vector(%s, %s)" (to_string typ) (NumericExpression.to_string numexp)
    | Enum id              -> format "Enum(%s)" (Identifier.to_string id)
    | Record id            -> format "Record(%s)" (Identifier.to_string id)
    | Variant id           -> format "Variant(%s)" (Identifier.to_string id)
    | Alias (id, _)        -> format "Alias(%s)" (Identifier.to_string id)
    | TypeVariable id      -> format "TypeVariable(%s)" (Identifier.to_string id)
    | Range (lower, upper) -> format "Range(%s, %s)" (NumericExpression.to_string lower) (NumericExpression.to_string upper)
    | Implicit id          -> format "Implicit(%s)" (Identifier.to_string id)
    | Application (constructor, targs) -> begin
        let constructor' = to_string constructor
        and targs' = List.map ~f:TypeArgument.to_string targs
        in
        Printf.sprintf "%s(%s)" constructor' (String.concat ~sep:"," targs')
      end
    | Tuple ts -> begin
        let ts' = List.map ~f:to_string ts
        in
        Printf.sprintf "(%s)" (String.concat ~sep:"," ts')
      end
    | Sum (left_type, right_type) -> format "Sum(%s, %s)" (to_string left_type) (to_string right_type)
    | Function { parameter_types; result_type } -> begin
        let parameter_type_string =
          String.concat ~sep:" * " @@ List.map ~f:to_string parameter_types
        and result_type_string =
          to_string result_type
        in
        Printf.sprintf "(%s) -> %s" parameter_type_string result_type_string
      end


  let rec to_fexpr (t : t) : FExpr.t =
    let prefix s =
      String.append "Type:" s
    in
    match t with
    | Int None              -> FExpr.mk_symbol @@ prefix "Int"
    | Int Some (numexpr)    -> FExpr.mk_application ~positional:[NumericExpression.to_fexpr numexpr]               @@ prefix "Int"
    | Bool                  -> FExpr.mk_symbol @@ prefix "Bool"
    | String                -> FExpr.mk_symbol @@ prefix "String"
    | Bit                   -> FExpr.mk_symbol @@ prefix "Bit"
    | Unit                  -> FExpr.mk_symbol @@ prefix "Unit"
    | Nat                   -> FExpr.mk_symbol @@ prefix "Nat"
    | List t                -> FExpr.mk_application ~positional:[to_fexpr t]                                       @@ prefix "List"
    | Enum id               -> FExpr.mk_application ~positional:[Identifier.to_fexpr id]                           @@ prefix "Enum"
    | Bitvector numexpr     -> FExpr.mk_application ~positional:[NumericExpression.to_fexpr numexpr]               @@ prefix "Bitvector"
    | Vector (typ, numexpr) -> FExpr.mk_application ~positional:[to_fexpr typ; NumericExpression.to_fexpr numexpr] @@ prefix "Vector"
    | Tuple ts              -> FExpr.mk_application ~positional:(List.map ~f:to_fexpr ts)                          @@ prefix "Tuple"
    | Sum (left, right)     -> FExpr.mk_application ~positional:[to_fexpr left; to_fexpr right]                    @@ prefix "Sum"
    | Variant id            -> FExpr.mk_application ~positional:[Identifier.to_fexpr id]                           @@ prefix "Variant"
    | Record id             -> FExpr.mk_application ~positional:[Identifier.to_fexpr id]                           @@ prefix "Record"
    | TypeVariable id       -> FExpr.mk_application ~positional:[Identifier.to_fexpr id]                           @@ prefix "TypeVariable"
    | Implicit id           -> FExpr.mk_application ~positional:[Identifier.to_fexpr id]                           @@ prefix "Implicit"
    | Application (t, args) -> begin
        let positional =
          [
            to_fexpr t;
            FExpr.mk_list @@ List.map ~f:TypeArgument.to_fexpr args
          ]
        in
        FExpr.mk_application ~positional @@ prefix "Application"
      end
    | Alias (_, _)       -> FExpr.mk_application ~positional:[FExpr.mk_string "TODO"]             @@ prefix "Alias"
    | Range (a, b)       -> begin
        let positional =
          [
            NumericExpression.to_fexpr a;
            NumericExpression.to_fexpr b;
          ]
        in
        FExpr.mk_application ~positional @@ prefix "Range"
      end
    | Function { parameter_types; result_type } -> begin
        let keyword =
          [
            (
              "parameter_types",
              FExpr.mk_list @@ List.map ~f:to_fexpr parameter_types
            );
            (
              "result_type",
              to_fexpr result_type
            )
          ]
        in
        FExpr.mk_application ~keyword @@ prefix "Function"
      end


  let rec equal (t1 : t) (t2 : t) : bool =
    match t1 with
    | Int numeric_expression_1 -> begin
        match t2 with
        | Int numeric_expression_2 -> begin
            Option.equal NumericExpression.equal
              numeric_expression_1
              numeric_expression_2
          end
        | _ -> false
      end

    | Bool -> begin
        match t2 with
        | Bool -> true
        | _    -> false
      end

    | String -> begin
        match t2 with
        | String -> true
        | _      -> false
      end

    | Bit -> begin
        match t2 with
        | Bit -> true
        | _   -> false
      end

    | List x -> begin
        match t2 with
        | List x' -> equal x x'
        | _       -> false
      end

    | Unit -> begin
        match t2 with
        | Unit -> true
        | _    -> false
      end

    | Enum x -> begin
        match t2 with
        | Enum x' -> Identifier.equal x x'
        | _       -> false
      end

    | Bitvector x -> begin
        match t2 with
        | Bitvector x' -> NumericExpression.equal x x'
        | _            -> false
      end

    | Tuple xs -> begin
        match t2 with
        | Tuple xs' -> List.equal equal xs xs'
        | _         -> false
      end

    | Sum (left_1, right_1) -> begin
        match t2 with
        | Sum (left_2, right_2) -> equal left_1 left_2 && equal right_1 right_2
        | _                     -> false
      end

    | Variant x -> begin
        match t2 with
        | Variant x' -> Identifier.equal x x'
        | _          -> false
      end

    | Record x -> begin
        match t2 with
        | Record x' -> Identifier.equal x x'
        | _         -> false
      end

    | Application (x, ys) -> begin
        match t2 with
        | Application (x', ys') -> equal x x' && List.equal TypeArgument.equal ys ys'
        | _                     -> false
      end

    | Alias (x, y) -> begin
        match t2 with
        | Alias (x', y') -> Identifier.equal x x' && equal y y'
        | _              -> false
      end

    | Range (x, y) -> begin
        match t2 with
        | Range (x', y') -> NumericExpression.equal x x' && NumericExpression.equal y y'
        | _              -> false
      end

    | Function { parameter_types = parameter_types_1; result_type = result_type_1 } -> begin
        match t2 with
        | Function { parameter_types = parameter_types_2; result_type = result_type_2 } -> begin
            List.equal equal
              parameter_types_1
              parameter_types_2
            &&
            equal
              result_type_1
              result_type_2
          end
        | _ -> false
      end

    | TypeVariable identifier_1 -> begin
        match t2 with
        | TypeVariable identifier_2 -> begin
            Identifier.equal
              identifier_1
              identifier_2
          end
        | _ -> false
      end

    | Nat -> begin
        match t2 with
        | Nat -> true
        | _   -> false
      end

    | Vector (type_1, numeric_expression_1) -> begin
        match t2 with
        | Vector (type_2, numeric_expression_2) -> begin
            equal
              type_1
              type_2
            &&
            NumericExpression.equal
              numeric_expression_1
              numeric_expression_2
          end
        | _ -> false
      end

    | Implicit identifier_1 -> begin
        match t2 with
        | Implicit identifier_2 -> begin
            Identifier.equal
              identifier_1
              identifier_2
          end
        | _ -> false
      end
end

and TypeArgument : sig
  type t =
    | Type              of Type.t
    | NumericExpression of NumericExpression.t
    | Bool              of NumericConstraint.t

  val to_string : t -> string
  val to_fexpr  : t -> FExpr.t
  val equal     : t -> t -> bool

  val substitute_numeric_expression_identifier : (Identifier.t -> NumericExpression.t option) -> t -> t
  val evaluate_numeric_expressions             : t -> t
end = struct
  type t =
    | Type              of Type.t
    | NumericExpression of NumericExpression.t
    | Bool              of NumericConstraint.t


  let substitute_numeric_expression_identifier
      (substitution  : Identifier.t -> NumericExpression.t option)
      (type_argument : t                                         ) : t
    =
    match type_argument with
    | Type typ                             -> Type (Type.substitute_numeric_expression_identifier substitution typ)
    | NumericExpression numeric_expression -> NumericExpression (NumericExpression.substitute substitution numeric_expression)
    | Bool numeric_constraint              -> Bool (NumericConstraint.substitute_numeric_expression_identifier substitution numeric_constraint)


  let evaluate_numeric_expressions (type_argument : t) : t =
    match type_argument with
    | Type typ                             -> Type (Type.simplify typ)
    | NumericExpression numeric_expression -> NumericExpression (NumericExpression.simplify numeric_expression)
    | Bool numeric_constraint              -> Bool (NumericConstraint.evaluate_numeric_expressions numeric_constraint)


  let to_string (type_argument : t) : string =
    match type_argument with
    | Type t                   -> Type.to_string t
    | NumericExpression numexp -> NumericExpression.to_string numexp
    | Bool nc                  -> NumericConstraint.to_string nc


  let to_fexpr (type_argument : t) : FExpr.t =
    match type_argument with
    | Type typ -> begin
        let positional =
          [ Type.to_fexpr typ ]
        in
        FExpr.mk_application ~positional "TypeArg:Typ"
      end
    | NumericExpression expr -> begin
        let positional =
          [ NumericExpression.to_fexpr expr ]
        in
        FExpr.mk_application ~positional "TypeArg:NumericExpression"
      end
    | Bool b -> begin
        let positional =
          [ NumericConstraint.to_fexpr b ]
        in
        FExpr.mk_application ~positional "TypeArg:Bool"
      end


  let equal (t1 : t) (t2 : t) : bool =
    match t1 with
    | Type x -> begin
        match t2 with
        | Type x' -> Type.equal x x'
        | _       -> false
      end
    | NumericExpression x -> begin
        match t2 with
        | NumericExpression x' -> NumericExpression.equal x x'
        | _                    -> false
      end
    | Bool x -> begin
        match t2 with
        | Bool x' -> NumericConstraint.equal x x'
        | _       -> false
      end
end

and NumericConstraint : sig
  type t =
    | Equal                of TypeArgument.t      * TypeArgument.t
    | NotEqual             of TypeArgument.t      * TypeArgument.t
    | GreaterThanOrEqualTo of NumericExpression.t * NumericExpression.t
    | GreaterThan          of NumericExpression.t * NumericExpression.t
    | LessThanOrEqualTo    of NumericExpression.t * NumericExpression.t
    | LessThan             of NumericExpression.t * NumericExpression.t
    | Set                  of Identifier.t        * Z.t list
    | Or                   of t                   * t
    | And                  of t                   * t
    | App                  of Identifier.t        * TypeArgument.t list
    | Var                  of Identifier.t
    | True
    | False

  val to_string : t -> string
  val to_fexpr  : t -> FExpr.t
  val equal     : t -> t -> bool

  val substitute_numeric_expression_identifier : (Identifier.t -> NumericExpression.t option) -> t -> t
  val evaluate_numeric_expressions : t -> t
end = struct
  type t =
    | Equal                of TypeArgument.t      * TypeArgument.t
    | NotEqual             of TypeArgument.t      * TypeArgument.t
    | GreaterThanOrEqualTo of NumericExpression.t * NumericExpression.t
    | GreaterThan          of NumericExpression.t * NumericExpression.t
    | LessThanOrEqualTo    of NumericExpression.t * NumericExpression.t
    | LessThan             of NumericExpression.t * NumericExpression.t
    | Set                  of Identifier.t        * Z.t list
    | Or                   of NumericConstraint.t * NumericConstraint.t
    | And                  of NumericConstraint.t * NumericConstraint.t
    | App                  of Identifier.t        * TypeArgument.t list
    | Var                  of Identifier.t
    | True
    | False


  let rec substitute_numeric_expression_identifier
      (substitution       : Identifier.t -> NumericExpression.t option)
      (numeric_constraint : t                                         ) : t
    =
    match numeric_constraint with
    | Equal (left, right) -> begin
        Equal (
          TypeArgument.substitute_numeric_expression_identifier substitution left,
          TypeArgument.substitute_numeric_expression_identifier substitution right
        )
      end
    | NotEqual (left, right) -> begin
        NotEqual (
          TypeArgument.substitute_numeric_expression_identifier substitution left,
          TypeArgument.substitute_numeric_expression_identifier substitution right
        )
      end
    | GreaterThanOrEqualTo (left, right) -> begin
        GreaterThanOrEqualTo (
          NumericExpression.substitute substitution left,
          NumericExpression.substitute substitution right
        )
      end
    | GreaterThan (left, right) -> begin
        GreaterThan (
          NumericExpression.substitute substitution left,
          NumericExpression.substitute substitution right
        )
      end
    | LessThanOrEqualTo (left, right) -> begin
        LessThanOrEqualTo (
          NumericExpression.substitute substitution left,
          NumericExpression.substitute substitution right
        )
      end
    | LessThan (left, right) -> begin
        LessThan (
          NumericExpression.substitute substitution left,
          NumericExpression.substitute substitution right
        )
      end
    | Or (left, right) -> begin
        Or (
          substitute_numeric_expression_identifier substitution left,
          substitute_numeric_expression_identifier substitution right
        )
      end
    | And (left, right) -> begin
        And (
          substitute_numeric_expression_identifier substitution left,
          substitute_numeric_expression_identifier substitution right
        )
      end
    | App (receiver_identifier, type_arguments) -> begin
        App (
          receiver_identifier,
          List.map ~f:(TypeArgument.substitute_numeric_expression_identifier substitution) type_arguments
        )
      end
    | Var _ -> numeric_constraint
    | Set _ -> numeric_constraint
    | True  -> numeric_constraint
    | False -> numeric_constraint


  let rec evaluate_numeric_expressions (numeric_constraint : t) : t =
    match (numeric_constraint : t) with
    | Equal (left, right)                -> Equal (TypeArgument.evaluate_numeric_expressions left, TypeArgument.evaluate_numeric_expressions right)
    | NotEqual (left, right)             -> NotEqual (TypeArgument.evaluate_numeric_expressions left, TypeArgument.evaluate_numeric_expressions right)
    | GreaterThanOrEqualTo (left, right) -> GreaterThanOrEqualTo (NumericExpression.simplify left, NumericExpression.simplify right)
    | GreaterThan (left, right)          -> GreaterThan (NumericExpression.simplify left, NumericExpression.simplify right)
    | LessThanOrEqualTo (left, right)    -> LessThanOrEqualTo (NumericExpression.simplify left, NumericExpression.simplify right)
    | LessThan (left, right)             -> LessThan (NumericExpression.simplify left, NumericExpression.simplify right)
    | Set (_, _)                         -> numeric_constraint
    | Or (left, right)                   -> Or (evaluate_numeric_expressions left, evaluate_numeric_expressions right)
    | And (left, right)                  -> And (evaluate_numeric_expressions left, evaluate_numeric_expressions right)
    | App (identifier, type_arguments)   -> App (identifier, List.map ~f:TypeArgument.evaluate_numeric_expressions type_arguments)
    | Var _                              -> numeric_constraint
    | True                               -> numeric_constraint
    | False                              -> numeric_constraint


  let rec to_string (numeric_constraint : t) =
    let binop e1 op e2 =
      Printf.sprintf "(%s %s %s)" (NumericExpression.to_string e1) op (NumericExpression.to_string e2)
    in
    let eq e1 op e2 =
      Printf.sprintf "(%s %s %s)" (TypeArgument.to_string e1) op (TypeArgument.to_string e2)
    in
    match numeric_constraint with
    | Equal     (e1, e2)            -> eq e1 "==" e2
    | NotEqual  (e1, e2)            -> eq e1 "!=" e2
    | GreaterThanOrEqualTo (e1, e2) -> binop e1 ">=" e2
    | GreaterThan (e1, e2)          -> binop e1 ">"  e2
    | LessThanOrEqualTo (e1, e2)    -> binop e1 "<=" e2
    | LessThan (e1, e2)             -> binop e1 "<"  e2
    | Var id                        -> Identifier.to_string id
    | True                          -> "NC_true"
    | False                         -> "NC_false"
    | Set (_, _)                    -> failwith "Not yet implemented"
    | Or (c1, c2)                   -> Printf.sprintf "(%s || %s)" (to_string c1) (to_string c2)
    | And (c1, c2)                  -> Printf.sprintf "(%s && %s)" (to_string c1) (to_string c2)
    | App (_, _)                    -> failwith "Not yet imnplemented"


  let rec to_fexpr (numeric_constraint : t) : FExpr.t =
    let prefix string =
      String.append "NumConstr:" string
    in
    let binop head e1 e2 =
      let positional =
        [
          NumericExpression.to_fexpr e1;
          NumericExpression.to_fexpr e2;
        ]
      in
      FExpr.mk_application ~positional @@ prefix head

    and bincon head c1 c2 =
      let positional =
        [
          to_fexpr c1;
          to_fexpr c2;
        ]
      in
      FExpr.mk_application ~positional @@ prefix head

    and eq head e1 e2 =
      let positional =
        [
          TypeArgument.to_fexpr e1;
          TypeArgument.to_fexpr e2;
        ]
      in
      FExpr.mk_application ~positional @@ prefix head

    in
    match numeric_constraint with
     | Equal (e1, e2)                -> eq "Equal" e1 e2
     | NotEqual (e1, e2)             -> eq "NotEqual" e1 e2
     | GreaterThanOrEqualTo (e1, e2) -> binop "GreaterThanOrEqualTo" e1 e2
     | GreaterThan (e1, e2)          -> binop "GreaterThan" e1 e2
     | LessThanOrEqualTo (e1, e2)    -> binop "LessThanOrEqualTo" e1 e2
     | LessThan (e1, e2)             -> binop "LessThan" e1 e2
     | Or (c1, c2)                   -> bincon "Or" c1 c2
     | And (c1, c2)                  -> bincon "And" c1 c2
     | Set (identifier, numbers)     -> begin
         let positional =
           [
             Identifier.to_fexpr identifier;
             FExpr.mk_list @@ List.map ~f:(fun z -> FExpr.mk_int @@ Z.to_int z) numbers
           ]
         in
         FExpr.mk_application ~positional "Set"
       end
     | App (identifier, type_arguments) -> begin
         let positional =
           [
             Identifier.to_fexpr identifier;
             FExpr.mk_list @@ List.map ~f:TypeArgument.to_fexpr type_arguments
           ]
         in
         FExpr.mk_application ~positional @@ prefix "App"
       end
     | Var identifier -> begin
         let positional =
           [
             Identifier.to_fexpr identifier
           ]
         in
         FExpr.mk_application ~positional @@ prefix "Var"
       end
     | True -> begin
         FExpr.mk_symbol @@ prefix "True"
       end
     | False -> begin
         FExpr.mk_symbol @@ prefix "False"
       end


  let rec equal (t1 : t) (t2 : t) : bool =
    match t1 with
    | Equal (x, y) -> begin
        match t2 with
        | Equal (x', y') -> TypeArgument.equal x x' && TypeArgument.equal y y'
        | _              -> false
      end
    | NotEqual (x, y) -> begin
        match t2 with
        | NotEqual (x', y') -> TypeArgument.equal x x' && TypeArgument.equal y y'
        | _                 -> false
      end
    | GreaterThanOrEqualTo (x, y) -> begin
        match t2 with
        | GreaterThanOrEqualTo (x', y') -> NumericExpression.equal x x' && NumericExpression.equal y y'
        | _                             -> false
      end
    | GreaterThan (x, y) -> begin
        match t2 with
        | GreaterThan (x', y') -> NumericExpression.equal x x' && NumericExpression.equal y y'
        | _                    -> false
      end
    | LessThanOrEqualTo (x, y) -> begin
        match t2 with
        | LessThanOrEqualTo (x', y') -> NumericExpression.equal x x' && NumericExpression.equal y y'
        | _                          -> false
      end
    | LessThan (x, y) -> begin
        match t2 with
        | LessThan (x', y') -> NumericExpression.equal x x' && NumericExpression.equal y y'
        | _                 -> false
      end
    | Set (x, y) -> begin
        match t2 with
        | Set (x', y') -> Identifier.equal x x' && List.equal Z.equal y y'
        | _            -> false
      end
    | Or (x, y) -> begin
        match t2 with
        | Or (x', y') -> equal x x' && equal y y'
        | _           -> false
      end
    | And (x, y) -> begin
        match t2 with
        | And (x', y') -> equal x x' && equal y y'
        | _            -> false
      end
    | App (x, y) -> begin
        match t2 with
        | App (x', y') -> Identifier.equal x x' && List.equal TypeArgument.equal y y'
        | _            -> false
      end
    | Var x -> begin
        match t2 with
        | Var x' -> Identifier.equal x x'
        | _      -> false
      end
    | True -> begin
        match t2 with
        | True -> true
        | _    -> false
      end
    | False -> begin
        match t2 with
        | False -> true
        | _     -> false
      end
end

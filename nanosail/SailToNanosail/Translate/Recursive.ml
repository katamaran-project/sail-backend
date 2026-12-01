open ExtBase

module Big_int = Nat_big_num

module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_defs
  include Libsail.Anf
end

module TC = TranslationContext
open Monads.Notations.Star(TC)


(*
   Checks whether a numeric expression contains an if (Nexp_if), which nanosail's numeric expressions cannot represent.
*)
let rec numeric_expression_contains_conditional (numeric_expression : S.nexp) : bool =
  let S.Nexp_aux (unwrapped_numeric_expression, _location) = numeric_expression
  in
  match unwrapped_numeric_expression with
  | Nexp_if (_, _, _)           -> true
  | Nexp_constant _             -> false
  | Nexp_var _                  -> false
  | Nexp_id _                   -> false
  | Nexp_times (x, y)           -> numeric_expression_contains_conditional x || numeric_expression_contains_conditional y
  | Nexp_sum (x, y)             -> numeric_expression_contains_conditional x || numeric_expression_contains_conditional y
  | Nexp_minus (x, y)           -> numeric_expression_contains_conditional x || numeric_expression_contains_conditional y
  | Nexp_neg x                  -> numeric_expression_contains_conditional x
  | Nexp_exp x                  -> numeric_expression_contains_conditional x
  | Nexp_app (_, arguments)     -> List.exists ~f:numeric_expression_contains_conditional arguments


let type_argument_contains_conditional (type_argument : S.typ_arg) : bool =
  let S.A_aux (unwrapped_type_argument, _location) = type_argument
  in
  match unwrapped_type_argument with
  | A_nexp numeric_expression -> numeric_expression_contains_conditional numeric_expression
  | A_typ _                   -> false
  | A_bool _                  -> false


module rec Type : sig
  val translate_type          : S.typ -> Ast.Type.t TC.t
  val translate_type_argument : S.typ_arg -> Ast.TypeArgument.t TC.t
end = struct
  let rec translate_type (typ : S.typ) : Ast.Type.t TC.t =
    TC.translation_block [%here] (PP.string @@ "Translating type " ^ StringOf.Sail.typ typ) begin
      let (S.Typ_aux (unwrapped_type, location)) = typ
      in
      (*
        Types are representing as strings in Sail.
      *)
      let rec nanotype_of_identifier (identifier : S.id) : Ast.Type.t TC.t =
        let Id_aux (_, location) = identifier
        in
        let* identifier' = Identifier.translate_identifier [%here] identifier
        in
        let id_as_string = Ast.Identifier.to_string identifier'
        in
        match id_as_string with
        | "bool"      -> TC.return Ast.Type.Bool
        | "int"       -> TC.return @@ Ast.Type.Int None
        | "unit"      -> TC.return Ast.Type.Unit
        | "string"    -> TC.return Ast.Type.String
        | "bit"       -> TC.return Ast.Type.Bit
        | "nat"       -> TC.return Ast.Type.Nat
        (* The types below receive arguments and should be dealt with in nanotype_of_application *)
        | "atom"      -> TC.fail [%here] "Type atom should be intercepted higher up"
        | "atom_bool" -> TC.fail [%here] "Type atom_bool should be intercepted higher up"
        | "bits"      -> TC.fail [%here] "Type bits should be intercepted higher up"
        | "bitvector" -> TC.fail [%here] "Type bitvector should be intercepted higher up"
        | "vector"    -> TC.fail [%here] "Type vector should be intercepted higher up"
        | _           -> begin
            let* type_definition : Ast.Definition.Type.t option =
              TC.lookup_definition_opt (Ast.Definition.Select.(type_definition @@ of_anything_named identifier'))
            in
            match type_definition with
            | Some (Abbreviation { identifier; abbreviation }) -> begin
                let _ = identifier (* keeps away unused var warning/error *)
                in
                match abbreviation with
                | NumericExpression (_, _)     -> TC.not_yet_implemented [%here] location
                | NumericConstraint (_, _)     -> TC.not_yet_implemented [%here] location
                | Alias (type_quantifier, typ) -> begin
                    let Ast.TypeQuantifier.TypeQuantifier items = type_quantifier
                    in
                    match items with
                    | []   -> TC.return @@ Ast.Type.Alias (identifier', typ)
                    | _::_ -> TC.not_yet_implemented [%here] location
                  end
              end
            | Some (Variant _) -> TC.return @@ Ast.Type.Variant identifier'
            | Some (Sum sum_definition) -> nanotype_of_sum sum_definition []
            | Some (Record _)  -> TC.return @@ Ast.Type.Record identifier'
            | Some (Enum _)    -> TC.return @@ Ast.Type.Enum identifier'
            | _                -> TC.not_yet_implemented ~message:(Printf.sprintf "unknown type %s" (Ast.Identifier.to_string identifier')) [%here] location
          end

      (*
        Sail represents types with parameters with Typ_app (id, type_args).
        This function translates these to their corresponding nanotype.
      *)
      and nanotype_of_application
          (identifier     : S.id          )
          (type_arguments : S.typ_arg list) : Ast.Type.t TC.t
        =
        let* identifier' = Identifier.translate_identifier [%here] identifier
        in
        (*
           Integer types (atom, range, itself) whose numeric expressions contain an if,
           such as int(if 'len > 4294967295 then 4294967295 else 'len), are erased to int:
           muSail integers carry no bounds, and the numeric expression cannot be translated.
        *)
        if
          List.mem ["atom"; "range"; "itself"] (Ast.Identifier.to_string identifier') ~equal:String.equal
          &&
          List.exists type_arguments ~f:type_argument_contains_conditional
        then
          TC.return @@ Ast.Type.Int None
        else
        (*
           A boolean type bool(c) is ty.bool: muSail booleans carry no constraint. The constraint c is
           not translated, as it need not be translatable: in

             let access_width = if split then part else width;   // int(if 'b then 'p else 'n)
             let same_width = access_width == width;             // bool((if 'b then 'p else 'n) == 'n)

           the constraint compares a size that contains an if.
           If a constraint is ever needed, keep it when it translates and drop it only when it does not,
           as for integers above.
        *)
        if
          String.equal (Ast.Identifier.to_string identifier') "atom_bool"
        then
          TC.return Ast.Type.Bool
        else
        let* type_arguments' = TC.map ~f:translate_type_argument type_arguments
        in
        match Ast.Identifier.to_string identifier' with
        | "list"      -> nanotype_of_list type_arguments'
        | "atom"      -> nanotype_of_atom type_arguments'
        | "bits"      -> nanotype_of_bits type_arguments'
        | "bitvector" -> nanotype_of_bitvector type_arguments'
        | "vector"    -> nanotype_of_vector type_arguments'
        | "range"     -> nanotype_of_range type_arguments'
        | "itself"    -> nanotype_of_itself type_arguments'
        | "implicit"  -> nanotype_of_implicit type_arguments'
        | _           -> begin
            (* A union with type parameters is translated to a monomorphic copy per type argument (see UnionInstances) *)
            let* union_instances = TC.union_instances
            in
            match UnionInstances.lookup union_instances identifier type_arguments with
            | Instance instance -> TC.return @@ Ast.Type.Variant instance.identifier
            | Family (instance, width) -> begin
                (* a width family at a width: ty.union (U_bits width) *)
                let* width' = Numeric.translate_numeric_expression width
                in
                TC.return @@ Ast.Type.Application (Ast.Type.Variant instance.identifier, [ Ast.TypeArgument.NumericExpression width' ])
              end
            | NoInstance reason -> TC.not_yet_implemented ~message:reason [%here] location
            | NotSpecialised    -> begin
            let* sum_definition : Ast.Definition.Type.Sum.t option =
              TC.lookup_definition_opt Ast.Definition.Select.(type_definition @@ of_sum_named identifier')
            in
            match sum_definition with
            | Some sum_definition -> nanotype_of_sum sum_definition type_arguments'
            | None                -> begin
                let* type_definition : Ast.Definition.Type.t option =
                  TC.lookup_definition_opt (Ast.Definition.Select.(type_definition @@ of_anything_named identifier'))
                in
                let application () =
                  let* constructor = nanotype_of_identifier identifier
                  in
                  TC.return @@ Ast.Type.Application (constructor, type_arguments')
                in
                match type_definition with
                | Some (Abbreviation { identifier = _; abbreviation = Alias (type_quantifier, aliased_type) }) -> begin
                    (* an alias with parameters is expanded: mybits(8 * 'm) is bits(8 * 'm) *)
                    match Ast.Definition.Type.instantiate_types type_quantifier type_arguments' with
                    | Some instantiate_type -> TC.return @@ instantiate_type aliased_type
                    | None                  -> TC.fail [%here] "type arguments do not match the parameters of the alias"
                  end
                | Some (Abbreviation { identifier = _; abbreviation = NumericExpression (_, _) }) -> application ()
                | Some (Abbreviation { identifier = _; abbreviation = NumericConstraint (_, _) }) -> application ()
                | Some (Variant _)                                                              -> application ()
                | Some (Sum _)                                                                  -> application ()
                | Some (Record _)                                                               -> application ()
                | Some (Enum _)                                                                 -> application ()
                | None                                                                          -> application ()
              end
              end
          end

      (*
        A union that is translated to a sum, e.g., option(int), becomes ty.sum (ty.int) (ty.unit).
      *)
      and nanotype_of_sum
          (sum_definition : Ast.Definition.Type.Sum.t)
          (type_arguments : Ast.TypeArgument.t list  ) : Ast.Type.t TC.t
        =
        match Ast.Definition.Type.Sum.instantiate sum_definition type_arguments with
        | Some (left_type, right_type) -> TC.return @@ Ast.Type.Sum (left_type, right_type)
        | None                         -> begin
            let message =
              Printf.sprintf
                "type arguments do not match type parameters of %s"
                (Ast.Identifier.to_string sum_definition.identifier)
            in
            TC.fail [%here] message
          end

      and nanotype_of_itself (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        (*
           itself(x) seems to be a singleton type, e.g., itself(50) has as sole value 50.
        *)
        match args with
        | [ type_argument ] -> begin
            match type_argument with
            | NumericExpression numeric_expression -> TC.return @@ Ast.Type.Int (Some numeric_expression)
            | Type _                               -> TC.not_yet_implemented [%here] location
            | Bool _                               -> TC.not_yet_implemented [%here] location
          end
        | _ -> TC.fail [%here] "type 'itself' expected to receive exactly one parameter"

      and nanotype_of_atom (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ type_argument ] -> begin
            match type_argument with
            | NumericExpression numeric_expression -> TC.return @@ Ast.Type.Int (Some numeric_expression)
            | Type _ -> TC.fail [%here] "atoms expected to have a numeric expression as argument, not a type"
            | Bool _ -> TC.fail [%here] "atoms expected to have a numeric expression as argument, not a constraint"
          end
        | _ -> TC.fail [%here] "atom expected to have exactly one argument"

      and nanotype_of_range (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ Ast.TypeArgument.NumericExpression lower_bound; Ast.TypeArgument.NumericExpression upper_bound ] -> begin
            TC.return @@ Ast.Type.Range (lower_bound, upper_bound)
          end
        | _                            -> begin
            let message =
              let args' =
                String.concat ~sep:", " @@ List.map ~f:(fun arg -> FExpr.to_string @@ Ast.TypeArgument.to_fexpr arg) args
              in
              Printf.sprintf "range should have exactly two arguments of type numeric_expression; instead got %s" args'
            in
            TC.fail [%here] message
          end

      and nanotype_of_list (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ Ast.TypeArgument.Type t ] -> TC.return @@ Ast.Type.List t
        | [ _ ]                       -> TC.fail [%here] "list argument expected to be type"
        | _                           -> TC.fail [%here] "list should receive exactly one argument"

      and nanotype_of_bits (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ Ast.TypeArgument.NumericExpression numeric_expression ] -> TC.return @@ Ast.Type.Bitvector numeric_expression
        | [ _ ]                                                     -> TC.fail [%here] "bits argument expected to be numeric expression"
        | _                                                         -> TC.fail [%here] "bits should receive exactly one argument"

      (*
        The type "bitvector" looks a lot like "bits" and they might be the same, but we set up a separate function just in case.
        The purpose of this function is therefore more a reminder that there are two different types for bitvectors.
      *)
      and nanotype_of_bitvector (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        nanotype_of_bits args

      and nanotype_of_vector (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ Ast.TypeArgument.NumericExpression numeric_expression; Ast.TypeArgument.Type typ ] -> begin
            TC.return @@ Ast.Type.Vector (typ, numeric_expression)
          end
        | _ -> TC.fail [%here] "vector expected to have two type arguments (numexp, type)"

      and nanotype_of_implicit (args : Ast.TypeArgument.t list) : Ast.Type.t TC.t =
        match args with
        | [ Ast.TypeArgument.NumericExpression (Ast.Numeric.Expression.Var identifier)] -> begin
            TC.return @@ Ast.Type.Implicit identifier
          end
        | _ -> TC.fail [%here] "implicit expected to have single type variable argument"

      and nanotype_of_existential
          (ids         : Libsail.Ast.kinded_id list)
          (constraints : Libsail.Ast.n_constraint  )
          (typ         : Libsail.Ast.typ           ) : Ast.Type.t TC.t
        =
        let* () =
          let message = lazy begin
            let ids'                = String.concat ~sep:", " @@ List.map ~f:Libsail.Ast_util.string_of_kinded_id ids
            and numeric_constraint' = StringOf.Sail.n_constraint constraints
            and typ'                = Libsail.Ast_util.string_of_typ typ
            in
            PP.vertical [
              PP.string "Encountered Typ_exist";
              PP.format "Kinded ids: %s" ids';
              PP.format "Numeric constraint: %s" numeric_constraint';
              PP.format "Type: %s"  typ';
            ]
          end
          in
          TC.log [%here] Logging.warning message
        in
        translate_type typ

      and nanotype_of_tuple (items : Libsail.Ast.typ list) : Ast.Type.t TC.t =
        let* items' = TC.map ~f:translate_type items
        in
        TC.return @@ Ast.Type.Tuple items'

      and nanotype_of_function_type
          (parameter_types : S.typ list)
          (result_type     : S.typ     ) : Ast.Type.t TC.t
        =
        let* () =
          let message = lazy begin
            PP.vertical [
              PP.string "Function type";
              PP.description_list [
                (
                  PP.string "String representation",
                  PP.string @@ StringOf.Sail.typ typ
                );
                (
                  PP.string "Function parameter types",
                  PP.numbered_list begin
                    List.map ~f:(PP.string <. StringOf.Sail.typ) parameter_types
                  end
                );
                (
                  PP.string "Function result type",
                  PP.string @@ StringOf.Sail.typ result_type
                )
              ]
            ]
          end
          in
          TC.log [%here] Logging.info message
        in
        let* parameter_types' = TC.map ~f:translate_type parameter_types
        and* result_type'     = translate_type result_type
        in
        TC.return begin
          Ast.Type.Function {
            parameter_types = parameter_types';
            result_type     = result_type'
          }
        end

      and nanotype_of_type_variable (kid : S.kid) : Ast.Type.t TC.t =
        TC.return @@ Ast.Type.TypeVariable (Identifier.translate_kind_identifier kid)

      in
      match unwrapped_type with
      | Typ_tuple items                 -> nanotype_of_tuple items
      | Typ_id id                       -> nanotype_of_identifier id
      | Typ_app (identifier, type_args) -> nanotype_of_application identifier type_args
      | Typ_exist (ids, nc, typ)        -> nanotype_of_existential ids nc typ
      | Typ_internal_unknown            -> TC.not_yet_implemented ~message:(StringOf.Sail.typ typ) [%here] location
      | Typ_var kid                     -> nanotype_of_type_variable kid
      | Typ_fn (types, typ)             -> nanotype_of_function_type types typ
      | Typ_bidir (_, _)                -> TC.not_yet_implemented ~message:(StringOf.Sail.typ typ) [%here] location
    end

  and translate_type_argument (type_argument : Libsail.Ast.typ_arg) : Ast.TypeArgument.t TC.t =
    let S.A_aux (unwrapped_type_argument, _location) = type_argument
    in
    match unwrapped_type_argument with
    | A_nexp e -> begin
        let* e' = Numeric.translate_numeric_expression e
        in
        TC.return @@ Ast.TypeArgument.NumericExpression e'
      end
    | A_typ t  -> begin
        let* t' = translate_type t
        in
        TC.return @@ Ast.TypeArgument.Type t'
      end
    | A_bool b -> begin
        let* b' = Numeric.translate_numeric_constraint b
        in
        TC.return @@ Ast.TypeArgument.Bool b'
      end
end

and Numeric : sig
  val translate_numeric_expression : Libsail.Ast.nexp -> Ast.Numeric.Expression.t TC.t
  val translate_numeric_constraint : S.n_constraint -> Ast.Definition.NumericConstraint.t TC.t
end = struct
  let rec translate_numeric_expression (numeric_expression : Libsail.Ast.nexp) : Ast.Numeric.Expression.t TC.t =
    let translate_binary_operation
        (operator : Ast.Numeric.Expression.binop)
        (left    : S.nexp                       )
        (right   : S.nexp                       ) : Ast.Numeric.Expression.t TC.t
      =
      TC.translation_block [%here] (PP.string "Translating binary operation") begin
        let* left'  = translate_numeric_expression left
        and* right' = translate_numeric_expression right
        in
        TC.return @@ Ast.Numeric.Expression.BinaryOperation (operator, left', right')
      end
    in

    let translate_sum      = translate_binary_operation Add
    and translate_minus    = translate_binary_operation Sub
    and translate_times    = translate_binary_operation Mul
    and translate_division = translate_binary_operation Div
    and translate_modulo   = translate_binary_operation Mod

    and translate_constant (constant : Z.t) : Ast.Numeric.Expression.t TC.t =
      TC.return @@ Ast.Numeric.Expression.Constant constant

    and translate_variable (id : S.kid) : Ast.Numeric.Expression.t TC.t =
      TC.return @@ Ast.Numeric.Expression.Var (Identifier.translate_kind_identifier id)

    and translate_negation (numeric_expression : S.nexp) =
      let* numeric_expression' = translate_numeric_expression numeric_expression
      in
      TC.return @@ Ast.Numeric.Expression.Neg numeric_expression'

    and translate_identifier (identifier : S.id) =
      let* identifier' = Identifier.translate_identifier [%here] identifier
      in
      TC.return @@ Ast.Numeric.Expression.Id identifier'

    and translate_exponentiation (exponent : S.nexp) : Ast.Numeric.Expression.t TC.t =
      let* exponent' = translate_numeric_expression exponent
      in
      TC.return @@ Ast.Numeric.Expression.PowerOf2 exponent'

    in
    TC.translation_block [%here] (PP.string "Translating numeric expression") begin
      let S.Nexp_aux (unwrapped_numeric_expression, numexp_location) =
        numeric_expression
      in
      match unwrapped_numeric_expression with
      | Nexp_constant constant      -> translate_constant constant
      | Nexp_var kid                -> translate_variable kid
      | Nexp_times (x, y)           -> translate_times x y
      | Nexp_sum (x, y)             -> translate_sum x y
      | Nexp_minus (x, y)           -> translate_minus x y
      | Nexp_neg negated            -> translate_negation negated
      | Nexp_id identifier          -> translate_identifier identifier
      | Nexp_exp exponent           -> translate_exponentiation exponent
      | Nexp_app (identifier, arguments) -> begin
          let S.Id_aux (unwrapped_identifier, location) = identifier
          in
          match unwrapped_identifier, arguments with
          | Id "div", [x; y] -> translate_division x y
          | Id "mod", [x; y] -> translate_modulo x y
          | _             -> TC.not_yet_implemented ~message:(StringOf.Sail.nexp numeric_expression) [%here] location
        end
      | Nexp_if (_, _, _)           -> TC.not_yet_implemented [%here] numexp_location
    end

  and translate_numeric_constraint (numeric_constraint : Libsail.Ast.n_constraint) : Ast.Numeric.Constraint.t TC.t =
    let translate_comparison
        (factory : Ast.Numeric.Expression.t -> Ast.Numeric.Expression.t -> Ast.Numeric.Constraint.t)
        (left    : Libsail.Ast.nexp                                                                )
        (right   : Libsail.Ast.nexp                                                                ) : Ast.Numeric.Constraint.t TC.t
      =
      let* left'  = translate_numeric_expression left
      and* right' = translate_numeric_expression right
      in
      TC.return @@ factory left' right'

    and translate_binary_operation
        (factory : Ast.Numeric.Constraint.t -> Ast.Numeric.Constraint.t -> Ast.Numeric.Constraint.t)
        (left    : Libsail.Ast.n_constraint                                                        )
        (right   : Libsail.Ast.n_constraint                                                        ) : Ast.Numeric.Constraint.t TC.t
      =
      let* left'  = translate_numeric_constraint left
      and* right' = translate_numeric_constraint right
      in
      TC.return @@ factory left' right'

    and translate_application
        (function_identifier : Libsail.Ast.id          )
        (arguments           : Libsail.Ast.typ_arg list) : Ast.Numeric.Constraint.t TC.t
      =
      let* function_identifier' =
        Identifier.translate_identifier [%here] function_identifier
      and* arguments' =
        TC.map ~f:Type.translate_type_argument arguments
      in
      TC.return @@ Ast.Numeric.Constraint.App (function_identifier', arguments')
    in

    let S.NC_aux (unwrapped_numeric_constraint, location) = numeric_constraint
    in
    let translate_equal (x : S.typ_arg) (y : S.typ_arg) =
      let* x' = Type.translate_type_argument x
      and* y' = Type.translate_type_argument y
      in
      TC.return @@ Ast.Numeric.Constraint.Equal (x', y')

    and translate_not_equal (x : S.typ_arg) (y : S.typ_arg) =
      let* x' = Type.translate_type_argument x
      and* y' = Type.translate_type_argument y
      in
      TC.return @@ Ast.Numeric.Constraint.NotEqual (x', y')

    and translate_ge            = translate_comparison       @@ fun l r -> GreaterThanOrEqualTo (l, r)
    and translate_gt            = translate_comparison       @@ fun l r -> GreaterThan          (l, r)
    and translate_le            = translate_comparison       @@ fun l r -> LessThanOrEqualTo    (l, r)
    and translate_lt            = translate_comparison       @@ fun l r -> LessThan             (l, r)
    and translate_or            = translate_binary_operation @@ fun l r -> Or                   (l, r)
    and translate_and           = translate_binary_operation @@ fun l r -> And                  (l, r)

    in
    TC.translation_block [%here] (PP.string "Translating numeric constraint") begin
      match unwrapped_numeric_constraint with
      | S.NC_equal (x, y)                          -> translate_equal     x y
      | S.NC_not_equal (x, y)                      -> translate_not_equal x y
      | S.NC_ge (x, y)                             -> translate_ge        x y
      | S.NC_gt (x, y)                             -> translate_gt        x y
      | S.NC_le (x, y)                             -> translate_le        x y
      | S.NC_lt (x, y)                             -> translate_lt        x y
      | S.NC_or (x, y)                             -> translate_or        x y
      | S.NC_and (x, y)                            -> translate_and       x y
      | S.NC_app (function_id, arguments)          -> translate_application function_id arguments
      | S.NC_var kind_id                           -> TC.return @@ Ast.Numeric.Constraint.Var (Identifier.translate_kind_identifier kind_id)
      | S.NC_true                                  -> TC.return @@ Ast.Numeric.Constraint.True
      | S.NC_false                                 -> TC.return @@ Ast.Numeric.Constraint.False
      | S.NC_set (Nexp_aux (Nexp_var kind_id, _), values) -> TC.return @@ Ast.Numeric.Constraint.Set (Identifier.translate_kind_identifier kind_id, values)
      | S.NC_set (_, _)                            -> TC.not_yet_implemented [%here] location
      | S.NC_id _                                  -> TC.not_yet_implemented [%here] location
    end
end

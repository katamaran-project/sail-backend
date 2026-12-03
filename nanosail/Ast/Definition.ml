(*

   A program consists of a list of definitions.
   See type t for a list of which kinds of definitions are supported.

*)

open ExtBase
include Recursive


(*
   Alias needed because this module introduces its own Type module.
   OCaml does not seem to allow us to refer to use Ast.Type and Ast.Definition.Type to
   distinguish between the two.
*)
module AstType = Type


(*
   The FunctionType does not include type quantifiers, i.e., the forall part of a function's type.
   As far as we can tell, this information is not made available by Sail, at least not through function definitions.
   There are top level type constraints, however, and they do provide us with type quantifiers.
   In other words, in order to get full typing information about a function,
   one needs to look for the corresponding top level type constraint.
*)
module FunctionType = struct
  type t =
    {
      parameters  : (Identifier.t * AstType.t) list;
      return_type : AstType.t
    }

  let to_fexpr (function_type_definition : t) : FExpr.t =
    let parameters' =
      let parameter_to_fexpr
            (identifier : Identifier.t)
            (typ        : AstType.t   ) : FExpr.t
        =
        FExpr.mk_application ~positional:[Identifier.to_fexpr identifier; AstType.to_fexpr typ] "Parameter"
      in
      FExpr.mk_list @@ List.map ~f:(Fn.uncurry parameter_to_fexpr) function_type_definition.parameters

    and return_type' =
      AstType.to_fexpr function_type_definition.return_type

    in
    let keyword =
      [
        ("parameters" , parameters' );
        ("return_type", return_type');
      ]
    in
    FExpr.mk_application ~keyword "Def:FunctionType"
end


module Function = struct
  type t =
    {
      function_name : Identifier.t;
      function_type : FunctionType.t;
      function_body : Statement.t;
      polymorphic   : bool;
      monomorphs    : t list;         (* list of monomorphized variants of the function *)
      (*
         The constraints of the function's type quantifier, as conjuncts (0 < 'n, 'p == 8 * 'n);
         the generated Rocq takes them as hypotheses (see TypeLevelParameters).
      *)
      type_constraints : NumericConstraint.t list;
    }

  let rec to_fexpr (function_definition : t) : FExpr.t =
    let function_name' =
      Identifier.to_fexpr function_definition.function_name
    and function_type' =
      FunctionType.to_fexpr function_definition.function_type
    and function_body' =
      Statement.to_fexpr function_definition.function_body
    and polymorphic' =
      FExpr.mk_bool function_definition.polymorphic
    and monomorphs' =
      FExpr.mk_list @@ List.map ~f:to_fexpr function_definition.monomorphs
    in
    let keyword =
      [
        ("name"         , function_name');
        ("type"         , function_type');
        ("body"         , function_body');
        ("polymorphic"  , polymorphic'  );
        ("monomorphs"   , monomorphs'   );
        ("constraints"  , FExpr.mk_list @@ List.map ~f:NumericConstraint.to_fexpr function_definition.type_constraints);
      ]
    in
    FExpr.mk_application ~keyword "Def:Function"

  (*
     The functions that become Rocq functions (a Fun constructor and a fun_ definition): a function with
     monomorphization requests is replaced by its monomorphs, such as f_8 and f_16 for f('n) with 'n := 8 and
     'n := 16 (see Configuration.requested_monomorphizations_for); any other function stands for itself.
     Only a polymorphic function has monomorphs (SailToNanosail.Translate.Function logs an error and makes
     none for a request on any other function), and a monomorph has none of its own.
  *)
  let concrete_instances (function_definition : t) : t list =
    match function_definition.monomorphs with
    | []                         -> [ function_definition ]
    | (_ :: _) as monomorphs     -> monomorphs
end


(*
   Untranslated definitions are still being kept track of using this data structure.
   An untranslated definition is the result of an error occurring during
   the translation of the origin Sail definition in a corresponding nanosail definition.
*)
module Untranslated = struct
  type t =
    {
      filename      : string             ;
      line_number   : int                ;
      sail_location : Libsail.Parse_ast.l;
      message       : string option      ;
    }

  let to_fexpr (untranslated_definition : t) =
    let message' =
      match untranslated_definition.message with
      | Some message -> FExpr.mk_string message
      | None         -> FExpr.mk_nil
    in
    let keyword =
      [
        ("filename"     , FExpr.mk_string untranslated_definition.filename                                );
        ("line_number"  , FExpr.mk_int untranslated_definition.line_number                                );
        ("sail_location", FExpr.mk_string @@ Sail.string_of_location untranslated_definition.sail_location);
        ("message"      , message'                                                                        );
      ]
    in
    FExpr.mk_application ~keyword "Def:Untranslated"
end


module Register = struct
  type initial_value =
    | NoneSpecified
    | Specified     of Value.t
    | RawSpecified  of string        (* used in case we were not able to translate the value; contains a string representation of the Libsail value *)

  type t =
    {
      identifier    : Identifier.t ;
      typ           : AstType.t    ;
      initial_value : initial_value;
    }

  let to_fexpr (register_definition : t) : FExpr.t =
    let fexpr_of_initial_value (initial_value : initial_value) =
      match initial_value with
      | NoneSpecified       -> FExpr.mk_symbol "None"
      | Specified value     -> Value.to_fexpr value
      | RawSpecified string -> FExpr.mk_string string
    in
    let keyword =
      [
        ("identifier"   , Identifier.to_fexpr register_definition.identifier      );
        ("type"         , AstType.to_fexpr register_definition.typ                );
        ("initial_value", fexpr_of_initial_value register_definition.initial_value);
      ]
    in
    FExpr.mk_application ~keyword "Def:Register"
end


module Type = struct
  (*
     The substitution of the type arguments for the parameters of a type quantifier,
     e.g., for struct S('m) = { value : bits(8 * 'm) } at 4, bits(8 * 'm) becomes bits(8 * 4).
     Returns None if the number or the kinds of type arguments do not match the type quantifier.
  *)
  let instantiate_types
      (type_quantifier : TypeQuantifier.t   )
      (type_arguments  : TypeArgument.t list) : (AstType.t -> AstType.t) option
    =
    let TypeQuantifier.TypeQuantifier items = type_quantifier
    in
    match List.zip items type_arguments with
    | Unequal_lengths -> None
    | Ok pairs        -> begin
        let check_pair
            (((identifier, kind), type_argument) : (Identifier.t * Kind.t) * TypeArgument.t) : (Identifier.t * TypeArgument.t) option
          =
          match kind, type_argument with
          | Type, Type _                           -> Some (identifier, type_argument)
          | Int , NumericExpression _              -> Some (identifier, type_argument)
          | Bool, Bool _                           -> Some (identifier, type_argument)
          | Type, (NumericExpression _ | Bool _)   -> None
          | Int , (Type _ | Bool _)                -> None
          | Bool, (Type _ | NumericExpression _)   -> None
        in
        match Option.all @@ List.map ~f:check_pair pairs with
        | None          -> None
        | Some bindings -> begin
            let find (identifier : Identifier.t) : TypeArgument.t option =
              List.Assoc.find bindings identifier ~equal:Identifier.equal
            in
            let type_substitution (identifier : Identifier.t) : AstType.t option =
              match find identifier with
              | Some (Type t)              -> Some t
              | Some (NumericExpression _) -> None
              | Some (Bool _)              -> None
              | None                       -> None
            and numeric_substitution (identifier : Identifier.t) : NumericExpression.t =
              match find identifier with
              | Some (NumericExpression e) -> e
              | Some (Type _)              -> NumericExpression.Var identifier
              | Some (Bool _)              -> NumericExpression.Var identifier
              | None                       -> NumericExpression.Var identifier
            in
            Some begin fun (typ : AstType.t) ->
              AstType.substitute_numeric_expression_identifier numeric_substitution @@
              AstType.substitute_type_variable type_substitution typ
            end
          end
      end

  module Variant = struct
    type t =
      {
        identifier      : Identifier.t    ;
        type_quantifier : TypeQuantifier.t;
        constructors    : constructor list;
      }

    and constructor = (Identifier.t * AstType.t list)

    let find_constructor_field_types
        (definition : t           )
        (target     : Identifier.t) : AstType.t list option
      =
      let is_right_constructor (constructor : constructor) : bool =
        let constructor_identifier, _ = constructor
        in
        Identifier.equal constructor_identifier target
      in
      match List.find definition.constructors ~f:is_right_constructor with
      | Some (_, fields) -> Some fields
      | None             -> None

    let to_fexpr (variant_definition : t) : FExpr.t =
      let constructor_to_fexpr (constructor : constructor) : FExpr.t =
        let constructor_identifier, constructor_field_types = constructor
        in
        let positional =
          [
            Identifier.to_fexpr constructor_identifier;
            FExpr.mk_list @@ List.map ~f:AstType.to_fexpr constructor_field_types
          ]
        in
        FExpr.mk_application ~positional "Constructor"
      in

      let keyword =
        [
          ("identifier"     , Identifier.to_fexpr variant_definition.identifier                                );
          ("type_quantifier", TypeQuantifier.to_fexpr variant_definition.type_quantifier                       );
          ("constructors"   , FExpr.mk_list @@ List.map ~f:constructor_to_fexpr variant_definition.constructors);
        ]
      in
      FExpr.mk_application ~keyword "Def:Type:Variant"
  end

  (*
     A union that is translated to muSail's ty.sum instead of to a ty.union.
     See the translate-union-as-sum configuration setting.

     For example,

       union option('a : Type) = {
         Some : 'a,
         None : unit
       }

     configured with (translate-union-as-sum "option" "Some" "None") has
     Some as left constructor with field type 'a, and None as right constructor
     with field type unit, so that option(T) becomes ty.sum T ty.unit.
  *)
  module Sum = struct
    type constructor =
      {
        constructor_identifier : Identifier.t;
        field_type             : AstType.t   ;
      }

    type t =
      {
        identifier      : Identifier.t    ;
        type_quantifier : TypeQuantifier.t;
        left            : constructor     ;
        right           : constructor     ;
      }

    let constructor
        (definition : t         )
        (side       : SumSide.t ) : constructor
      =
      match side with
      | Left  -> definition.left
      | Right -> definition.right

    (*
       Determines on which side the constructor with the given name lies,
       or None if the sum has no such constructor.
    *)
    let side_of_constructor
        (definition             : t           )
        (constructor_identifier : Identifier.t) : SumSide.t option
      =
      if Identifier.equal definition.left.constructor_identifier constructor_identifier
      then Some SumSide.Left
      else if Identifier.equal definition.right.constructor_identifier constructor_identifier
      then Some SumSide.Right
      else None

    (*
       Computes the left and right types of the sum, given the type arguments.
       For example, for option('a) with type argument int, this gives (int, unit).
       Returns None if the number or the kinds of type arguments do not match the type quantifier.
    *)
    let instantiate
        (definition     : t                 )
        (type_arguments : TypeArgument.t list) : (AstType.t * AstType.t) option
      =
      match instantiate_types definition.type_quantifier type_arguments with
      | Some instantiate_type -> Some (instantiate_type definition.left.field_type, instantiate_type definition.right.field_type)
      | None                  -> None

    let to_fexpr (sum_definition : t) : FExpr.t =
      let constructor_to_fexpr (constructor : constructor) : FExpr.t =
        let positional =
          [
            Identifier.to_fexpr constructor.constructor_identifier;
            AstType.to_fexpr constructor.field_type;
          ]
        in
        FExpr.mk_application ~positional "Constructor"
      in
      let keyword =
        [
          ("identifier"     , Identifier.to_fexpr sum_definition.identifier         );
          ("type_quantifier", TypeQuantifier.to_fexpr sum_definition.type_quantifier);
          ("left"           , constructor_to_fexpr sum_definition.left              );
          ("right"          , constructor_to_fexpr sum_definition.right             );
        ]
      in
      FExpr.mk_application ~keyword "Def:Type:Sum"
  end

  module Enum = struct
    type t =
      {
        identifier : Identifier.t     ;
        cases      : Identifier.t list;
      }

    let to_fexpr (enum_definition : t) : FExpr.t =
      let keyword =
        [
          ("identifier", Identifier.to_fexpr enum_definition.identifier                        );
          ("cases"     , FExpr.mk_list @@ List.map ~f:Identifier.to_fexpr enum_definition.cases);
        ]
      in
      FExpr.mk_application ~keyword "Def:Type:Enum"
  end

  module Record = struct
    type t =
      {
        identifier      : Identifier.t                   ;
        type_quantifier : TypeQuantifier.t               ;
        fields          : (Identifier.t * AstType.t) list;
      }

    let to_fexpr (record_definition : t) : FExpr.t =
      let fexpr_of_field (field : Identifier.t * AstType.t) : FExpr.t =
        let field_identifier, field_type = field
        in
        let keyword =
          [
            ("identifier", Identifier.to_fexpr field_identifier);
            ("type"      , AstType.to_fexpr field_type         );
          ]
        in
        FExpr.mk_application ~keyword "Field"
      in
      let keyword =
        [
          ("identifier"     , Identifier.to_fexpr record_definition.identifier                    );
          ("type_quantifier", TypeQuantifier.to_fexpr record_definition.type_quantifier           );
          ("fields"         , FExpr.mk_list @@ List.map ~f:fexpr_of_field record_definition.fields);
        ]
      in
      FExpr.mk_application ~keyword "Def:Type:Record"
  end

  module Abbreviation = struct
    type type_abbreviation = (* todo find better name *)
      | NumericExpression of TypeQuantifier.t * NumericExpression.t
      | NumericConstraint of TypeQuantifier.t * NumericConstraint.t
      | Alias             of TypeQuantifier.t * AstType.t

    type t =
      {
        identifier   : Identifier.t     ;
        abbreviation : type_abbreviation;
      }

    let to_fexpr (type_abbreviation_definition : t) =
      let fexpr_of_abbreviation (abbreviation : type_abbreviation) : FExpr.t =
        match abbreviation with
        | NumericExpression (type_quantifier, expression) -> begin
            let keyword =
              [
                ("type_quantifier", TypeQuantifier.to_fexpr type_quantifier);
                ("expression"     , Numeric.Expression.to_fexpr expression );
              ]
            in
            FExpr.mk_application ~keyword "NE"
          end
        | NumericConstraint (type_quantifier, constr) -> begin
            let keyword =
              [
                ("type_quantifier", TypeQuantifier.to_fexpr type_quantifier);
                ("constraint"     , Numeric.Constraint.to_fexpr constr     );
              ]
            in
            FExpr.mk_application ~keyword "NC"
          end
        | Alias (type_quantifier, aliased_type) -> begin
            let keyword =
              [
                ("type_quantifier", TypeQuantifier.to_fexpr type_quantifier);
                ("type"           , AstType.to_fexpr aliased_type          );
              ]
            in
            FExpr.mk_application ~keyword "Alias"
          end
      in
      let positional =
        [
          Identifier.to_fexpr type_abbreviation_definition.identifier;
          fexpr_of_abbreviation type_abbreviation_definition.abbreviation;
        ]
      in
      FExpr.mk_application ~positional "Def:Type:Abbreviation"
  end

  type t =
    | Abbreviation of Abbreviation.t
    | Variant      of Variant.t
    | Sum          of Sum.t
    | Enum         of Enum.t
    | Record       of Record.t

  let identifier (type_definition : t) : Identifier.t =
    match type_definition with
    | Abbreviation x -> x.identifier
    | Variant x      -> x.identifier
    | Sum x          -> x.identifier
    | Enum x         -> x.identifier
    | Record x       -> x.identifier

  let to_fexpr (type_definition : t) : FExpr.t =
    match type_definition with
    | Abbreviation abbreviation -> Abbreviation.to_fexpr abbreviation
    | Variant variant           -> Variant.to_fexpr variant
    | Sum sum                   -> Sum.to_fexpr sum
    | Enum enum                 -> Enum.to_fexpr enum
    | Record record             -> Record.to_fexpr record
end


module TopLevelTypeConstraint = struct
  type t =
    {
      identifier      : Identifier.t;
      type_quantifier : TypeQuantifier.t;
      typ             : AstType.t;
      polymorphic     : bool;
      monomorphs      : t list;
    }

  let rec to_fexpr (top_level_type_constraint : t) : FExpr.t =
    let positional =
      [
        Identifier.to_fexpr top_level_type_constraint.identifier
      ]
    and keyword =
      [
        (
          "type_quantifier",
          TypeQuantifier.to_fexpr top_level_type_constraint.type_quantifier
        );
        (
          "type",
          AstType.to_fexpr top_level_type_constraint.typ
        );
        (
          "polymorphic",
          FExpr.mk_bool top_level_type_constraint.polymorphic
        );
        (
          "monomorphs",
          FExpr.mk_list begin
            List.map ~f:to_fexpr top_level_type_constraint.monomorphs
          end
        )
      ]
    in
    FExpr.mk_application ~positional ~keyword "Def:TopLevelTypeConstraint"

  (*
     The type constraint (val f : ...) of the function named function_name, if there is exactly one.
     'source is what each constraint comes with, such as its Sail definition.
  *)
  let find_for_function
      (function_name : Identifier.t       )
      (constraints   : ('source * t) list ) : ('source * t) option
    =
    match List.filter constraints ~f:(fun (_, type_constraint) -> Identifier.equal type_constraint.identifier function_name) with
    | [ found ]         -> Some found
    | []                -> None
    | _ :: _ :: _       -> None

  (*
     The concrete instances of a function (Function.concrete_instances), each with its type constraint:
     a monomorph f_8 of f gets the monomorph of f's constraint at the same position.
     Raises Invalid_argument if f and its constraint have a different number of monomorphs.
  *)
  let for_concrete_instances
      (function_definition : Function.t          )
      (type_constraint     : ('source * t) option) : (Function.t * ('source * t) option) list
    =
    match function_definition.monomorphs, type_constraint with
    | []                       , (Some _ | None)              -> [ (function_definition, type_constraint) ]
    | (_ :: _) as monomorphs   , Some (source, type_constraint) -> begin
        List.map (List.zip_exn monomorphs type_constraint.monomorphs) ~f:(fun (monomorph, constraint_monomorph) ->
            (monomorph, Some (source, constraint_monomorph)))
      end
    | (_ :: _) as monomorphs   , None                         -> List.map monomorphs ~f:(fun monomorph -> (monomorph, None))
end


module Value = struct
  type t =
    {
      identifier : Identifier.t;
      value      : Value.t     ;
    }

  let to_fexpr (value_definition : t) : FExpr.t =
    let keyword =
      [
        ("identifier", Identifier.to_fexpr value_definition.identifier);
        ("value"     , Value.to_fexpr value_definition.value          );
      ]
    in
    FExpr.mk_application ~keyword "Def:Value"
end


(*
   All different types of definitions supported by nanosail
*)
type t =
  | TopLevelTypeConstraintDefinition of TopLevelTypeConstraint.t
  | FunctionDefinition               of Function.t
  | TypeDefinition                   of Type.t
  | RegisterDefinition               of Register.t
  | UntranslatedDefinition           of Untranslated.t
  | ValueDefinition                  of Value.t
  | IgnoredDefinition


module Select = struct

  module Selectors = struct
    class virtual ['a, 'b] selector = object(self)
      method virtual select   : 'a -> 'b option
      method virtual to_fexpr : FExpr.t

      method to_string : string =
        FExpr.to_string self#to_fexpr
    end


    class ['a] type_definition_selector (kind_selector : (Type.t, 'a) selector) = object
      inherit [t, 'a] selector

      method select (definition : t) =
        match definition with
        | TypeDefinition type_definition -> kind_selector#select type_definition
        | _                              -> None

      method to_fexpr : FExpr.t =
        let keyword =
          [ ("kind", kind_selector#to_fexpr) ]
        in
        FExpr.mk_application ~keyword "Selector:Type"
    end


    class virtual ['a, 'b] named_definition_selector (name : Identifier.t option) = object
      inherit ['a, 'b] selector

      method private matching_name (identifier : Identifier.t) : bool =
        match name with
        | Some name -> Identifier.equal name identifier
        | None      -> true

      method private fexpr_named_keywords : (string * FExpr.t) list =
        match name with
        | Some name -> [ ("named", Identifier.to_fexpr name) ]
        | None      -> []
    end


    class virtual ['a] kind_selector (name : Identifier.t option) = object
      inherit [Type.t, 'a] named_definition_selector name
    end


    class any_kind_selector (name : Identifier.t option) = object(self)
      inherit [Type.t] kind_selector name

      method select (type_definition : Type.t) : Type.t option =
        if
          self#matching_name @@ Type.identifier type_definition
        then
          Some type_definition
        else
          None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Any"
    end


    class enum_kind_selector (name : Identifier.t option) = object(self)
      inherit [Type.Enum.t] kind_selector name

      method select (type_definition : Type.t) : Type.Enum.t option =
        match type_definition with
        | Enum enum_definition when self#matching_name enum_definition.identifier -> Some enum_definition
        | _                                                                       -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Enum"
    end


    class variant_kind_selector (name : Identifier.t option) = object(self)
      inherit [Type.Variant.t] kind_selector name

      method select (type_definition : Type.t) : Type.Variant.t option =
        match type_definition with
        | Variant variant_definition when self#matching_name variant_definition.identifier -> Some variant_definition
        | _                                                                                -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Variant"
    end


    class sum_kind_selector (name : Identifier.t option) = object(self)
      inherit [Type.Sum.t] kind_selector name

      method select (type_definition : Type.t) : Type.Sum.t option =
        match type_definition with
        | Sum sum_definition when self#matching_name sum_definition.identifier -> Some sum_definition
        | _                                                                    -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Sum"
    end


    class record_kind_selector (name : Identifier.t option) = object(self)
      inherit [Type.Record.t] kind_selector name

      method select (type_definition : Type.t) : Type.Record.t option =
        match type_definition with
        | Record record_definition when self#matching_name record_definition.identifier -> Some record_definition
        | _                                                                             -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Record"
    end


    class virtual ['a] abbreviation_subselector = object
      inherit [Type.Abbreviation.type_abbreviation, 'a] selector
    end


    class ['a] abbreviation_kind_selector
        (name        : Identifier.t option        )
        (subselector : 'a abbreviation_subselector)
      =
      object(self)
        inherit [Identifier.t * 'a] kind_selector name

        method select (type_definition : Type.t) : (Identifier.t * 'a) option =
          match type_definition with
          | Abbreviation abbreviation_definition when self#matching_name abbreviation_definition.identifier -> begin
              Option.map
                ~f:(fun x -> (abbreviation_definition.identifier, x))
                (subselector#select abbreviation_definition.abbreviation)
            end
          | _ -> None

        method to_fexpr : FExpr.t =
          let keyword =
            self#fexpr_named_keywords
          and positional =
            [ subselector#to_fexpr ]
          in
          FExpr.mk_application ~keyword ~positional "Abbreviation"
      end


    class alias_abbreviation_subselector = object
      inherit [TypeQuantifier.t * AstType.t] abbreviation_subselector

      method select (abbreviation_definition : Type.Abbreviation.type_abbreviation) : (TypeQuantifier.t * AstType.t) option =
        match abbreviation_definition with
        | Alias (type_quantifier, typ) -> Some (type_quantifier, typ)
        | _                            -> None

      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "Alias"
    end


    class numeric_expression_abbreviation_subselector = object
      inherit [TypeQuantifier.t * Numeric.Expression.t] abbreviation_subselector

      method select (abbreviation_definition : Type.Abbreviation.type_abbreviation) : (TypeQuantifier.t * Numeric.Expression.t) option =
        match abbreviation_definition with
        | NumericExpression (type_quantifier, numeric_expression) -> Some (type_quantifier, numeric_expression)
        | _                                                       -> None

      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "NumericExpression"
    end


    class numeric_constraint_abbreviation_subselector = object
      inherit [TypeQuantifier.t * Numeric.Constraint.t] abbreviation_subselector

      method select (abbreviation_definition : Type.Abbreviation.type_abbreviation) : (TypeQuantifier.t * Numeric.Constraint.t) option =
        match abbreviation_definition with
        | NumericConstraint (type_quantifier, numeric_constraint) -> Some (type_quantifier, numeric_constraint)
        | _                                                       -> None

      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "NumericConstraint"
    end


    class register_definition_selector (name : Identifier.t option) = object(self)
      inherit [t, Register.t] named_definition_selector name

      method select (definition : t) : Register.t option =
        match definition with
        | RegisterDefinition register_definition when self#matching_name register_definition.identifier -> Some register_definition
        | _                                                                                             -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Selector:Register"
    end


    class ignored_definition_selector = object
      inherit [t, unit] selector

      method select (definition : t) : unit option =
        match definition with
        | IgnoredDefinition -> Some ()
        | _                 -> None

      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "Selector:Ignored"
    end


    class top_level_type_constraint_definition_selector (name : Identifier.t option) = object(self)
      inherit [t, TopLevelTypeConstraint.t] named_definition_selector name

      method select (definition : t) : TopLevelTypeConstraint.t option =
        match definition with
        | TopLevelTypeConstraintDefinition top_level_type_constraint_definition when self#matching_name top_level_type_constraint_definition.identifier -> Some top_level_type_constraint_definition
        | _                                                                     -> None

      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "Selector:TopLevelTypeConstraint"
    end


    class value_definition_selector (name : Identifier.t option) = object(self)
      inherit [t, Value.t] named_definition_selector name

      method select (definition : t) : Value.t option =
        match definition with
        | ValueDefinition value_definition when self#matching_name value_definition.identifier -> Some value_definition
        | _                                                                                    -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Selector:Value"
    end


    class untranslated_definition_selector = object
      inherit [t, Untranslated.t] selector

      method select (definition : t) : Untranslated.t option =
        match definition with
        | UntranslatedDefinition untranslated_definition -> Some untranslated_definition
        | _                                              -> None


      method to_fexpr : FExpr.t =
        FExpr.mk_symbol "Selector:Untranslated"
    end


    class ['a, 'b] without_sail_selector (subselector : ('a, 'b) selector) = object
      inherit [Sail.sail_definition * 'a, 'b] selector

      method select (pair : Sail.sail_definition * 'a) : 'b option =
        let _, definition = pair
        in
        subselector#select definition

      method to_fexpr : FExpr.t =
        let positional =
          [ subselector#to_fexpr ]
        in
        FExpr.mk_application ~positional "Selector:WithoutSail"
    end


    class ['a, 'b] with_sail_selector (subselector : ('a, 'b) selector) = object
      inherit [Sail.sail_definition * 'a, Sail.sail_definition * 'b] selector

      method select (pair : Sail.sail_definition * 'a) : (Sail.sail_definition * 'b) option =
        let sail_definition, definition = pair
        in
        Option.map
          (subselector#select definition)
          ~f:(fun r -> (sail_definition, r))

      method to_fexpr : FExpr.t =
        let positional =
          [ subselector#to_fexpr ]
        in
        FExpr.mk_application ~positional "Selector:WithoutSail"
    end


    class function_definition_selector (name : Identifier.t option) = object(self)
      inherit [t, Function.t] named_definition_selector name

      method select (definition : t) : Function.t option =
        match definition with
        | FunctionDefinition function_definition when self#matching_name function_definition.function_name -> Some function_definition
        | _                                                                                                -> None

      method to_fexpr : FExpr.t =
        let keyword =
          self#fexpr_named_keywords
        in
        FExpr.mk_application ~keyword "Selector:Function"
    end
  end

  type ('a, 'b) selector = ('a, 'b) Selectors.selector

  (*
     Returns all definitions satisfying the selector.
  *)
  let select
      (selector    : ('a, 'b) selector)
      (definitions : 'a list          ) : 'b list
    =
    List.filter_map ~f:(fun definition -> selector#select definition) definitions

  let drop_sail_definitions (pairs : (Sail.sail_definition * 'a) list) : 'a list =
    List.map ~f:snd pairs

  let without_sail_definition (subselector : ('a, 'b) selector) : (Sail.sail_definition * 'a, 'b) selector =
    new Selectors.without_sail_selector subselector

  let with_sail_definition (subselector : ('a, 'b) selector) : (Sail.sail_definition * 'a, Sail.sail_definition * 'b) selector =
    new Selectors.with_sail_selector subselector

  let identity x = Some x

  let function_definition : (t, Function.t) selector =
    new Selectors.function_definition_selector None

  let function_definition_named (name : Identifier.t) : (t, Function.t) selector =
    new Selectors.function_definition_selector (Some name)

  (*
     of_kind is a selector that allows us to specify which "kind"
     of type we're interested in, such as enums, variants, records, etc.

     See the other selectors of_anything, of_enum, of_variant, of_record, etc.
  *)
  let type_definition (of_kind : (Type.t, 'a) selector) : (t, 'a) selector =
    new Selectors.type_definition_selector of_kind

  let of_anything =
    new Selectors.any_kind_selector None

  let of_anything_named (name : Identifier.t) =
    new Selectors.any_kind_selector (Some name)

  let of_enum : (Type.t, Type.Enum.t) selector =
    new Selectors.enum_kind_selector None

  let of_enum_named (name : Identifier.t) : (Type.t, Type.Enum.t) selector =
    new Selectors.enum_kind_selector (Some name)

  let of_variant : (Type.t, Type.Variant.t) selector =
    new Selectors.variant_kind_selector None

  let of_variant_named (name : Identifier.t) : (Type.t, Type.Variant.t) selector =
    new Selectors.variant_kind_selector (Some name)

  let of_sum : (Type.t, Type.Sum.t) selector =
    new Selectors.sum_kind_selector None

  let of_sum_named (name : Identifier.t) : (Type.t, Type.Sum.t) selector =
    new Selectors.sum_kind_selector (Some name)

  let of_record : (Type.t, Type.Record.t) selector  =
    new Selectors.record_kind_selector None

  let of_record_named (name : Identifier.t) : (Type.t, Type.Record.t) selector  =
    new Selectors.record_kind_selector (Some name)

  let of_abbreviation
      ?(named  : Identifier.t option                  )
      (of_type : 'a Selectors.abbreviation_subselector) : (Type.t, Identifier.t * 'a) selector
    =
    new Selectors.abbreviation_kind_selector named of_type

  let of_alias : (Type.Abbreviation.type_abbreviation, TypeQuantifier.t * AstType.t) selector =
    new Selectors.alias_abbreviation_subselector

  let of_numeric_expression : (Type.Abbreviation.type_abbreviation, TypeQuantifier.t * Numeric.Expression.t) selector =
    new Selectors.numeric_expression_abbreviation_subselector

  let of_numeric_constraint : (Type.Abbreviation.type_abbreviation, TypeQuantifier.t * Numeric.Constraint.t) selector =
    new Selectors.numeric_constraint_abbreviation_subselector

  let register_definition : (t, Register.t) selector =
    new Selectors.register_definition_selector None

  let register_definition_named (name : Identifier.t) : (t, Register.t) selector =
    new Selectors.register_definition_selector (Some name)

  let untranslated_definition : (t, Untranslated.t) selector =
    new Selectors.untranslated_definition_selector

  let ignored_definition : (t, unit) selector =
      new Selectors.ignored_definition_selector

  let top_level_type_constraint_definition =
    new Selectors.top_level_type_constraint_definition_selector None

  let top_level_type_constraint_definition_named (name : Identifier.t) : (t, TopLevelTypeConstraint.t) selector =
    new Selectors.top_level_type_constraint_definition_selector (Some name)

  let value_definition : (t, Value.t) selector =
    new Selectors.value_definition_selector None

  let value_definition_named (name : Identifier.t) : (t, Value.t) selector =
    new Selectors.value_definition_selector (Some name)
end


let to_fexpr (definition : t) =
  match definition with
  | TopLevelTypeConstraintDefinition definition -> TopLevelTypeConstraint.to_fexpr definition
  | FunctionDefinition definition               -> Function.to_fexpr definition
  | TypeDefinition definition                   -> Type.to_fexpr definition
  | RegisterDefinition definition               -> Register.to_fexpr definition
  | UntranslatedDefinition definition           -> Untranslated.to_fexpr definition
  | ValueDefinition definition                  -> Value.to_fexpr definition
  | IgnoredDefinition                           -> FExpr.mk_string "Def:Ignored"

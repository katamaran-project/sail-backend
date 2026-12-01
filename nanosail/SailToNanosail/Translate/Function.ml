open ExtBase

module Big_int = Nat_big_num

module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_defs
  include Libsail.Ast_util
  include Libsail.Anf
end

module TC        = TranslationContext
module Bindings  = Libsail.Ast_compare.Bindings

open Monads.Notations.Star(TC)


let sail_type_of_lvar
      (lvar : S.typ S.lvar)
      (loc  : S.l         ) : S.typ TC.t
  =
  match lvar with
  | Register t   -> TC.return t
  | Enum t       -> TC.return t
  | Local (_, t) -> TC.return t
  | Unbound _    -> TC.not_yet_implemented [%here] loc


(*
   If statements need to be translated to a match on boolean values.

     if condition then A else B

   becomes

     match condition {
       true => A,
       false => B
     }
*)
let create_if_statement
      ~(condition  : Ast.Statement.t)
      ~(when_true  : Ast.Statement.t)
      ~(when_false : Ast.Statement.t) : Ast.Statement.t TC.t
  =
  let* condition_variable =
    TC.generate_unique_identifier ()
  in
  let body_statement : Ast.Statement.t =
    Match begin
      MatchBool {
        condition = condition_variable;
        when_true;
        when_false
      }
    end
  in
  TC.return begin
    Ast.Statement.Let {
      binder                 = condition_variable;
      binding_statement_type = Bool;
      binding_statement      = condition;
      body_statement;
    }
  end


(*
   Translates a reference to an identifier that Sail considers local (Local in lvar).
   Sail also uses Local for references to top-level lets: those are translated
   as references to the top-level value (exp_val <type> <identifier> in muSail),
   unless a local variable of the same name is in scope (see TC.refers_to_top_level_value).
*)
let expression_of_local_identifier
    (sail_identifier : S.id            )
    (identifier      : Ast.Identifier.t)
    (typ             : Ast.Type.t      ) : Ast.Expression.t TC.t
  =
  let* refers_to_top_level_value = TC.refers_to_top_level_value sail_identifier identifier
  in
  if
    refers_to_top_level_value
  then
    TC.return @@ Ast.Expression.TopLevelValue (identifier, typ)
  else
    TC.return @@ Ast.Expression.Variable (identifier, typ)


(*
   Translates a read of the register with the given identifier and (Sail) type.
   A register that the configuration excludes (exclude-registers) is not in Reg:
   reading it yields an unconstrained value of its type instead.
*)
let statement_of_register_read
    (identifier : Ast.Identifier.t)
    (typ        : S.typ           ) : Ast.Statement.t TC.t
  =
  if
    Configuration.is_excluded_register (Ast.Identifier.to_string identifier)
  then
    let* typ' = Type.translate_type typ
    in
    TC.return @@ Ast.Statement.Unconstrained typ'
  else
    TC.return @@ Ast.Statement.ReadRegister identifier


let statement_of_lvar
    (sail_identifier : S.id                 )
    (identifier      : Ast.Identifier.t     )
    (lvar            : S.typ S.Ast_util.lvar)
    (location        : S.l                  ) : Ast.Statement.t TC.t
  =
  match lvar with
  | Local (_mutability, typ) -> begin
      let* typ' = Type.translate_type typ
      in
      let* expression = expression_of_local_identifier sail_identifier identifier typ'
      in
      TC.return @@ Ast.Statement.Expression expression
    end
  | Register typ -> statement_of_register_read identifier typ
  | Enum _       -> TC.not_yet_implemented [%here] location
  | Unbound _    -> TC.not_yet_implemented [%here] location


let translate_return_type (sail_type : Libsail.Ast.typ) : Ast.Type.t TC.t =
  let* translation = Type.translate_type sail_type
  in
  TC.return @@ Ast.Type.simplify translation


let translate_parameter_bindings (pattern : Libsail.Type_check.tannot S.pat) : (Ast.Identifier.t * Ast.Type.t) list TC.t =
  let rec translate
      (recurse : bool                           )
      (pattern : Libsail.Type_check.tannot S.pat) : (Ast.Identifier.t * Ast.Type.t) list TC.t
    =
    let S.P_aux (unwrapped_pattern, ((location, _annotation) as annotation)) = pattern
    in
    match unwrapped_pattern with
    | P_lit (L_aux (lit, _loc)) ->
      begin
        match lit with
        | L_unit     -> TC.return @@ [(Ast.Identifier.mk "()", Ast.Type.Unit)] (* todo rather ugly *)
        | L_true     -> TC.not_yet_implemented [%here] location
        | L_false    -> TC.not_yet_implemented [%here] location
        | L_num _    -> TC.not_yet_implemented [%here] location
        | L_hex _    -> TC.not_yet_implemented [%here] location
        | L_bin _    -> TC.not_yet_implemented [%here] location
        | L_string _ -> TC.not_yet_implemented [%here] location
        | L_real _   -> TC.not_yet_implemented [%here] location
      end
    | P_id id -> begin
        let* identifier = Identifier.translate_identifier [%here] id in
        let* typ = Type.translate_type @@ Libsail.Type_check.typ_of_annot annotation
        in
        TC.return [(identifier, Ast.Type.simplify typ)]
      end
    | P_tuple pats -> begin
        if
          recurse
        then
          let* pats' = TC.map ~f:(translate false) pats
          in
          TC.return @@ List.concat pats'
        else
          TC.not_yet_implemented [%here] location
      end
    | P_wild -> begin
        let* typ = Type.translate_type @@ Libsail.Type_check.typ_of_annot annotation
        and* id  = TC.generate_unique_identifier ~underscore:true ()
        in
        TC.return [(id, Ast.Type.simplify typ)]
      end
    | P_typ (_typ, pattern)       -> translate recurse pattern (* parameter is annotated with type, e.g., function foo(x : int) = { } *)
    | P_or (_, _)                 -> TC.not_yet_implemented [%here] location
    | P_not _                     -> TC.not_yet_implemented [%here] location
    | P_as (_, _)                 -> TC.not_yet_implemented [%here] location
    | P_var (_, _)                -> TC.not_yet_implemented [%here] location
    | P_app (_, _)                -> TC.not_yet_implemented [%here] location
    | P_vector _                  -> TC.not_yet_implemented [%here] location
    | P_vector_concat _           -> TC.not_yet_implemented [%here] location
    | P_vector_subrange (_, _, _) -> TC.not_yet_implemented [%here] location
    | P_list _                    -> TC.not_yet_implemented [%here] location
    | P_cons (_, _)               -> TC.not_yet_implemented [%here] location
    | P_string_append _           -> TC.not_yet_implemented [%here] location
    | P_struct (_, _, _)          -> TC.not_yet_implemented [%here] location
  in
  translate true pattern



type named_statement =
  {
    identifier : Ast.Identifier.t;
    typ        : Ast.Type.t;
    statement  : Ast.Statement.t;
  }


(*
   Flattens a list of lists of named statements in a list of statements.
   Checks that there are no name clashes.
*)
let flatten_named_statements (named_statements : named_statement list list) : named_statement list =
  let flattened : named_statement list =
    List.concat named_statements
  in
  let statement_names : Ast.Identifier.t list =
    List.map ~f:(fun s -> s.identifier) flattened
  in
  if
    List.contains_dup statement_names ~compare:Ast.Identifier.compare
  then
    failwith "BUG: two statements bear the same name"
  else
    flattened


(*
  Sail has only expressions, microSail makes the distinction between statements and expressions.
  Also, microSail statements can evaluate to a value, just like expressions do.

  Some Sail expressions need to be translated into microSail statements (e.g., reading from a register).

  This function returns a triple:

  - The first element, of type Ast.Expression.t, is the part of the Sail expression that fits in a microSail expression
  - The second element, of type Ast.Type.t, represents type of the first element
  - The third element, a list of "named statements" (i.e., triples of identifiers, types and statements), are the parts of the Sail expression
  that were translated into microSail statements. Since the evaluation result of a statement can be referred in the resulting microSail expression,
  we also name each statement.

  For example, a result

  (expr, t, [ns1; ns2])

  should be interpreted as

    let ns1.identifier : ns1.typ = ns1.statement in
    let ns2.identifier : ns2.typ = ns2.statement in
    expr

  with expr : t
 *)
(*
   The record type that a Sail type denotes, with its field types: for a record family at a width
   (struct S('m) = { value : bits(8 * 'm) } at 4), the indices [4] and the field types at them (bits(8 * 4)).
   Aliases of the record type are seen through. None if the type is not a record.
*)
let record_type_of_sail_type (typ : S.typ) : (Ast.Identifier.t * Ast.Numeric.Expression.t list * (Ast.Identifier.t * Ast.Type.t) list) option TC.t =
  let* translated_type =
    Type.translate_type typ
  in
  let lookup (record_type_identifier : Ast.Identifier.t) =
    TC.lookup_definition @@ Ast.Definition.Select.(type_definition @@ of_record_named record_type_identifier)
  in
  let numeric_argument (type_argument : Ast.TypeArgument.t) : Ast.Numeric.Expression.t option =
    match type_argument with
    | NumericExpression e -> Some e
    | Type _              -> None
    | Bool _              -> None
  in
  match Ast.Type.strip_aliases translated_type with
  | Record record_type_identifier -> begin
      let* record_definition = lookup record_type_identifier
      in
      TC.return @@ Some (record_type_identifier, [], record_definition.fields)
    end
  | Application (Record record_type_identifier, type_arguments) -> begin
      let* record_definition = lookup record_type_identifier
      in
      match Option.all @@ List.map ~f:numeric_argument type_arguments, Ast.Definition.Type.instantiate_types record_definition.type_quantifier type_arguments with
      | Some indices, Some instantiate_type -> begin
          let fields = List.map record_definition.fields ~f:(fun (field_identifier, field_type) -> (field_identifier, instantiate_type field_type))
          in
          TC.return @@ Some (record_type_identifier, indices, fields)
        end
      | None, Some _ | Some _, None | None, None -> TC.return None
    end
  | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Variant _
  | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> TC.return None


let rec expression_of_aval
    (location : S.l         )
    (value    : S.typ S.aval) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
  =
  let expression_of_tuple (elements : S.typ S.aval list) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t =
    if
      List.is_empty elements
    then
      TC.fail [%here] "Encountered empty tuple; should not occur"
    else begin
        let* translation_triples    = TC.map ~f:(expression_of_aval location) elements
        in
        let translation_expressions = List.map ~f:(fun (x, _, _) -> x) translation_triples
        and translation_types       = List.map ~f:(fun (_, x, _) -> x) translation_triples
        and translation_statements  = List.map ~f:(fun (_, _, x) -> x) translation_triples
        in
        (*
           A pair is muSail's bop.pair (ty.prod); a longer tuple is exp_tuple (ty.tuple), as its type says.
           (Longer tuples used to be nested pairs, of type ty.prod (ty.prod ...), which did not match ty.tuple.)
        *)
        let resulting_expression : Ast.Expression.t option =
          match translation_expressions with
          | []       -> None
          | [ x ]    -> Some x
          | [ x; y ] -> Some (Ast.Expression.BinaryOperation (Pair, x, y))
          | elements -> Some (Ast.Expression.Tuple elements)
        in
        let* expression_type =
          match translation_types with
          | []       -> TC.fail [%here] "should not occur"
          | [_]      -> TC.fail [%here] "should not occur"
          | _        -> TC.return @@ Ast.Type.Tuple translation_types
        in
        match resulting_expression with
        | Some resulting_expression -> TC.return (resulting_expression, expression_type, flatten_named_statements translation_statements)
        | None                      -> TC.fail [%here] "should not occur"
      end

  and expression_of_literal
        (literal : S.lit)
        (typ     : S.typ) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
    =
    let* typ' = Type.translate_type typ
    in
    match Literal.bits_of_literal literal with
    | Some bits when not (S.is_bit_typ typ) -> begin
        (*
           Bitvector literals used to be rewritten by Sail into vectors of bits.
           We produce the same translation as for such vectors (see expression_of_vector).
        *)
        let bit_expression (bit : bool) = Ast.Expression.Value (Ast.Value.Bit bit)
        in
        TC.return @@ (Ast.Expression.Bitvector (List.map ~f:bit_expression bits), typ', [])
      end
    | _ -> begin
        let* lit' = Literal.value_of_literal literal typ
        in
        TC.return @@ (Ast.Expression.Value lit', typ', [])
      end

  and expression_of_identifier
        (identifier : S.id                       )
        (lvar       : S.typ Libsail.Ast_util.lvar) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
    =
    let* id' = Identifier.translate_identifier [%here] identifier
    in
    match lvar with
    | Local (_, typ) -> begin
        let* typ' =
          Type.translate_type typ
        in
        let* expression =
          expression_of_local_identifier identifier id' typ'
        in
        TC.return (expression, typ', [])
      end
    | Register typ -> begin
        let* typ' = Type.translate_type typ
        in
        let* unique_id =
          let prefix = Printf.sprintf "reg_%s_" (Ast.Identifier.to_string id')
          in
          TC.generate_unique_identifier ~prefix ()
        in
        let* statement = statement_of_register_read id' typ
        in
        let named_statements : named_statement list =
          [
            {
              identifier = unique_id;
              typ        = typ';
              statement;
            }
          ]
        in
        TC.return (Ast.Expression.Variable (unique_id, typ'), typ', named_statements)
      end
    | Enum typ -> begin
        let* typ' = Type.translate_type typ
        in
        let* type_identifier =
          match typ' with
          Enum type_identifier -> TC.return type_identifier
          | _                  -> TC.fail [%here] "Expected enum type"
        in
        let enum_value =
          Ast.Expression.Enum { type_identifier; constructor_identifier = id' }
        in
        TC.return (enum_value, typ', [])
      end
    | Unbound _    -> TC.not_yet_implemented [%here] location

  and expression_of_list
        (list : S.typ S.aval list)
        (typ : S.typ             ) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
    =
    let* translation_triples = TC.map ~f:(expression_of_aval location) list
    and* typ'                = Type.translate_type typ
    in
    let translation_expressions, _, translation_statements =
      List.unzip3 translation_triples
    in
    TC.return (
        Ast.Expression.List translation_expressions,
        typ',
        flatten_named_statements translation_statements
      )

  and expression_of_record
        (bindings : S.typ S.aval Bindings.t)
        (typ      : S.typ                  ) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
    =
    (* Find out which record we're building: a record or a record family at a width (S(4)) *)
    let* record_type =
      record_type_of_sail_type typ
    in
    match record_type with
    | None -> TC.fail [%here] "Unexpected type"
    | Some (type_identifier', indices, fields) -> begin
        (*
           We know the record's name, we need the fields,
           more specifically, the order they are defined in
        *)
        let record_field_names =
          List.map ~f:fst fields
        in
        let* mapping, named_statements =
          translate_bindings location bindings
        in
        (*
           List of variables that contain the values
           for each of the record's fields
        *)
        let* field_value_identifiers =
          TC.map
            record_field_names
            ~f:(fun record_field_name -> begin
                  match Ast.Identifier.Map.find mapping record_field_name with
                  | Some value_identifier -> TC.return value_identifier
                  | None                  -> TC.fail [%here] "Field names in definition do not match those in literal"
                end)
        in
        let record =
          Ast.Expression.Record {
            type_identifier = type_identifier';
            indices;
            fields          = field_value_identifiers;
          }
        and record_type =
          match indices with
          | []     -> Ast.Type.Record type_identifier'
          | _ :: _ -> Ast.Type.Application (Ast.Type.Record type_identifier', List.map indices ~f:(fun index -> Ast.TypeArgument.NumericExpression index))
        in
        TC.return (record, record_type, named_statements)
      end

  and expression_of_vector
      (values : S.typ S.aval list)
      (typ    : S.typ            ) : (Ast.Expression.t * Ast.Type.t * named_statement list) TC.t
    =
    let* values', value_types', named_statements' =
      let* triples =
        TC.map ~f:(expression_of_aval location) values
      in
      let values' =
        List.map ~f:Tuple.Triple.first triples
      and types' =
        List.map ~f:Tuple.Triple.second triples
      and named_statements' =
        flatten_named_statements @@ List.map ~f:Tuple.Triple.third triples
      in
      TC.return (values', types', named_statements')
    in
    let* expression' =
      (* In Sail, bit is bitvector(1), so elements can also have the type bitvector(1) *)
      let is_bit (t : Ast.Type.t) : bool =
        let t = Ast.Type.simplify @@ Ast.Type.strip_aliases t
        in
        Ast.Type.equal t Ast.Type.Bit
        ||
        Ast.Type.equal t (Ast.Type.Bitvector (Ast.Numeric.Expression.Constant Z.one))
      in
      if
        List.for_all ~f:is_bit value_types'
      then
        TC.return @@ Ast.Expression.Bitvector values'
      else begin
        let element_types =
          String.concat ~sep:", " @@ List.map ~f:(fun t -> FExpr.to_string @@ Ast.Type.to_fexpr t) value_types'
        in
        TC.fail [%here] @@ Printf.sprintf "Elements of bit vector should all be bits; they were %s" element_types
      end
    in
    let* typ' =
      Type.translate_type typ
    in
    TC.return @@ (expression', typ', named_statements')

  in
  match value with
  | AV_tuple elements         -> expression_of_tuple elements
  | AV_lit (literal, typ)     -> expression_of_literal literal typ
  | AV_id (name, lvar)        -> expression_of_identifier (Sail.id_of_name name) lvar
  | AV_list (list, typ)       -> expression_of_list list typ
  | AV_record (bindings, typ) -> expression_of_record bindings typ
  | AV_vector (values, typ)   -> expression_of_vector values typ
  | AV_ref (_, _)             -> TC.not_yet_implemented [%here] location
  | AV_cval (_, _)            -> TC.not_yet_implemented [%here] location
  | AV_abstract (_, _)        -> TC.not_yet_implemented [%here] location
  | AV_undef _                -> TC.not_yet_implemented [%here] location


and translate_bindings
    (location : S.l                    )
    (bindings : S.typ S.aval Bindings.t) : (Ast.Identifier.t Ast.Identifier.Map.t * named_statement list) TC.t
  =
  let rec process_bindings
      (binding_pairs    : (S.id * S.typ S.aval) list           )
      (mapping          : Ast.Identifier.t Ast.Identifier.Map.t)
      (named_statements : named_statement list                 ) : (Ast.Identifier.t Ast.Identifier.Map.t * named_statement list) TC.t
    =
    match binding_pairs with
    | [] -> TC.return (mapping, named_statements)
    | (identifier, value) :: rest -> begin
        let* identifier' =
          Identifier.translate_identifier [%here] identifier
        and* value', value_type', extra_named_statements =
          expression_of_aval location value
        and* fresh_id =
          TC.generate_unique_identifier ()
        in
        let extra_named_statement : named_statement =
          {
            identifier = fresh_id;
            typ        = value_type';
            statement  = Ast.Statement.Expression value'
          }
        and updated_mapping =
          Ast.Identifier.Map.add_exn ~key:identifier' ~data:fresh_id mapping
        in
        let updated_named_statements =
          List.concat [ named_statements; extra_named_statements; [extra_named_statement] ]
        in
        process_bindings rest updated_mapping updated_named_statements
      end
  in
  let result =
    let initial_binding_pairs    = Bindings.to_list bindings
    and initial_mapping          = Ast.Identifier.Map.empty
    and initial_named_statements = []
    in
    process_bindings
      initial_binding_pairs
      initial_mapping
      initial_named_statements
  in
  result


let find_monomorphization
    (polymorphic_function_identifier : Ast.Identifier.t)
    (argument_types                  : Ast.Type.t list ) : Ast.Definition.Function.t option TC.t
  =
  let* polymorphic_function_definition =
    TC.lookup_definition_opt (Ast.Definition.Select.function_definition_named polymorphic_function_identifier)
  in
  match polymorphic_function_definition with
  | Some polymorphic_function_definition -> begin
      let has_required_parameter_types (function_definition : Ast.Definition.Function.t) : bool =
        let parameter_types = List.map ~f:snd function_definition.function_type.parameters
        in
        List.equal Ast.Type.equal argument_types parameter_types
      in
      TC.return begin
        List.find polymorphic_function_definition.monomorphs ~f:has_required_parameter_types
      end
    end
  | None -> TC.return None

(*
  Given a list of named statements (i.e., pairs of strings and statements)
  and a statement, generates nested let bindings for each of the named statements
  and puts statement in the center.

  For example, say
  - named_statements = [("a", s1), ("b", s2)]
  - statement        = stm

  This function then returns

    let a = s1 in
    let b = s2 in
    stm
 *)
let rec wrap_in_named_statements_context
      (named_statements : named_statement list)
      (statement        : Ast.Statement.t     ) : Ast.Statement.t
  =
  match named_statements with
  | { identifier = binder; typ = binding_statement_type; statement = binding_statement }::rest -> begin
      let body_statement = wrap_in_named_statements_context rest statement
      in
      Let {
          binder;
          binding_statement_type;
          binding_statement;
          body_statement;
        }
    end
  | []                -> statement


type with_destructured_record_data = {
  (* identifier of variable containing record *)
  record_identifier      : Ast.Identifier.t;

  (* name of the record type *)
  record_type_identifier : Ast.Identifier.t;

  (* the widths of a record family (struct S('m) at 4), [] for other records *)
  record_indices         : Ast.Numeric.Expression.t list;

  (* field names and types *)
  fields                 : (Ast.Identifier.t * Ast.Type.t) list;

  (* variables bound to each field *)
  binders                : Ast.Identifier.t list;
}

let with_destructured_record
      (location       : S.l                                              )
      (value          : S.typ S.aval                                     )
      (body_generator : with_destructured_record_data -> Ast.Statement.t TC.t) : Ast.Statement.t TC.t
  =
  match value with
  | AV_id (record_name, lvar) -> begin
      let sail_record_identifier = Sail.id_of_name record_name
      in
      let* record_identifier =
        Identifier.translate_identifier [%here] sail_record_identifier
      and* S.Typ_aux (t, _loc) =
        sail_type_of_lvar lvar location
      in
      let destructure (fallback_identifier : S.id option) =
        let* record_type =
          let* record_type = record_type_of_sail_type (S.Typ_aux (t, _loc))
          in
          match record_type, fallback_identifier with
          | Some _, _            -> TC.return record_type
          | None, None           -> TC.return None
          | None, Some identifier -> begin
              (* as before record families: the record named by the type *)
              let* record_type_identifier = Identifier.translate_identifier [%here] identifier
              in
              let* record_definition =
                TC.lookup_definition @@ Ast.Definition.Select.(type_definition @@ of_record_named record_type_identifier)
              in
              TC.return @@ Some (record_type_identifier, [], record_definition.fields)
            end
        in
        match record_type with
        | None -> TC.not_yet_implemented ~message:"not a record type" [%here] location
        | Some (record_type_identifier, record_indices, fields) -> begin
            let field_identifiers =
              List.map ~f:fst fields
            in
            let* binders =
              TC.map ~f:(fun x -> TC.generate_unique_identifier ~prefix:(Ast.Identifier.to_string x) ()) field_identifiers
            in
            let* body =
              body_generator {
                record_identifier;
                record_type_identifier;
                record_indices;
                fields;
                binders
              }
            in
            let* destructured_record =
              statement_of_lvar sail_record_identifier record_identifier lvar location
            in
            TC.return begin
              Ast.Statement.DestructureRecord {
                record_type_identifier;
                field_identifiers;
                binders;
                destructured_record;
                body
              }
            end
          end
      in
      match t with
      | Typ_id identifier    -> destructure (Some identifier)   (* also an alias of the record type, e.g., type regtype = Capability *)
      | Typ_app (_, _)       -> destructure None                (* a record family at a width, S(4) *)
      | Typ_internal_unknown -> TC.not_yet_implemented [%here] location
      | Typ_var _            -> TC.not_yet_implemented [%here] location
      | Typ_fn (_, _)        -> TC.not_yet_implemented [%here] location
      | Typ_bidir (_, _)     -> TC.not_yet_implemented [%here] location
      | Typ_tuple _          -> TC.not_yet_implemented [%here] location
      | Typ_exist (_, _, _)  -> TC.not_yet_implemented [%here] location
    end
  | AV_lit (_, _)      -> TC.not_yet_implemented [%here] location
  | AV_ref (_, _)      -> TC.not_yet_implemented [%here] location
  | AV_tuple _         -> TC.not_yet_implemented [%here] location
  | AV_list (_, _)     -> TC.not_yet_implemented [%here] location
  | AV_vector (_, _)   -> TC.not_yet_implemented [%here] location
  | AV_record (_, _)   -> TC.not_yet_implemented [%here] location
  | AV_cval (_, _)     -> TC.not_yet_implemented [%here] location
  | AV_abstract (_, _) -> TC.not_yet_implemented [%here] location
  | AV_undef _         -> TC.not_yet_implemented [%here] location


(*
   Whether a called function is the builtin early_return, to which Sail's early_return rewrite
   turns the returns that it cannot remove (see statement_of_application).
*)
let is_early_return (function_identifier : S.id) : bool =
  String.equal (Libsail.Ast_util.string_of_id function_identifier) "early_return"


(*
   Translate Sail expression to statements.

   The expression_type parameter is the type of the expression, if it is known.
   This seemingly useless parameter was introduced because

   * We translate Sail-calls to exit to muSail-failures.
   * muSail-failures expect a type, which we want to provide explicitly.
     (Originally this was translated as a wildcard so as to let Coq infer its value,
     but it was deemed necessary to make it explicit.)
   * The type information contained in the Sail-AST seems
     to insist that a call to exit always has type unit,
     even in contexts where other types are expected.
     For example, given the Sail code "if cond then 0 else exit(())",
     one would expect exit to be polymorphic and to return an int
     in this case, but this is contradicted by the information provided us by Sail.
     It seems that the Sail type checker understands exit
     and tolerates type inconsistencies.

   So, in order to generate the correct type, we must carry around
   the typing context ourselves.

   The reason expression_type is "S.typ option" instead of just "S.typ":
   it was once unclear what the expected types of a and b
   in a sequence "a; b; c" should be (they are unit, see statement_of_block).
*)
(*
   A branch in which Sail's flow typing fixes size variables, such as the then-branch of
   if width == 4 for width : int('n), with 'p == 8 * 'n among the function's constraints:
   Sail's type checker added 'n == 4 to the branch's environment, and its solver finds 'p == 32.
   The branch becomes a Specialize: its translation with each fixed variable replaced by its value,
   the variables in scope whose type mentions one (rebound with a cast in Rocq), and the branch's type.
   Only the size variables of the types of the variables in scope are considered (the solver is not
   free); a variable the enclosing environment already fixes is left alone.
*)
(*
   A width that is not a constant nor a size variable, such as bits(8 * ('p8_times_n / 8)) in read_ram,
   or bits(8 * 'n) where the signature has bits('p8_times_n) with 'p8_times_n == 8 * 'n, cannot be
   identified with the parameter's width by Rocq. When Sail's solver proves, under the constraints in
   the environment, that the width equals a size variable of the function's quantifier, the width is
   that variable. Sail's existential variables (named with a #) are not candidates.
*)
let rec normalise_widths
    (environment : Libsail.Type_check.Env.t)
    (typ         : S.typ                   ) : S.typ
  =
  let candidates : S.kid list =
    Libsail.Ast_compare.KBindings.bindings (Libsail.Type_check.Env.get_typ_vars environment)
    |> List.filter_map ~f:(fun (kid, kind) ->
        match kind with
        | S.K_int when not (String.contains (Libsail.Ast_util.string_of_kid kid) '#') -> Some kid
        | K_int | K_type | K_bool -> None
      )
  in
  let normalise_nexp (nexp : S.nexp) : S.nexp =
    let S.Nexp_aux (unwrapped_nexp, _) = nexp
    in
    (* a width whose value the solver finds unique is that value (bits(n - 1 + 1) after assert(n == 32)) *)
    match (try Libsail.Type_check.solve_unique environment nexp with _ -> None) with
    | Some value when not (match unwrapped_nexp with Nexp_constant _ -> true | _ -> false) -> Libsail.Ast_util.nconstant value
    | Some _ | None ->
    match unwrapped_nexp with
    | Nexp_constant _ | Nexp_var _ | Nexp_id _ -> nexp
    | Nexp_app _ | Nexp_times _ | Nexp_sum _ | Nexp_minus _ | Nexp_neg _ | Nexp_exp _ | Nexp_if _ -> begin
        let in_nexp = Libsail.Ast_util.tyvars_of_nexp nexp
        in
        (* only when every size variable of the width is a candidate, so that the solver has the constraints *)
        if
          Libsail.Ast_compare.KidSet.is_empty in_nexp
          || not (Libsail.Ast_compare.KidSet.for_all (fun kid -> List.mem candidates kid ~equal:(fun a b -> Libsail.Ast_compare.Kid.compare a b = 0)) in_nexp)
        then
          nexp
        else
          match
            List.find candidates ~f:(fun kid ->
                try Libsail.Type_check.prove __POS__ environment (Libsail.Ast_util.nc_eq nexp (Libsail.Ast_util.nvar kid))
                with _ -> false)
          with
          | Some kid -> Libsail.Ast_util.nvar kid
          | None     -> nexp
      end
  in
  let S.Typ_aux (unwrapped_typ, location) = typ
  in
  let normalise_argument (S.A_aux (argument, argument_location) : S.typ_arg) : S.typ_arg =
    match argument with
    | A_nexp nexp -> S.A_aux (A_nexp (normalise_nexp nexp), argument_location)
    | A_typ typ   -> S.A_aux (A_typ (normalise_widths environment typ), argument_location)
    | A_bool _    -> S.A_aux (argument, argument_location)
  in
  match unwrapped_typ with
  | Typ_app (S.Id_aux (Id ("atom" | "range" | "atom_bool" | "implicit" | "itself"), _), _) -> typ
  | Typ_app (identifier, arguments) -> S.Typ_aux (Typ_app (identifier, List.map ~f:normalise_argument arguments), location)
  | Typ_tuple types                 -> S.Typ_aux (Typ_tuple (List.map ~f:(normalise_widths environment) types), location)
  | Typ_internal_unknown | Typ_id _ | Typ_var _ | Typ_fn _ | Typ_bidir _ | Typ_exist _ -> typ


let specialise_branch
    ~(outer_environment : Libsail.Type_check.Env.t)
    ~(branch            : S.typ S.aexp            )
    ~(branch_type       : S.typ                   )
    (statement          : Ast.Statement.t         ) : Ast.Statement.t TC.t
  =
  let S.AE_aux (_, branch_annotation) = branch
  in
  let inner_environment = branch_annotation.env
  in
  (* the solver queries are limited to what the branch can change, see BranchConstraints *)
  let outer_constraints = Libsail.Type_check.Env.get_constraints outer_environment
  and inner_constraints = Libsail.Type_check.Env.get_constraints inner_environment
  in
  let added_constraints : S.n_constraint list =
    BranchConstraints.added_constraints ~outer:outer_constraints ~inner:inner_constraints
  and affected_size_variables : Libsail.Ast_compare.KidSet.t =
    BranchConstraints.affected_size_variables ~outer:outer_constraints ~inner:inner_constraints
  in
  let proves_false (environment : Libsail.Type_check.Env.t) : bool =
    try Libsail.Type_check.prove __POS__ environment Libsail.Ast_util.nc_false with _ -> false
  in
  (*
     A branch whose constraints Sail proves contradictory (if 32 >= 64 then ...) is dead: Sail typed its
     body under false, so it need not type-check in Rocq (a callee's hypothesis 32 = 8 * 8 would make
     type class search backtrack for a long time). It fails, as unreachable.
  *)
  if
    not (List.is_empty added_constraints) && proves_false inner_environment && not (proves_false outer_environment)
  then
    TC.recover
      begin
        let* result_type = Type.translate_type branch_type
        in
        TC.return @@ Ast.Statement.Fail (result_type, "unreachable: Sail's typing rules this branch out")
      end
      (fun _ -> TC.return statement)
  else
  let locals : (S.id * S.typ) list =
    List.map ~f:(fun (identifier, (_mutability, typ)) -> (identifier, typ)) @@ Bindings.bindings @@ Libsail.Type_check.Env.get_locals inner_environment
  in
  let outer_size_variables = Libsail.Type_check.Env.get_typ_vars outer_environment
  in
  let candidates : S.kid list =
    List.concat_map (("", branch_type) :: List.map locals ~f:(fun (identifier, typ) -> (Libsail.Ast_util.string_of_id identifier, typ))) ~f:(fun (_, typ) ->
        Libsail.Ast_compare.KidSet.elements @@ Libsail.Ast_util.tyvars_of_typ typ)
    |> List.dedup_and_sort ~compare:Libsail.Ast_compare.Kid.compare
    |> List.filter ~f:(fun kid ->
        match Libsail.Ast_compare.KBindings.find_opt kid outer_size_variables with
        | Some K_int                -> true
        | Some (K_type | K_bool) | None -> false
      )
  in
  let fixed : (S.kid * Z.t) list =
    List.filter candidates ~f:(fun kid -> Libsail.Ast_compare.KidSet.mem kid affected_size_variables)
    |> List.filter_map ~f:(fun kid ->
        match Libsail.Type_check.solve_unique outer_environment (Libsail.Ast_util.nvar kid) with
        | Some _ -> None
        | None   -> begin
            match Libsail.Type_check.solve_unique inner_environment (Libsail.Ast_util.nvar kid) with
            | Some value -> Some (kid, value)
            | None       -> None
          end
      )
  in
  (*
     The facts: the constraints Sail's flow typing added in the branch (if 'n <= 8 ...),
     over the candidate size variables only.
  *)
  let* facts : Ast.Numeric.Constraint.t list =
    let is_candidate (kid : S.kid) : bool =
      List.mem candidates kid ~equal:(fun kid kid' -> Libsail.Ast_compare.Kid.compare kid kid' = 0)
    in
    added_constraints
    |> List.concat_map ~f:TypeQuantifier.sail_conjuncts
    |> List.filter ~f:(fun numeric_constraint ->
        let kids = Libsail.Ast_compare.KidSet.elements @@ Libsail.Ast_util.tyvars_of_constraint numeric_constraint
        in
        not (List.is_empty kids) && List.for_all kids ~f:is_candidate
      )
    |> TypeQuantifier.translate_conjuncts ~environment:(Some inner_environment)
  in
  match fixed, facts with
  | [], [] -> TC.return statement
  | _, _ -> begin
      let equalities : (Ast.Identifier.t * Z.t) list =
        List.map fixed ~f:(fun (kid, value) -> (Identifier.translate_kind_identifier kid, value))
      in
      let body =
        Ast.Statement.substitute_numeric_expression_identifier (Ast.Numeric.size_variable_substitution equalities) statement
      in
      let free_variables = Ast.Statement.free_variables body
      in
      let mentions_fixed (typ : S.typ) : bool =
        List.exists fixed ~f:(fun (kid, _) -> Libsail.Ast_compare.KidSet.mem kid (Libsail.Ast_util.tyvars_of_typ typ))
      in
      let* rebinds : (Ast.Identifier.t * Ast.Type.t) list =
        TC.filter_map locals ~f:(fun (identifier, typ) ->
            if
              mentions_fixed typ
            then
              TC.recover
                begin
                  let* identifier' = Identifier.translate_identifier [%here] identifier
                  in
                  if
                    Ast.Identifier.Set.mem free_variables identifier'
                  then
                    let* typ' = Type.translate_type (normalise_widths outer_environment typ)
                    in
                    TC.return @@ Some (identifier', typ')
                  else
                    TC.return None
                end
                (fun _ -> TC.return None)
            else
              TC.return None
          )
      in
      TC.recover
        begin
          let* result_type = Type.translate_type branch_type
          in
          let facts =
            List.map facts ~f:(Ast.Numeric.Constraint.substitute_numeric_expression_identifier (Ast.Numeric.size_variable_substitution equalities))
          in
          TC.return @@ Ast.Statement.Specialize { equalities; facts; rebinds; result_type; body }
        end
        (fun _ -> TC.return statement)
    end


(* A loop, see statement_of_loop *)
type loop_kind =
  | Foreach of { loop_variable : S.id;
                 start         : S.typ S.aexp;
                 stop          : S.typ S.aexp;
                 step          : S.typ S.aexp;
                 increasing    : bool }
  | While   of S.typ S.aexp      (* while condition do body *)
  | Until   of S.typ S.aexp      (* repeat body until condition *)


(* The variables that a pattern (in ANF) binds *)
let rec pattern_identifiers (pattern : S.typ S.apat) : S.id list =
  let S.AP_aux (unwrapped_pattern, _) = pattern
  in
  match unwrapped_pattern with
  | AP_tuple patterns            -> List.concat_map ~f:pattern_identifiers patterns
  | AP_id (name, _)              -> [ Sail.id_of_name name ]
  | AP_global (_, _)             -> []
  | AP_app (_, pattern, _)       -> pattern_identifiers pattern
  | AP_cons (head, tail)         -> List.append (pattern_identifiers head) (pattern_identifiers tail)
  | AP_as (pattern, name, _)     -> Sail.id_of_name name :: pattern_identifiers pattern
  | AP_struct (fields, _)        -> List.concat_map ~f:(fun (_, pattern) -> pattern_identifiers pattern) fields
  | AP_vector_concat (parts, _)  -> List.concat_map ~f:(fun (_, pattern) -> pattern_identifiers pattern) parts
  | AP_nil _                     -> []
  | AP_wild _                    -> []


(*
   The local variables that a loop (its condition and body) uses without binding them (see statement_of_loop):
   each with its Sail type and whether the body assigns it, in order of first use.

     foreach (i from 0 to 7) if v[i] == bitone then count = count + 1

   uses v (read) and count (read and assigned); i is bound by the loop.
   References to top-level lets are Local in Sail's ANF too, and assignments to registers are AL_id:
   the caller filters them out.
*)
let free_loop_variables
    (bound_by_loop : S.id list        )
    (expressions   : S.typ S.aexp list) : (S.id * S.typ * bool) list
  =
  let module IdSet = Libsail.Ast_compare.IdSet
  in
  let rec of_aval (bound : IdSet.t) (value : S.typ S.aval) : (S.id * S.typ * bool) list =
    match value with
    | AV_lit (_, _)          -> []
    | AV_id (name, lvar)     -> begin
        let identifier = Sail.id_of_name name
        in
        match lvar with
        | Local (_, typ) when not (IdSet.mem identifier bound) -> [ (identifier, typ, false) ]
        | Local (_, _)                                         -> []
        | Register _                                           -> []
        | Enum _                                               -> []
        | Unbound _                                            -> []
      end
    | AV_abstract (_, _)     -> []
    | AV_ref (_, _)          -> []
    | AV_tuple values        -> List.concat_map ~f:(of_aval bound) values
    | AV_list (values, _)    -> List.concat_map ~f:(of_aval bound) values
    | AV_vector (values, _)  -> List.concat_map ~f:(of_aval bound) values
    | AV_record (fields, _)  -> List.concat_map ~f:(fun (_, value) -> of_aval bound value) (Bindings.bindings fields)
    | AV_cval (_, _)         -> []
    | AV_undef _             -> []
  and of_alexp (bound : IdSet.t) (target : S.typ S.alexp) : (S.id * S.typ * bool) list =
    match target with
    | AL_id (name, typ)
    | AL_addr (name, typ) -> begin
        let identifier = Sail.id_of_name name
        in
        if IdSet.mem identifier bound
        then []
        else [ (identifier, typ, true) ]
      end
    | AL_field (target, _) -> of_alexp bound target
  and of_case (bound : IdSet.t) ((pattern, guard, body, _) : S.typ S.apat * S.typ S.aexp * S.typ S.aexp * S.uannot) : (S.id * S.typ * bool) list =
    let bound = IdSet.union bound (IdSet.of_list (pattern_identifiers pattern))
    in
    List.append (of_aexp bound guard) (of_aexp bound body)
  and of_aexp (bound : IdSet.t) (expression : S.typ S.aexp) : (S.id * S.typ * bool) list =
    let S.AE_aux (unwrapped_expression, _) = expression
    in
    match unwrapped_expression with
    | AE_val value                                -> of_aval bound value
    | AE_app (_, values, _)                       -> List.concat_map ~f:(of_aval bound) values
    | AE_typ (expression, _)                      -> of_aexp bound expression
    | AE_assign (target, value)                   -> List.append (of_aexp bound value) (of_alexp bound target)
    | AE_let (_, name, _, value, body, _)         -> List.append (of_aexp bound value) (of_aexp (IdSet.add (Sail.id_of_name name) bound) body)
    | AE_block (statements, last, _)              -> List.concat_map ~f:(of_aexp bound) (List.append statements [ last ])
    | AE_return (value, _)                        -> of_aval bound value
    | AE_exit (value, _)                          -> of_aval bound value
    | AE_throw (value, _)                         -> of_aval bound value
    | AE_if (condition, when_true, when_false, _) -> List.concat [ of_aval bound condition; of_aexp bound when_true; of_aexp bound when_false ]
    | AE_field (value, _, _)                      -> of_aval bound value
    | AE_match (value, cases, _)                  -> List.append (of_aval bound value) (List.concat_map ~f:(of_case bound) cases)
    | AE_try (body, cases, _)                     -> List.append (of_aexp bound body) (List.concat_map ~f:(of_case bound) cases)
    | AE_struct_update (value, fields, _)         -> List.append (of_aval bound value) (List.concat_map ~f:(fun (_, value) -> of_aval bound value) (Bindings.bindings fields))
    | AE_for (name, start, stop, step, _, body)   -> List.concat [ of_aexp bound start; of_aexp bound stop; of_aexp bound step; of_aexp (IdSet.add (Sail.id_of_name name) bound) body ]
    | AE_loop (_, condition, body)                -> List.append (of_aexp bound condition) (of_aexp bound body)
    | AE_short_circuit (_, left, right)           -> List.append (of_aval bound left) (of_aexp bound right)
  in
  (* one entry per variable, in order of first use; assigned if any use assigns it *)
  let uses = List.concat_map ~f:(of_aexp (IdSet.of_list bound_by_loop)) expressions
  in
  List.fold uses ~init:[] ~f:(fun variables (identifier, typ, assigned) ->
      match List.find variables ~f:(fun (identifier', _, _) -> Libsail.Ast_compare.Id.compare identifier identifier' = 0) with
      | Some _ -> List.map variables ~f:(fun ((identifier', typ', assigned') as variable) ->
          if Libsail.Ast_compare.Id.compare identifier identifier' = 0
          then (identifier', typ', assigned' || assigned)
          else variable)
      | None   -> List.append variables [ (identifier, typ, assigned) ]
    )


let rec statement_of_aexp
    (expression_type : S.typ option)
    (expression      : S.typ S.aexp) : Ast.Statement.t TC.t
  =
  let S.AE_aux (unwrapped_expression, annotation) = expression
  in
  let location = annotation.loc
  in

  (*
     Translation of a match expression

        match <matched> {
          pattern1 => expression1,
          pattern2 => expression2,
          ...
        }
   *)
  (*
     A call to a bitfield setter with a register reference, as Sail generates for

       mstatus->MIE() = v

     namely

       _set_Mstatus_MIE(ref mstatus, v)

     where Sail defines the setter as

       function _set_Mstatus_MIE (r_ref, v) = { let r = __deref(r_ref); ( *r_ref) = _update_Mstatus_MIE(r, v) }

     muSail has no register references, but the register is known at the call, so the call is inlined:

       let r  = read_register mstatus in
       let r' = _update_Mstatus_MIE(r, v) in
       write_register mstatus r';
       ()

     Other functions that take a register reference are not supported.
  *)
  let statement_of_register_setter_call
      (setter_identifier   : S.id        )
      (register_identifier : S.id        )
      (register_type       : S.typ       )
      (value               : S.typ S.aval) : Ast.Statement.t TC.t
    =
    let setter_name = Libsail.Ast_util.string_of_id setter_identifier
    in
    match String.chop_prefix setter_name ~prefix:"_set_" with
    | None -> TC.not_yet_implemented ~message:("register reference passed to " ^ setter_name) [%here] location
    | Some field_path -> begin
        let update_identifier = Ast.Identifier.mk ("_update_" ^ field_path)
        in
        let* update_definition =
          TC.lookup_definition_opt (Ast.Definition.Select.function_definition_named update_identifier)
        in
        match update_definition with
        | None -> TC.not_yet_implemented ~message:("register reference passed to " ^ setter_name ^ ", whose update function is not translated") [%here] location
        | Some _ -> begin
            let* register_identifier' = Identifier.translate_identifier [%here] register_identifier
            and* register_type'       = Type.translate_type register_type
            and* value_expression, _value_type, value_named_statements = expression_of_aval location value
            in
            let* read_identifier    = TC.generate_unique_identifier ()
            and* updated_identifier = TC.generate_unique_identifier ()
            in
            let* read_statement = statement_of_register_read register_identifier' register_type
            in
            let write_statement : Ast.Statement.t =
              if
                Configuration.is_excluded_register (Ast.Identifier.to_string register_identifier')
              then
                (* The register is excluded by the configuration (exclude-registers): the value is not written anywhere *)
                Expression (Value Unit)
              else
                Seq (
                  WriteRegister { register_identifier = register_identifier'; written_value = updated_identifier },
                  Expression (Value Unit)
                )
            in
            let statement : Ast.Statement.t =
              Let {
                binder                 = read_identifier;
                binding_statement_type = register_type';
                binding_statement      = read_statement;
                body_statement         = Let {
                    binder                 = updated_identifier;
                    binding_statement_type = register_type';
                    binding_statement      = Call (update_identifier, [ Variable (read_identifier, register_type'); value_expression ]);
                    body_statement         = write_statement;
                  }
              }
            in
            TC.return @@ wrap_in_named_statements_context value_named_statements statement
          end
      end
  in

  (*
     A match with a single case whose pattern is a struct of variables and wildcards,

       match s { struct { foo = x, bar = _, qux = z } => body }

     always matches: it destructures the record, and binds x and z to its fields.
     Returns None for any other match.
  *)
  let statement_of_struct_match
      (matched : S.typ S.aval                                     )
      (cases   : (S.typ S.apat * S.typ S.aexp * S.typ S.aexp) list) : Ast.Statement.t TC.t option
    =
    let is_true (condition : S.typ S.aexp) : bool =
      match condition with
      | S.AE_aux (AE_val (AV_lit (S.L_aux (L_true, _), _)), _) -> true
      | _                                                      -> false
    in
    let field_binding (field_pattern : S.id * S.typ S.apat) : (S.id * S.Jib.name option) option =
      match field_pattern with
      | (field, S.AP_aux (AP_id (name, _), _)) -> Some (field, Some name)
      | (field, S.AP_aux (AP_wild _, _))       -> Some (field, None)
      | (_, _)                                 -> None
    in
    match cases with
    | [ (S.AP_aux (AP_struct (field_patterns, _), _), condition, body) ] when is_true condition -> begin
        match Option.all (List.map ~f:field_binding field_patterns) with
        | None                -> None
        | Some field_bindings -> Some begin
            with_destructured_record location matched @@ fun { fields; binders; _ } -> begin
              let* body =
                let bound = List.filter_map field_bindings ~f:(fun (_, name) -> Option.map ~f:Sail.id_of_name name)
                in
                TC.with_locals_in_scope bound @@ statement_of_aexp None body
              in
              TC.fold_left (List.rev field_bindings) ~init:body ~f:(fun body (field, name) ->
                  match name with
                  | None      -> TC.return body
                  | Some name -> begin
                      let* field = Identifier.translate_identifier [%here] field
                      and* name  = Identifier.translate_identifier [%here] (Sail.id_of_name name)
                      in
                      match List.findi fields ~f:(fun _ (field', _) -> Ast.Identifier.equal field field') with
                      | None -> TC.fail [%here] @@ Printf.sprintf "record has no field %s" (Ast.Identifier.to_string field)
                      | Some (index, (_, field_type)) -> begin
                          let binder = List.nth_exn binders index
                          in
                          TC.return @@ Ast.Statement.Let {
                            binder                 = name;
                            binding_statement_type = field_type;
                            binding_statement      = Expression (Variable (binder, field_type));
                            body_statement         = body;
                          }
                        end
                    end
                )
            end
          end
      end
    | _ -> None
  in

  let rec statement_of_match
      (matched     : S.typ S.aval                                     )
      (cases       : (S.typ S.apat * S.typ S.aexp * S.typ S.aexp) list)
      (output_type : S.typ                                            ) : Ast.Statement.t TC.t
    =
    match statement_of_struct_match matched cases with
    | Some statement -> statement
    | None ->
    let* matched_variable =
      TC.generate_unique_identifier ()
    and* output_type =
      Type.translate_type output_type
    and* cases_with_translated_bodies =
      let translate_case_body (pattern, condition, body) =
        let* translated_body = TC.with_locals_in_scope (pattern_identifiers pattern) @@ statement_of_aexp (Some output_type) body
        in
        TC.return (pattern, condition, translated_body)
      in
      TC.map ~f:translate_case_body cases
    and* matched, matched_variable_type =
      let* expression, expression_type, named_statements = expression_of_aval location matched
      in
      TC.return (wrap_in_named_statements_context named_statements @@ Ast.Statement.Expression expression, expression_type)
    in
    let* match_statement =
      Match.translate location matched_variable matched_variable_type cases_with_translated_bodies output_type
    in
    TC.return begin
      Ast.Statement.Let {
        binder                 = matched_variable;
        binding_statement_type = matched_variable_type;
        binding_statement      = matched;
        body_statement         = match_statement
      }
    end

  and statement_of_field_access
        (value            : S.typ S.aval)
        (field_identifier : S.id        )
        (_field_type      : S.typ       ) : Ast.Statement.t TC.t
    =
    let* field_identifier = Identifier.translate_identifier [%here] field_identifier
    in
    with_destructured_record location value @@
      fun { record_type_identifier; fields; binders; record_identifier = _; record_indices = _ } -> begin
        match List.find_index_of ~f:(fun field -> Ast.Identifier.equal field_identifier (fst field)) fields with
        | Some selected_field_index -> begin
            let expression =
              let binder        = List.nth_exn binders selected_field_index
              and variable_type  = snd @@ List.nth_exn fields selected_field_index
              in
              Ast.Expression.Variable (binder, variable_type)
            in
            TC.return @@ Ast.Statement.Expression expression
          end
        | None -> TC.fail [%here] @@ Printf.sprintf "Record %s should have field named %s" (Ast.Identifier.to_string record_type_identifier) (Ast.Identifier.to_string field_identifier)
      end

  and statement_of_value (value : S.typ S.aval) : Ast.Statement.t TC.t =
    let* expression, _expression_type, named_statements = expression_of_aval location value
    in
    TC.return @@ wrap_in_named_statements_context named_statements @@ Ast.Statement.Expression expression

  and statement_of_application
      (receiver_identifier : S.id             )
      (arguments           : S.typ S.aval list)
      (typ                 : S.typ            ) : Ast.Statement.t TC.t
    =
    let* receiver_identifier' = Identifier.translate_identifier [%here] receiver_identifier
    and* translated_arguments = TC.map ~f:(expression_of_aval location) arguments
    in
    let argument_expressions, argument_expression_types, unflattened_named_statements =
      List.unzip3 translated_arguments
    in
    let named_statements =
      flatten_named_statements unflattened_named_statements
    in
    let wrap =
      wrap_in_named_statements_context named_statements
    in
    let statement_of_binary_operation (operator : Ast.BinaryOperator.t) : Ast.Statement.t TC.t =
      match argument_expressions with
      | [x; y] -> TC.return @@ wrap @@ Ast.Statement.Expression (BinaryOperation (operator, x, y))
      | _      -> TC.fail [%here] "binary operation should have exactly two arguments"
    in

    let statement_of_unary_operation (operator : Ast.UnaryOperator.t) : Ast.Statement.t TC.t =
      match argument_expressions with
      | [x] -> TC.return @@ wrap @@ Ast.Statement.Expression (UnaryOperation (operator, x))
      | _   -> TC.fail [%here] "unary operation should have exactly one argument"
    in

    let statement_of_comparison (comparison : Ast.BinaryOperator.Comparison.t) : Ast.Statement.t TC.t =
      statement_of_binary_operation @@ StandardComparison comparison
    in

    (*
       Constructing a value of a union that is translated to a sum, e.g.,

         Some(x)

       becomes an injection into the sum (exp_inl x).
       The type of the other side of the sum is taken from the type of the constructed value.
    *)
    let statement_of_injection
        (sum_definition : Ast.Definition.Type.Sum.t)
        (side           : Ast.SumSide.t            ) : Ast.Statement.t TC.t
      =
      let* translated_type = Type.translate_type typ
      in
      match translated_type, argument_expressions with
      | Sum (left_type, right_type), [ value ] -> begin
          TC.return @@ wrap @@ Ast.Statement.Expression (Injection { side; left_type; right_type; value })
        end
      | Sum (_, _), _ -> TC.fail [%here] "Should not happen: constructor fields are packed into one value"
      | _, _ -> begin
          let message =
            Printf.sprintf
              "expected constructor %s to produce a value of a sum type, got %s instead"
              (Ast.Identifier.to_string (Ast.Definition.Type.Sum.constructor sum_definition side).constructor_identifier)
              (Ast.Type.to_string translated_type)
          in
          TC.fail [%here] message
        end
    in

    let statement_of_function_call () =
      (*
        Sail translates the construction of a variant type to a function call.

          union Foo {
            Bar : unit
          }

          let x = Bar ()

        Here, Bar () is represented by a call to a function named Bar.

        In muSail, the construction of a variant type is a special expression exp_union.

        The code below checks if a function call is actually a variant constructor,
        and translates it to a specialized expression.
      *)
      let* variant_construction : (Ast.Identifier.t * Ast.Identifier.t) option =
        let* union_instances = TC.union_instances
        in
        if
          UnionInstances.is_constructor_of_specialised_union union_instances receiver_identifier'
        then begin
          (*
             A constructor of a union with type parameters: the type of the constructed value
             determines which monomorphic copy of the union is constructed (see UnionInstances).
          *)
          let* constructed_type = Type.translate_type typ
          in
          match Ast.Type.strip_family @@ Ast.Type.strip_aliases constructed_type with
          | Variant instance_identifier -> begin
              let constructor_identifier = UnionInstances.constructor_in union_instances instance_identifier receiver_identifier'
              in
              TC.return @@ Some (instance_identifier, constructor_identifier)
            end
          | Int _ | Bool | String | Bit | List _ | Unit | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Record _
          | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> begin
              let message =
                Printf.sprintf "expected constructor %s to produce a value of a union, got %s instead"
                  (Ast.Identifier.to_string receiver_identifier')
                  (Ast.Type.to_string constructed_type)
              in
              TC.fail [%here] message
            end
        end
        else begin
          let* variant_definition =
            TC.lookup_variant_by_constructor receiver_identifier'
          in
          TC.return @@ Option.map variant_definition ~f:(fun (variant_definition : Ast.Definition.Type.Variant.t) -> (variant_definition.identifier, receiver_identifier'))
        end
      in
      match variant_construction with
      | Some (variant_identifier, constructor_identifier) -> begin
          (*
             We identified receiver_identifier as a constructor for a variant.
             Function call needs to be translated to variant value construction.
          *)
          match argument_expressions with
          | [argument] -> begin
              (*
                 A variant value can take 0+ fields. All these fields are packed into a single value, stored in <argument>.

                   ()        : unit
                   x         : x
                   (x, y)    : Pair(x, y)
                   (x, y, z) : Tuple [x; y; z]

                 flatten_fields extracts the different arguments from these potentially nested pairs.
                 We probably do not deal correctly with the case that one of the fields is an actual pair.

                 todo check why we don't work with tuples instead of nested pairs
              *)
              let rec flatten_fields (expression : Ast.Expression.t) =
                match expression with
                | Value Unit                   -> []
                | Tuple elements               -> elements
                | BinaryOperation (Pair, x, y) -> List.concat [flatten_fields x; flatten_fields y]
                | _                            -> [expression]
              in
              let fields =
                flatten_fields argument
              in
              let variant : Ast.Expression.t =
                Variant {
                  type_identifier        = variant_identifier;
                  constructor_identifier = constructor_identifier;
                  fields                 = fields;
                }
              in
              TC.return @@ wrap @@ Ast.Statement.Expression variant
            end
          | _ -> TC.fail [%here] "Should not happen: variant fields are packed into one value"
        end
      | None -> begin
          (* Function call does not refer to variant constructor *)
          let log_encounter_with_call_to_polymorphic_function (called_function_type_constraint : Ast.Definition.TopLevelTypeConstraint.t) : unit TC.t
            =
            let message = lazy begin
              PP.vertical [
                PP.format "Call to polymorphic function detected";
                PP.description_list [
                  (
                    PP.string "Function name",
                    PP.string @@ Ast.Identifier.to_string receiver_identifier'
                  );
                  (
                    PP.string "Location",
                    PP.string @@ StringOf.Sail.location location
                  );
                  (
                    PP.string "Type quantifier",
                    FExpr.pp @@ Ast.TypeQuantifier.to_fexpr called_function_type_constraint.type_quantifier
                  );
                  (
                    PP.string "Parameter types",
                    FExpr.pp @@ Ast.Type.to_fexpr called_function_type_constraint.typ
                  );
                  (
                    PP.string "Argument types",
                    PP.indent begin
                      PP.numbered_list begin
                        List.map ~f:(FExpr.pp <. Ast.Type.to_fexpr) argument_expression_types
                      end
                    end
                  );
                ]
              ]
            end
            in
            TC.log [%here] Logging.warning message

          and log_no_type_constraint_found () =
            let message = lazy begin
              PP.format "Could not determine whether function %s is polymorphic: no corresponding function definition found" (Ast.Identifier.to_string receiver_identifier')
            end
            in
            TC.log [%here] Logging.warning message
          in

          let statement_of_polymorphic_function_call (called_function_type_constraint : Ast.Definition.TopLevelTypeConstraint.t) : Ast.Statement.t TC.t =
            (* store combination of argument types *)
            let* () = TC.register_polymorphic_function_call_type_arguments receiver_identifier' argument_expression_types
            in
            let* monomorph : Ast.Definition.Function.t option =
              find_monomorphization receiver_identifier' argument_expression_types
            in
            match monomorph with
            | Some monomorph -> begin
                (* Monomorph with matching parameter types found *)
                TC.return @@ wrap @@ Call (monomorph.function_name, argument_expressions)
              end
            | None -> begin
                (* No monomorph found, generate call to polymorphic function *)
                let* () = log_encounter_with_call_to_polymorphic_function called_function_type_constraint
                in
                TC.return @@ wrap @@ Call (receiver_identifier', argument_expressions)
              end
          in

          let call_statement : Ast.Statement.t =
            Call (receiver_identifier', argument_expressions)
          in
          (* Look up information about the called function; we need to determine whether it is polymorphic *)
          let* called_function_type_constraint =
            TC.lookup_definition_opt (Ast.Definition.Select.top_level_type_constraint_definition_named receiver_identifier')
          in
          match called_function_type_constraint with
          | Some called_function_type_constraint -> begin
              if
                called_function_type_constraint.polymorphic
              then
                (* called function turned out to be polymorphic *)
                statement_of_polymorphic_function_call called_function_type_constraint
              else
                (* Called function turned out NOT to be polymorphic; no action required *)
                TC.return @@ wrap call_statement
            end
          | None -> begin
              let* () = log_no_type_constraint_found ()
              in
              TC.return @@ wrap call_statement
            end
        end
    in

    (*
       A call to a function that the configuration excludes (exclude-functions-as-no-op and the like):
       the arguments are computed, and the call is replaced as the configuration says.
    *)
    let statement_of_excluded_function_call (exclusion : Configuration.FunctionExclusion.t) : Ast.Statement.t TC.t =
      let receiver_name = Libsail.Ast_util.string_of_id receiver_identifier
      in
      let* result_type = translate_return_type typ
      in
      match exclusion with
      | NoOp -> begin
          match Ast.Type.strip_aliases result_type with
          | Unit -> TC.return @@ wrap @@ Ast.Statement.Expression (Value Unit)
          | Int _ | Bool | String | Bit | List _ | Enum _ | Bitvector _ | Tuple _ | Sum (_, _) | Record _ | Variant _
          | Application (_, _) | Alias (_, _) | Range (_, _) | Function _ | TypeVariable _ | Nat | Vector (_, _) | Implicit _ -> begin
              let message =
                Printf.sprintf
                  "%s is excluded by %s, but this call to it has type %s instead of unit"
                  receiver_name
                  (Configuration.FunctionExclusion.configuration_name exclusion)
                  (Ast.Type.to_string result_type)
              in
              TC.fail [%here] message
            end
        end
      | Failure -> begin
          let message =
            Printf.sprintf "%s is excluded by the configuration" receiver_name
          in
          TC.return @@ wrap @@ Ast.Statement.Fail (result_type, message)
        end
      | Unconstrained -> TC.return @@ wrap @@ Ast.Statement.Unconstrained result_type
      | Value value -> begin
          (* replace_calls_by_values replaces these calls before the ANF conversion; this one could not be replaced *)
          let message =
            Printf.sprintf
              "%s is excluded by %s, but its replacement %s does not parse, or does not type-check at the type of this call, %s"
              receiver_name
              (Configuration.FunctionExclusion.configuration_name exclusion)
              value
              (Ast.Type.to_string result_type)
          in
          TC.fail [%here] message
        end
    in

    (*
       Sail's early_return rewrite (see sail_plugin/Rewrites.ml) removes the returns after which
       nothing else runs, and turns each remaining return into a call to the builtin early_return,
       which it declares as an extern; SailRewrites.EarlyReturns removes most of the others.
       A call that is left, such as a return inside a loop,

         foreach (i from 0 to ('n - 1)) { if x[i] == b then return Some(i) };

       becomes a Throw of the channel EarlyReturn f (f the function being translated), which
       Exceptions.resolve_early_returns replaces once f and the helpers of its loops are translated.
    *)
    let statement_of_early_return () : Ast.Statement.t TC.t =
      let* enclosing_function = TC.enclosing_function
      and* statement_type     = translate_return_type typ
      in
      match enclosing_function, argument_expressions, argument_expression_types with
      | Some function_identifier, [ value ], [ value_type ] -> begin
          TC.return @@ wrap @@ Ast.Statement.Throw {
            value;
            typ            = statement_type;
            exception_type = value_type;
            channel        = EarlyReturn function_identifier;
          }
        end
      | None, _, _ -> TC.not_yet_implemented ~message:"early return outside of a function" [%here] location
      | Some _, _, _ -> TC.fail [%here] "early_return should have exactly one argument"
    in
    if is_early_return receiver_identifier
    then statement_of_early_return ()
    else
    match Configuration.function_exclusion (Libsail.Ast_util.string_of_id receiver_identifier) with
    | Some exclusion -> statement_of_excluded_function_call exclusion
    | None ->
    match Ast.Identifier.to_string receiver_identifier' with
    | "sail_cons" -> statement_of_binary_operation Cons
    | "add_atom"  -> statement_of_binary_operation Plus
    | "sub_atom"  -> statement_of_binary_operation Minus
    | "mult_atom" -> statement_of_binary_operation Times
    | "negate_atom"                                                  (* Since Sail 0.20, -1 is parsed as negate_atom(1) *)
    | "negate_int" -> statement_of_unary_operation Neg
    | "lt_int"    -> statement_of_comparison LessThan
    | "lteq_int"  -> statement_of_comparison LessThanOrEqualTo
    | "gt_int"    -> statement_of_comparison GreaterThan
    | "gteq_int"  -> statement_of_comparison GreaterThanOrEqualTo
    | "eq_int"    -> statement_of_binary_operation EqualTo
    | "neq_int"   -> statement_of_binary_operation NotEqualTo
    | _           -> begin
        let* sum_constructor = TC.lookup_sum_by_constructor receiver_identifier'
        in
        match sum_constructor with
        | Some (sum_definition, side) -> statement_of_injection sum_definition side
        | None                        -> statement_of_function_call ()
      end

  and statement_of_let
        (_mutability     : Libsail.Ast_util.mut)
        (identifier      : S.id                )
        (expression_type : S.typ               )
        (expression      : S.typ S.aexp        )
        (body            : S.typ S.aexp        )
        (body_type       : S.typ               ) : Ast.Statement.t TC.t
    =
    let expression_type = normalise_widths annotation.env expression_type
    in
    let* binder                 = Identifier.translate_identifier [%here] identifier
    and* binding_statement_type = Type.translate_type expression_type
    and* binding_statement      = statement_of_aexp (Some expression_type) expression
    and* body_statement         = TC.with_locals_in_scope [ identifier ] @@ statement_of_aexp (Some body_type) body
    in
    let translation : Ast.Statement.t =
      Let {
        binder;
        binding_statement_type;
        binding_statement;
        body_statement;
      }
    in
    TC.return translation

  and statement_of_if
        (condition   : S.typ S.aval)
        (then_clause : S.typ S.aexp)
        (else_clause : S.typ S.aexp)
        (output_type : S.typ       ) : Ast.Statement.t TC.t
    =
    let* (condition, condition_named_statements) =
      let* condition_expression, _condition_expression_type, named_statements = expression_of_aval location condition
      in
      TC.return (Ast.Statement.Expression condition_expression, named_statements)
    and* when_true =
      let* when_true = statement_of_aexp (Some output_type) then_clause
      in
      specialise_branch ~outer_environment:annotation.env ~branch:then_clause ~branch_type:output_type when_true
    and* when_false =
      let* when_false = statement_of_aexp (Some output_type) else_clause
      in
      specialise_branch ~outer_environment:annotation.env ~branch:else_clause ~branch_type:output_type when_false
    and* condition_variable =
      TC.generate_unique_identifier ()
    in
    let match_pattern =
      Ast.Statement.MatchBool {
        condition = condition_variable;
        when_true;
        when_false
      }
    in
    TC.return begin
      wrap_in_named_statements_context condition_named_statements begin
        Ast.Statement.Let {
          binder                 = condition_variable;
          binding_statement_type = Ast.Type.Bool;
          binding_statement      = condition;
          body_statement         = Ast.Statement.Match match_pattern;
        }
      end
    end

  and statement_of_block
        (statements          : S.typ S.aexp list)
        (last_statement      : S.typ S.aexp     )
        (last_statement_type : S.typ            ) : Ast.Statement.t TC.t
    =
    let* translated_statements =
      (*
         In a block "a; b; c", a and b have type unit: Sail's type checker
         checks every statement of a block but the last against unit.
         Passing it on matters for exit, see statement_of_exit.
      *)
      let* all_but_last =
        TC.map ~f:(statement_of_aexp (Some Libsail.Ast_util.unit_typ)) statements
      and* last =
        statement_of_aexp (Some last_statement_type) last_statement
      in
      TC.return @@ List.concat [all_but_last; [last]]
    in
    TC.return @@ Ast.Statement.make_sequence translated_statements

  and statement_of_struct_update
        (aval     : S.typ S.aval           )
        (bindings : S.typ S.aval Bindings.t)
        (_typ     : S.typ                  ) : Ast.Statement.t TC.t
    =
    (*
      Processes single assignment to field
      - pair: contains information pertaining to the field update
      - acc : data structure in which to accumulate the translated information
    *)
    let process_binding
        (acc  : Ast.Identifier.t Ast.Identifier.Map.t * named_statement list)
        (pair : S.id * S.typ S.aval                                         ) : (Ast.Identifier.t Ast.Identifier.Map.t * named_statement list) TC.t
      =
      let field_map       , named_statements = acc
      and field_identifier, value            = pair
      in
      let* field_identifier =
        Identifier.translate_identifier [%here] field_identifier
      in
      (* Generate fresh name for variable that will be assigned the value of the field *)
      let* binder =
        TC.generate_unique_identifier ~prefix:("updated_" ^ (Ast.Identifier.to_string field_identifier)) ()
      in
      (* Convert assigned expression to statement *)
      let* (field_type, named_statement) =
        let* expression, expression_type, named_statements = expression_of_aval location value
        in
        TC.return @@ (expression_type, wrap_in_named_statements_context named_statements (Ast.Statement.Expression expression))
      in
      let named_statements' : named_statement list =
        {
          identifier = binder;
          typ        = field_type;
          statement  = named_statement
        }  :: named_statements
      in
      let field_map' =
        Map.overwrite ~key:field_identifier ~data:binder field_map
      in
      TC.return @@ (field_map', named_statements')
    in
    with_destructured_record location aval @@ fun { record_type_identifier; record_indices; fields; binders; _ } -> begin
      let field_identifiers = List.map ~f:fst fields
      in
      let* field_map, named_statements =
        let initial_field_map : Ast.Identifier.t Ast.Identifier.Map.t =
          Ast.Identifier.Map.of_alist_exn @@ List.zip_exn field_identifiers binders
        in
        TC.fold_left ~f:process_binding ~init:(initial_field_map, []) (Bindings.bindings bindings)
      in
      let record_expression : Ast.Expression.t =
        let type_identifier =
          record_type_identifier
        and fields =
          List.map field_identifiers ~f:(Map.find_exn field_map)
        in
        Record { type_identifier; indices = record_indices; fields }
      in
      TC.return @@ wrap_in_named_statements_context named_statements (Expression record_expression)
    end

  and statement_of_assignment
        (lhs : S.typ S.alexp)
        (rhs : S.typ S.aexp ) : Ast.Statement.t TC.t
    =
    match lhs with
    | AL_id (id, lhs_type) -> begin
        let* id_in_lhs = Identifier.translate_identifier [%here] @@ Sail.id_of_name id
        in
        let* is_register = TC.is_register id_in_lhs
        in
        if
          Configuration.is_excluded_register (Ast.Identifier.to_string id_in_lhs)
        then begin
          (*
             The register is excluded by the configuration (exclude-registers):
             the written value is computed, but not written anywhere.

               r1 = expr

             becomes

               let x : τ = expr in ()

             The let's type fixes the implicit widths of a size-polymorphic call in expr.
          *)
          let* rhs_identifier = TC.generate_unique_identifier ()
          and* translated_rhs = statement_of_aexp None rhs
          and* rhs_type       = Type.translate_type lhs_type
          in
          TC.return @@ Ast.Statement.Let {
            binder                 = rhs_identifier;
            binding_statement_type = rhs_type;
            binding_statement      = translated_rhs;
            body_statement         = Expression (Value Unit);
          }
        end
        else if is_register
        then begin
          (*
               r1 = expr

             becomes

               (
                 let x = expr
                 in
                 r1 = x
               );
               ()

             This is necessary for the following reasons:
             - Sail does not make the distinction between expressions and statements, whereas muSail does.
               We first need to evaluate expr, store it in a variable, and then assign its value to the register.
             - In Sail, the type of assignment is unit, but not in muSail.
               Adding an explicit unit keeps the types the same.
          *)
          let* rhs_identifier = TC.generate_unique_identifier ()
          and* translated_rhs = statement_of_aexp None rhs (* todo determine type *)
          and* rhs_type       = Type.translate_type lhs_type;
          in
          let write_register_translation : Ast.Statement.t =
            Let {
              binder                 = rhs_identifier;
              binding_statement_type = rhs_type;
              binding_statement      = translated_rhs;
              body_statement         = WriteRegister { register_identifier = id_in_lhs; written_value = rhs_identifier }
            }
          in
          TC.return begin
            Ast.Statement.Seq (
              write_register_translation,
              Expression (Value Unit)
            )
          end
        end
        else begin
          (*
               x = expr

             where x is a mutable local variable (var x = ...) becomes

               stm_assign "x" expr;
               ()

             muSail's local variables are mutable: stm_assign updates the variable bound by the enclosing stm_let.
             As for registers, the explicit unit keeps Sail's type of the assignment (stm_assign's value is the assigned value).
          *)
          let* translated_rhs = statement_of_aexp None rhs
          in
          TC.return begin
            Ast.Statement.Seq (
              AssignVariable { variable_identifier = id_in_lhs; assigned_value = translated_rhs },
              Expression (Value Unit)
            )
          end
        end
      end
    | AL_addr (_, _)  -> TC.not_yet_implemented [%here] location
    | AL_field (_, _) -> TC.not_yet_implemented [%here] location

  and statement_of_short_circuit
        (logical_operator : S.sc_op     )
        (lhs              : S.typ S.aval)
        (rhs              : S.typ S.aexp) : Ast.Statement.t TC.t
    =
    let* lhs_expression, _lhs_expression_type, lhs_named_statements = expression_of_aval location lhs
    and* rhs_statement = statement_of_aexp None rhs  (* todo construct bool type to pass along to statement_of_aexp *)
    in
    let lhs_expr_as_statement : Ast.Statement.t =
      Expression lhs_expression
    in
    let* if_statement =
      match logical_operator with
      | Libsail.Anf.SC_and -> begin
          (*
            Translate

              x && y

            to

              if ( x ) { y } else { false }
          *)
          let condition  = lhs_expr_as_statement
          and when_true  = rhs_statement
          and when_false = Ast.(Statement.Expression (Value (Bool false)))
          in
          create_if_statement ~condition ~when_true ~when_false
        end
      | Libsail.Anf.SC_or -> begin
          (*
            Translate

              x || y

            to

              if ( x ) { true } else { y }
          *)
          let condition  : Ast.Statement.t = lhs_expr_as_statement
          and when_true  : Ast.Statement.t = Expression (Value (Bool true))
          and when_false : Ast.Statement.t = rhs_statement
          in
          create_if_statement ~condition ~when_true ~when_false
        end
    in
    TC.return @@ wrap_in_named_statements_context lhs_named_statements if_statement

  and statement_of_cast
        (expression  : S.typ S.aexp)
        (target_type : S.typ       ) : Ast.Statement.t TC.t
    =
    let* translated_expression = statement_of_aexp (Some target_type) expression
    and* translated_type       = Type.translate_type target_type
    in
    TC.return @@ Ast.Statement.Cast (translated_expression, translated_type)

  (*
     throw v becomes a Throw node, which SailToNanosail.Exceptions replaces
     by a raised value (exp_inr v) or a failure.
  *)
  and statement_of_throw
        (aval : Libsail.Ast.typ Libsail.Anf.aval)
        (typ  : Libsail.Ast.typ                 ) : Ast.Statement.t TC.t
    =
    let* translated_type                         = Type.translate_type typ
    and* value, exception_type, named_statements = expression_of_aval location aval
    in
    TC.return begin
      wrap_in_named_statements_context named_statements begin
        Ast.Statement.Throw { value; typ = translated_type; exception_type; channel = SailException }
      end
    end

  (*
     try { body } catch { handlers } becomes a Try node, which SailToNanosail.Exceptions replaces.
     The handler is the translation of

       match exception { handlers, e => throw e }

     where the last case, the rethrow, is added unless a handler already matches every exception.
     The node records which constructors the handlers may catch: those their patterns name,
     or all of them if a handler matches every exception and does not just rethrow it.
  *)
  and statement_of_try
        (body       : S.typ S.aexp)
        (handlers   : (S.typ S.apat * S.typ S.aexp * S.typ S.aexp * S.uannot) list)
        (sail_type  : S.typ       ) : Ast.Statement.t TC.t
    =
    let result_sail_type : S.typ =
      Option.value expression_type ~default:sail_type
    and exception_sail_type : S.typ =
      Libsail.Ast_util.exc_typ
    in
    let* exception_binder =
      let* generated = TC.generate_unique_identifier ~prefix:"exception" ()
      in
      Identifier.translate_identifier [%here] @@ Libsail.Ast_util.mk_id @@ Ast.Identifier.to_string generated
    in
    let exception_name : Libsail.Jib.name =
      Libsail.Jib.Name (Libsail.Ast_util.mk_id @@ Ast.Identifier.to_string exception_binder, 0)
    in
    let rec matches_everything (pattern : S.typ S.apat) : bool =
      let S.AP_aux (unwrapped_pattern, _) = pattern
      in
      match unwrapped_pattern with
      | AP_id (_, _)                  -> true
      | AP_wild _                     -> true
      | AP_as (pattern, _, _)         -> matches_everything pattern
      | AP_tuple _                    -> false
      | AP_global (_, _)              -> false
      | AP_app (_, _, _)              -> false
      | AP_cons (_, _)                -> false
      | AP_struct (_, _)              -> false
      | AP_vector_concat (_, _)       -> false
      | AP_nil _                      -> false
    in
    (* e => throw e *)
    let is_rethrow ((pattern, _guard, handler_body, _) : S.typ S.apat * S.typ S.aexp * S.typ S.aexp * S.uannot) : bool =
      let S.AP_aux (unwrapped_pattern, _) = pattern
      and S.AE_aux (unwrapped_body, _)    = handler_body
      in
      match unwrapped_pattern, unwrapped_body with
      | AP_id (bound, _), AE_throw (AV_id (thrown, _), _) -> Libsail.Jib_util.Name.compare bound thrown = 0
      | _, _                                              -> false
    in
    let has_catch_all =
      List.exists handlers ~f:(fun (pattern, guard, _, _) ->
          let S.AE_aux (unwrapped_guard, _) = guard
          in
          let unguarded =
            match unwrapped_guard with
            | AE_val (AV_lit (S.L_aux (S.L_true, _), _)) -> true
            | _                                         -> false
          in
          unguarded && matches_everything pattern)
    in
    let* caught : Ast.Identifier.t list =
      let* all_constructors : Ast.Identifier.t list =
        let* exception_type = Type.translate_type exception_sail_type
        in
        match exception_type with
        | Variant identifier -> begin
            let* variant = TC.lookup_definition_opt Ast.Definition.Select.(type_definition @@ of_variant_named identifier)
            in
            match variant with
            | Some variant -> TC.return @@ List.map ~f:fst variant.constructors
            | None         -> TC.not_yet_implemented ~message:"exception type without a definition" [%here] location
          end
        | _ -> TC.not_yet_implemented ~message:"exception type is not a union" [%here] location
      in
      let rec named_constructors (pattern : S.typ S.apat) : Ast.Identifier.t list TC.t =
        let S.AP_aux (unwrapped_pattern, _) = pattern
        in
        match unwrapped_pattern with
        | AP_app (Constructor identifier, _, _)     -> TC.lift ~f:List.return @@ Identifier.translate_identifier [%here] identifier
        | AP_app (Newtype_wrapper identifier, _, _) -> TC.lift ~f:List.return @@ Identifier.translate_identifier [%here] identifier
        | AP_as (pattern, _, _)                     -> named_constructors pattern
        | AP_id (_, _) | AP_wild _                  -> TC.return []
        | AP_tuple _ | AP_global (_, _) | AP_cons (_, _) | AP_struct (_, _)
        | AP_vector_concat (_, _) | AP_nil _        -> TC.return all_constructors
      in
      let* per_handler =
        TC.map handlers ~f:(fun ((pattern, _, _, _) as handler) ->
            if matches_everything pattern
            then TC.return (if is_rethrow handler then [] else all_constructors)
            else named_constructors pattern)
      in
      TC.return @@ List.dedup_and_sort ~compare:Ast.Identifier.compare @@ List.concat per_handler
    in
    let* translated_body = statement_of_aexp (Some result_sail_type) body
    and* result_type     = Type.translate_type result_sail_type
    and* exception_type  = Type.translate_type exception_sail_type
    and* handler =
      let annotation : S.anf_annot = annotation
      in
      let rethrow =
        let pattern = S.AP_aux (AP_id (exception_name, exception_sail_type), annotation)
        and guard   = S.AE_aux (AE_val (AV_lit (S.L_aux (S.L_true, location), Libsail.Ast_util.bool_typ)), annotation)
        and thrown  = S.AE_aux (AE_throw (AV_id (exception_name, Local (Immutable, exception_sail_type)), result_sail_type), annotation)
        in
        (pattern, guard, thrown)
      in
      let cases =
        List.map handlers ~f:(fun (pattern, guard, handler_body, _) -> (pattern, guard, handler_body))
      in
      let cases =
        if has_catch_all
        then cases
        else List.append cases [ rethrow ]
      in
      statement_of_match (AV_id (exception_name, Local (Immutable, exception_sail_type))) cases result_sail_type
    in
    TC.return @@ Ast.Statement.Try {
      body = translated_body;
      result_type;
      exception_binder;
      exception_type;
      handler;
      caught;
      channel = SailException;
    }

  (*
     A loop becomes a call to a helper function, which runs the loop recursively:

       count : int = 0;
       foreach (i from 0 to 7) if v[i] == bitone then count = count + 1;

     in popcount becomes (in muSail)

       stm_assign "count" (call popcount_loop 0 7 v count)

       popcount_loop (i : int) (bound : int) (v : bits(8)) (count : int) : int :=
         if i <= bound then (if v[i] == bitone then count = count + 1); popcount_loop (i + 1) bound v count
                       else count

     The helper's parameters are the local variables that the loop uses without binding them:
     first those it only reads, then those it assigns; a foreach's helper takes the loop variable,
     the bound and the step (unless it is a literal) first. Its result is the assigned variables
     (unit, one value, or a tuple); the call assigns them back. The body assigns the helper's own
     parameters (muSail's stm_assign works on any variable of the call frame).

     * foreach counts up while i <= bound, or down (downto) while i >= bound. As in Sail, the bounds
       and the step are evaluated once, before the loop.
     * while c do body: if c then (body; recursive call) else result.
     * repeat body until c: body; if c then result else recursive call.

     The helper gets its enclosing function's constraints (see Translation.translate_definition_and_loop_functions).

     A return inside the loop is a Throw in the helper's body; Exceptions.resolve_early_returns then makes the helper
     return ty.sum, stopping the recursion at the return.
  *)
  and statement_of_loop
        (loop : loop_kind   )
        (body : S.typ S.aexp) : Ast.Statement.t TC.t
    =
    let* helper_identifier =
      let* identifier = TC.generate_loop_function_identifier
      in
      match identifier with
      | Some identifier -> TC.return identifier
      | None            -> TC.not_yet_implemented ~message:"loop outside of a function" [%here] location
    in
    let bound_by_loop, scanned_expressions =
      match loop with
      | Foreach { loop_variable; start = _; stop = _; step = _; increasing = _ } -> ([ loop_variable ], [ body ])
      | While condition                                                         -> ([], [ condition; body ])
      | Until condition                                                         -> ([], [ condition; body ])
    in
    let* variables : (Ast.Identifier.t * Ast.Type.t * bool) list =
      TC.filter_map (free_loop_variables bound_by_loop scanned_expressions) ~f:(fun (identifier, typ, assigned) ->
          let* translated_identifier = Identifier.translate_identifier [%here] identifier
          in
          (* free in the loop, so in scope or not as at the loop *)
          let* refers_to_top_level_value = TC.refers_to_top_level_value identifier translated_identifier
          and* is_register               = TC.is_register translated_identifier
          in
          if
            refers_to_top_level_value
          then
            TC.return None
          else if
            is_register
          then
            TC.return None   (* an assignment to a register (AL_id) *)
          else
            let* typ = Type.translate_type typ
            in
            TC.return @@ Some (translated_identifier, typ, assigned)
        )
    in
    let read_variables     = List.filter_map variables ~f:(fun (identifier, typ, assigned) -> if assigned then None else Some (identifier, typ))
    and assigned_variables = List.filter_map variables ~f:(fun (identifier, typ, assigned) -> if assigned then Some (identifier, typ) else None)
    in
    let variable ((identifier, typ) : Ast.Identifier.t * Ast.Type.t) : Ast.Expression.t =
      Ast.Expression.Variable (identifier, typ)
    in
    (* a foreach's counter, bound and step: the parameters, the step as an expression, and the statements binding them at the call *)
    let* counter_parameters, step_expression, counter_bindings =
      match loop with
      | Foreach { loop_variable; start; stop; step; increasing = _ } -> begin
          let* counter        = Identifier.translate_identifier [%here] loop_variable
          and* bound          = TC.generate_unique_identifier ~prefix:"bound" ()
          and* step_parameter = TC.generate_unique_identifier ~prefix:"step" ()
          and* start_variable = TC.generate_unique_identifier ~prefix:"start" ()
          and* start          = statement_of_aexp (Some Libsail.Ast_util.int_typ) start
          and* stop           = statement_of_aexp (Some Libsail.Ast_util.int_typ) stop
          and* step_statement = statement_of_aexp (Some Libsail.Ast_util.int_typ) step
          in
          let S.AE_aux (unwrapped_step, _) = step
          in
          let step_literal : Z.t option =
            match unwrapped_step with
            | AE_val (AV_lit (S.L_aux (S.L_num value, _), _)) -> Some value
            | _                                               -> None
          in
          match step_literal with
          | Some value -> TC.return ([ (counter, Ast.Type.Int None); (bound, Int None) ], Ast.Expression.Value (Int value), [ (start_variable, start); (bound, stop) ])
          | None       -> TC.return ([ (counter, Ast.Type.Int None); (bound, Int None); (step_parameter, Int None) ], variable (step_parameter, Int None), [ (start_variable, start); (bound, stop); (step_parameter, step_statement) ])
        end
      | While _ | Until _ -> TC.return ([], Ast.Expression.Value Unit, [])
    in
    let parameters : (Ast.Identifier.t * Ast.Type.t) list =
      List.concat [ counter_parameters; read_variables; assigned_variables ]
    in
    (* unit, the value, or the tuple of the values: a pair is ty.prod, built with bop.pair *)
    let result_type : Ast.Type.t =
      match assigned_variables with
      | []                -> Unit
      | [ (_, typ) ]      -> typ
      | _ :: _ :: _       -> Tuple (List.map ~f:snd assigned_variables)
    and result : Ast.Expression.t =
      match assigned_variables with
      | []                -> Value Unit
      | [ only ]          -> variable only
      | [ first; second ] -> BinaryOperation (Pair, variable first, variable second)
      | _ :: _ :: _       -> Tuple (List.map ~f:variable assigned_variables)
    in
    let* helper =
      let* translated_body = TC.with_locals_in_scope bound_by_loop @@ statement_of_aexp (Some Libsail.Ast_util.unit_typ) body
      in
      let* function_body =
        match loop, counter_parameters with
        | Foreach { increasing; loop_variable = _; start = _; stop = _; step = _ }, counter :: bound :: _ -> begin
            let next : Ast.Expression.t =
              BinaryOperation ((if increasing then Plus else Minus), variable counter, step_expression)
            in
            let recursive_call : Ast.Statement.t =
              Call (helper_identifier, next :: List.map ~f:variable (List.tl_exn parameters))
            in
            create_if_statement
              ~condition:(Expression (BinaryOperation (StandardComparison (if increasing then LessThanOrEqualTo else GreaterThanOrEqualTo), variable counter, variable bound)))
              ~when_true:(Seq (translated_body, recursive_call))
              ~when_false:(Expression result)
          end
        | Foreach _, _ -> TC.fail [%here] "a foreach helper has a counter and a bound"
        | While condition, _ -> begin
            let* condition = statement_of_aexp (Some Libsail.Ast_util.bool_typ) condition
            in
            create_if_statement
              ~condition
              ~when_true:(Seq (translated_body, Call (helper_identifier, List.map ~f:variable parameters)))
              ~when_false:(Expression result)
          end
        | Until condition, _ -> begin
            let* condition = statement_of_aexp (Some Libsail.Ast_util.bool_typ) condition
            in
            let* check =
              create_if_statement
                ~condition
                ~when_true:(Expression result)
                ~when_false:(Call (helper_identifier, List.map ~f:variable parameters))
            in
            TC.return @@ Ast.Statement.Seq (translated_body, check)
          end
      in
      TC.return @@ {
        Ast.Definition.Function.function_name = helper_identifier;
        function_type    = { parameters; return_type = result_type };
        function_body;
        polymorphic      = false;
        monomorphs       = [];
        type_constraints = [];
      }
    in
    let* () = TC.add_loop_function helper
    in
    (* the call (a foreach starts at the start value), then the assigned variables get the results *)
    let* result_variable = TC.generate_unique_identifier ~prefix:"loop" ()
    and* elements        = TC.map assigned_variables ~f:(fun (identifier, typ) ->
        TC.lift ~f:(fun element -> (element, typ, identifier)) @@ TC.generate_unique_identifier ~prefix:"result" ()
      )
    in
    let call : Ast.Statement.t =
      match counter_bindings with
      | (start_variable, _) :: _ -> Call (helper_identifier, variable (start_variable, Int None) :: List.map ~f:variable (List.tl_exn parameters))
      | []                       -> Call (helper_identifier, List.map ~f:variable parameters)
    and unit_value : Ast.Statement.t =
      Expression (Value Unit)
    in
    let assignments : Ast.Statement.t =
      Ast.Statement.make_sequence begin
        List.append
          (List.map elements ~f:(fun (element, typ, identifier) ->
               Ast.Statement.AssignVariable { variable_identifier = identifier; assigned_value = Expression (variable (element, typ)) }))
          [ unit_value ]
      end
    in
    let call_and_assign : Ast.Statement.t =
      let destructure (pattern : Ast.Statement.match_pattern) : Ast.Statement.t =
        Let {
          binder                 = result_variable;
          binding_statement_type = result_type;
          binding_statement      = call;
          body_statement         = Match pattern;
        }
      in
      match assigned_variables, elements with
      | [], _ -> call
      | [ (identifier, _) ], _ -> Seq (AssignVariable { variable_identifier = identifier; assigned_value = call }, unit_value)
      | _, [ (first, first_type, _); (second, second_type, _) ] -> begin
          destructure @@ MatchProduct {
            matched  = result_variable;
            type_fst = first_type;
            type_snd = second_type;
            id_fst   = first;
            id_snd   = second;
            body     = assignments;
          }
        end
      | _, _ -> begin
          destructure @@ MatchTuple {
            matched = result_variable;
            binders = List.map elements ~f:(fun (element, typ, _) -> (element, typ));
            body    = assignments;
          }
        end
    in
    TC.return begin
      List.fold_right counter_bindings ~init:call_and_assign ~f:(fun (binder, binding_statement) body_statement ->
          Ast.Statement.Let { binder; binding_statement_type = Int None; binding_statement; body_statement })
    end

  and statement_of_exit
        (_aval : Libsail.Ast.typ Libsail.Anf.aval)
        (typ   : Libsail.Ast.typ                 ) : Ast.Statement.t TC.t
    =
    (* the type that Sail provides is untrustworthy, so we use our own type information *)
    let* () =
      let message = lazy begin
        PP.vertical [
          PP.string "Mismatch between expected type and given type";
          PP.description_list [
            (
              PP.string "Expected",
              PP.string begin
                Option.value ~default:"<unknown>" begin
                  Option.map ~f:StringOf.Sail.typ expression_type
                end
              end
            );
            (
              PP.string "Given",
              PP.string @@ StringOf.Sail.typ typ
            )
          ];
          PP.string "If Coq does not complain about the translation, it should be safe to ignore this warning";
        ]
      end
      in
      if not (expression_type = Some typ)
      then TC.log [%here] Logging.warning message
      else TC.return ()
    in
    match expression_type with
    | Some expression_type -> begin
        let* translated_type = Type.translate_type expression_type
        in
        TC.return @@ Ast.Statement.Fail (translated_type, "failure")
      end
    | None -> TC.fail [%here] "Unknown output type" (* todo keep optional type in Fail so that we can generate a _ and hope that Coq can infer it *)

  in
  (* Record the Sail source location of this expression so that, further down
     the pipeline, generation errors can point back to the original Sail code. *)
  let* translated_statement =
    match unwrapped_expression with
    | AE_val value                                                  -> statement_of_value value
    | AE_app (id, [ AV_ref (register_identifier, Register register_type); value ], _typ) -> statement_of_register_setter_call (Sail.id_of_function_id id) register_identifier register_type value
    | AE_app (id, avals, typ)                                       -> statement_of_application (Sail.id_of_function_id id) avals typ
    | AE_let (mutability, name, typ1, expression, body, typ2)       -> statement_of_let mutability (Sail.id_of_name name) typ1 expression body typ2
    | AE_if (condition, then_clause, else_clause, typ)              -> statement_of_if condition then_clause else_clause typ
    | AE_match (aval, cases, output_type)                           -> statement_of_match aval (List.map cases ~f:(fun (pattern, guard, body, _uannot) -> (pattern, guard, body))) output_type
    | AE_block (statements, last_statement, typ)                    -> statement_of_block statements last_statement typ
    | AE_field (aval, field_identifier, field_type)                 -> statement_of_field_access aval field_identifier field_type
    | AE_struct_update (aval, bindings, typ)                        -> statement_of_struct_update aval bindings typ
    | AE_assign (lhs, rhs)                                          -> statement_of_assignment lhs rhs
    | AE_short_circuit (logical_operator, lhs, rhs)                 -> statement_of_short_circuit logical_operator lhs rhs
    | AE_typ (expression, target_type)                              -> statement_of_cast expression target_type
    | AE_throw (aval, typ)                                          -> statement_of_throw aval typ
    | AE_exit (aval, typ)                                           -> statement_of_exit aval typ
    | AE_return (_, _)                                              -> TC.not_yet_implemented [%here] location
    | AE_try (body, handlers, typ)                                  -> statement_of_try body handlers typ
    | AE_for (name, start, stop, step, order, body)                 -> statement_of_loop (Foreach { loop_variable = Sail.id_of_name name; start; stop; step; increasing = Libsail.Ast_util.is_order_inc order }) body
    | AE_loop (While, condition, body)                              -> statement_of_loop (While condition) body
    | AE_loop (Until, condition, body)                              -> statement_of_loop (Until condition) body
  in
  TC.return @@ Ast.Statement.Located (location, translated_statement)


type sail_function_parts =
  {
    identifier         : S.id;
    parameter_bindings : Sail.type_annotation Libsail.Ast.pat;
    body               : Libsail.Ast.typ Libsail.Anf.aexp;
    return_type        : Libsail.Ast.typ;
  }


(*
   The message that replaces assert messages that are computed at run time,
   see drop_run_time_assert_messages.
*)
let dropped_assert_message : string = "assertion failed (message computed at run time, dropped by the translation)"


let is_string_literal (expression : Sail.type_annotation S.exp) : bool =
  let S.E_aux (unwrapped_expression, _annotation) = expression
  in
  match unwrapped_expression with
  | E_lit (L_aux (literal, _location)) -> begin
      match literal with
      | L_string _ -> true
      | L_true     -> false
      | L_false    -> false
      | L_num _    -> false
      | L_unit     -> false
      | L_bin _    -> false
      | L_hex _    -> false
      | L_real _   -> false
    end
  | E_vector _                  -> false
  | E_block _                   -> false
  | E_id _                      -> false
  | E_typ (_, _)                -> false
  | E_app (_, _)                -> false
  | E_tuple _                   -> false
  | E_if (_, _, _)              -> false
  | E_loop (_, _, _, _)         -> false
  | E_for (_, _, _, _, _, _)    -> false
  | E_vector_append (_, _)      -> false
  | E_list _                    -> false
  | E_cons (_, _)               -> false
  | E_struct (_, _)             -> false
  | E_struct_update (_, _)      -> false
  | E_field (_, _)              -> false
  | E_match (_, _)              -> false
  | E_let (_, _, _)             -> false
  | E_assign (_, _)             -> false
  | E_sizeof _                  -> false
  | E_return _                  -> false
  | E_exit _                    -> false
  | E_config _                  -> false
  | E_ref _                     -> false
  | E_throw _                   -> false
  | E_try (_, _)                -> false
  | E_assert (_, _)             -> false
  | E_var (_, _, _)             -> false
  | E_undef                     -> false
  | E_internal_plet (_, _, _)   -> false
  | E_internal_return _         -> false
  | E_internal_value _          -> false
  | E_internal_assume (_, _)    -> false
  | E_constraint _              -> false


(*
   muSail needs the message of an assert to be a string literal, but in Sail it can be
   any string expression, e.g., internal_error in sail-riscv's riscv_types.sail does

     assert (false, file ^ ":" ^ dec_str(line) ^ ": " ^ s)

   Messages have no meaning for verification, so we replace each message that is not
   a string literal by the literal dropped_assert_message. This happens before the
   conversion to ANF, so that the computation of the message (here calls to the string
   functions dec_str and concat_str, which have no muSail counterpart) disappears too.

   Sail evaluates the message even when the condition holds, so dropping it is only
   exact if computing the message has no side effects. That is what one expects of a
   message, but Sail cannot always tell: it considers every mapping possibly failing,
   so report_invalid_width's message, which calls the mapping size_mnemonic, counts
   as effectful. Messages are therefore dropped regardless, and the locations of the
   ones Sail considers effectful are returned, so that the caller can warn about them.
   This relies on the effect annotations made by the attach_effects rewrite,
   which is the last one in sail_plugin/Rewrites.ml.
*)
let drop_run_time_assert_messages (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp * S.l list =
  let effectful_message_locations : S.l list ref = ref []
  in
  let replace_message (message : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
    let S.E_aux (_unwrapped_message, (location, annotation)) = message
    in
    if is_string_literal message
    then message
    else begin
      if Libsail.Ast_util.effectful (Libsail.Type_check.effect_of message)
      then effectful_message_locations := location :: !effectful_message_locations;
      S.E_aux (S.E_lit (S.L_aux (S.L_string dropped_assert_message, location)), (location, annotation))
    end
  in
  let algebra =
    {
      Libsail.Rewriter.id_exp_alg with
      e_assert = (fun (condition, message) -> S.E_assert (condition, replace_message message))
    }
  in
  let result = Libsail.Rewriter.fold_exp algebra expression
  in
  (result, List.rev !effectful_message_locations)


(*
   Helper function that extracts all relevant data from Sail's AST.
*)
(* The called function and the arguments, if the expression is a function call *)
let sail_application_of (expression : Sail.type_annotation S.exp) : (string * Sail.type_annotation S.exp list) option =
  let S.E_aux (unwrapped_expression, _) = expression
  in
  match unwrapped_expression with
  | E_app (identifier, arguments) -> Some (Libsail.Ast_util.string_of_id identifier, arguments)
  | E_lit _                  -> None
  | E_vector _               -> None
  | E_block _                -> None
  | E_id _                   -> None
  | E_typ (_, _)             -> None
  | E_tuple _                -> None
  | E_if (_, _, _)           -> None
  | E_loop (_, _, _, _)      -> None
  | E_for (_, _, _, _, _, _) -> None
  | E_vector_append (_, _)   -> None
  | E_list _                 -> None
  | E_cons (_, _)            -> None
  | E_struct (_, _)          -> None
  | E_struct_update (_, _)   -> None
  | E_field (_, _)           -> None
  | E_match (_, _)           -> None
  | E_let (_, _, _)          -> None
  | E_assign (_, _)          -> None
  | E_sizeof _               -> None
  | E_return _               -> None
  | E_exit _                 -> None
  | E_config _               -> None
  | E_ref _                  -> None
  | E_throw _                -> None
  | E_try (_, _)             -> None
  | E_assert (_, _)          -> None
  | E_var (_, _, _)          -> None
  | E_undef                  -> None
  | E_internal_plet (_, _, _)-> None
  | E_internal_return _      -> None
  | E_internal_value _       -> None
  | E_internal_assume (_, _) -> None
  | E_constraint _           -> None


(* The value of a numeric expression that simplifies to a constant *)
let constant_of_sail_numeric_expression (numeric_expression : S.nexp) : Z.t option =
  let S.Nexp_aux (unwrapped_numeric_expression, _) = Libsail.Ast_util.nexp_simp numeric_expression
  in
  match unwrapped_numeric_expression with
  | Nexp_constant constant -> Some constant
  | Nexp_id _              -> None
  | Nexp_var _             -> None
  | Nexp_app (_, _)        -> None
  | Nexp_if (_, _, _)      -> None
  | Nexp_times (_, _)      -> None
  | Nexp_sum (_, _)        -> None
  | Nexp_minus (_, _)      -> None
  | Nexp_exp _             -> None
  | Nexp_neg _             -> None


(* The width of a bitvector expression, if it is known at compile time *)
let sail_bitvector_width (expression : Sail.type_annotation S.exp) : Z.t option =
  let module TypeCheck = Libsail.Type_check
  in
  Option.bind
    (TypeCheck.destruct_bitvector (TypeCheck.env_of expression) (TypeCheck.typ_of expression))
    ~f:constant_of_sail_numeric_expression


(* The value of an integer expression, if its type says what it is at compile time *)
let sail_integer_value (expression : Sail.type_annotation S.exp) : Z.t option =
  let module TypeCheck = Libsail.Type_check
  in
  Option.bind
    (TypeCheck.destruct_atom_nexp (TypeCheck.env_of expression) (TypeCheck.typ_of expression))
    ~f:constant_of_sail_numeric_expression


(* A call to a function, without type annotations (to be type checked) *)
let untyped_sail_call (name : string) (arguments : Libsail.Ast_util.uannot S.exp list) : Libsail.Ast_util.uannot S.exp =
  Libsail.Ast_util.mk_exp (S.E_app (Libsail.Ast_util.mk_id name, arguments))


(*
   The ways to write sail_ones(length), without type annotations.
   sail_ones takes an int('n), unless Sail's atoms_to_singletons rewrite has run
   (see sail_plugin/Rewrites.ml), which turns that parameter into an itself('n)
   that is passed as make_the_value(length).
   first_well_typed picks the form that type checks.
*)
let untyped_sail_ones_calls (length : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp list =
  [
    untyped_sail_call "sail_ones" [ length ];
    untyped_sail_call "sail_ones" [ untyped_sail_call "make_the_value" [ length ] ];
  ]


(* The first of the candidates that type checks with the given type in the environment of the annotation *)
let first_well_typed
    (annotation : S.l * Sail.type_annotation          )
    (candidates : Libsail.Ast_util.uannot S.exp list   ) : Sail.type_annotation S.exp option
  =
  let module TypeCheck = Libsail.Type_check
  in
  let check (candidate : Libsail.Ast_util.uannot S.exp) : Sail.type_annotation S.exp option =
    try Some (TypeCheck.check_exp (TypeCheck.env_of_annot annotation) candidate (TypeCheck.typ_of_annot annotation))
    with _ -> None
  in
  List.find_map candidates ~f:check


(*
   Truncation of a bitvector padded with zeros of run-time length.

     truncate(X @ zeros(n), w)

   has an intermediate bitvector of width |X| + n, which is only known at run time when n is,
   and muSail bitvector types need widths known in Rocq. CHERIoT's getCapBoundsBits does this:

     truncate((a_top + c_b) @ c.B @ zeros(E), cap_addr_width)     with E = unsigned(c.E)

   The low w bits of X * 2^n are those of resize(X, w) * 2^n, so this is rewritten to

     sail_shiftleft(resize(X, w), n)

   where resize is truncate if w <= |X| and sail_zero_extend otherwise.
   It requires |X| and w to be known; the concatenation may be nested either way.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_truncated_zero_padding (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  (* The operands of a (nested) concatenation, most significant first *)
  let rec concatenated (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp list =
    match sail_application_of expression with
    | Some ("bitvector_concat", [ left; right ]) -> concatenated left @ concatenated right
    | Some _                                     -> [ expression ]
    | None                                       -> [ expression ]
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? concatenation, target_width_expression =
        match sail_application_of original with
        | Some ("truncate", [ concatenation; target_width_expression ]) -> Some (concatenation, target_width_expression)
        | Some _ -> None
        | None   -> None
      in
      let=? prefix, padding_length =
        match List.rev (concatenated concatenation) with
        | last :: (_ :: _ as reversed_prefix) -> begin
            match sail_application_of last with
            | Some (("sail_zeros" | "zeros_implicit"), [ padding_length ]) -> begin
                match sail_integer_value padding_length with
                | None   -> Some (List.rev reversed_prefix, padding_length)  (* only when the length is not known *)
                | Some _ -> None
              end
            | Some _ -> None
            | None   -> None
          end
        | [ _ ] -> None
        | []    -> None
      in
      let=? prefix_width =
        Option.map ~f:(List.fold ~init:Z.zero ~f:Z.add) @@ Option.all @@ List.map ~f:sail_bitvector_width prefix
      in
      let=? target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      in
      let=? untyped_prefix =
        let rec concatenate (elements : Libsail.Ast_util.uannot S.exp list) : Libsail.Ast_util.uannot S.exp option =
          match elements with
          | []                  -> None
          | [ element ]         -> Some element
          | element :: rest     -> Option.map (concatenate rest) ~f:(fun rest -> call "bitvector_concat" [ element; rest ])
        in
        concatenate (List.map ~f:untyped prefix)
      in
      let resized =
        let resize = if Z.leq target_width prefix_width then "truncate" else "sail_zero_extend"
        in
        call resize [ untyped_prefix; untyped target_width_expression ]
      in
      let replacement = call "sail_shiftleft" [ resized; untyped padding_length ]
      in
      try Some (TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation))
      with _ -> None
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   A mask of the n low bits of a bitvector, with n known only at run time.

     zero_extend(m, ones(n))          (sail-riscv's zero_extend takes the width first)
     sail_zero_extend(ones(n), m)

   has the intermediate bitvector ones(n), whose width n is only known at run time,
   and muSail bitvector types need widths known in Rocq. CHERIoT's setCapBounds does this:

     maskLo : CapLenBits = zero_extend(ones(e_sat))     with e_sat : range(0, cap_max_E)

   For 0 <= n <= m, the n low bits are set and the others clear in not(ones(m) << n), so this is rewritten to

     not_vec(sail_shiftleft(sail_ones(m), n))

   (n <= m is a constraint of the zero extension; for sail_ones(m), see untyped_sail_ones_calls). It requires m to be known.
   ones(n) is ones or sail_ones; zero_extend is sail-riscv's zero_extend or sail_zero_extend.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_zero_extended_ones (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? ones, target_width_expression =
        match sail_application_of original with
        | Some ("zero_extend", [ target_width_expression; ones ])      -> Some (ones, target_width_expression)
        | Some ("sail_zero_extend", [ ones; target_width_expression ]) -> Some (ones, target_width_expression)
        | Some _                                                      -> None
        | None                                                        -> None
      in
      (* after atoms_to_singletons, sail_ones takes its length as make_the_value(n) : itself('n); the length is then n *)
      let rec integer_of_itself (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
        let S.E_aux (unwrapped_expression, _) = expression
        in
        match unwrapped_expression with
        | E_typ (_, inner_expression)   -> integer_of_itself inner_expression
        | E_app (identifier, arguments) -> begin
            match Libsail.Ast_util.string_of_id identifier, arguments with
            | "make_the_value", [ integer ] -> integer
            | _, _                          -> expression
          end
        | E_lit _                       -> expression
        | E_vector _                    -> expression
        | E_block _                     -> expression
        | E_id _                        -> expression
        | E_tuple _                     -> expression
        | E_if (_, _, _)                -> expression
        | E_loop (_, _, _, _)           -> expression
        | E_for (_, _, _, _, _, _)      -> expression
        | E_vector_append (_, _)        -> expression
        | E_list _                      -> expression
        | E_cons (_, _)                 -> expression
        | E_struct (_, _)               -> expression
        | E_struct_update (_, _)        -> expression
        | E_field (_, _)                -> expression
        | E_match (_, _)                -> expression
        | E_let (_, _, _)               -> expression
        | E_assign (_, _)               -> expression
        | E_sizeof _                    -> expression
        | E_return _                    -> expression
        | E_exit _                      -> expression
        | E_config _                    -> expression
        | E_ref _                       -> expression
        | E_throw _                     -> expression
        | E_try (_, _)                  -> expression
        | E_assert (_, _)               -> expression
        | E_var (_, _, _)               -> expression
        | E_undef                       -> expression
        | E_internal_plet (_, _, _)     -> expression
        | E_internal_return _           -> expression
        | E_internal_value _            -> expression
        | E_internal_assume (_, _)      -> expression
        | E_constraint _                -> expression
      in
      let=? mask_length =
        match sail_application_of ones with
        | Some (("ones" | "sail_ones"), [ mask_length ]) -> begin
            let mask_length = integer_of_itself mask_length
            in
            match sail_integer_value mask_length with
            | None   -> Some mask_length  (* only when the length is not known *)
            | Some _ -> None
          end
        | Some _ -> None
        | None   -> None
      in
      let=? _target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      in
      let replacement (ones : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp =
        call "not_vec" [
          call "sail_shiftleft" [
            ones;
            untyped mask_length
          ]
        ]
      in
      first_well_typed annotation (List.map (untyped_sail_ones_calls (untyped target_width_expression)) ~f:replacement)
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   The low bits of a bitvector, zero-extended, with the number of bits known only at run time.

     zero_extend(m, v[hi .. 0])          (sail-riscv's zero_extend takes the width first)
     sail_zero_extend(v[hi .. 0], m)

   has the intermediate bitvector v[hi .. 0], whose width hi + 1 is only known at run time,
   and muSail bitvector types need widths known in Rocq. sail-riscv's writeCSR does this:

     vstart = zero_extend(16, value[vstart_length - 1 .. 0])     with value : xlenbits

   The hi + 1 low bits of v are kept and the others cleared by v & not(ones(w) << (hi + 1)), w = |v|, so this is rewritten to

     resize(and_vec(v, not_vec(sail_shiftleft(sail_ones(w), hi + 1))), m)

   where resize is truncate if m <= w and sail_zero_extend otherwise (hi + 1 <= m is a constraint
   of the zero extension, so truncating keeps every kept bit). It requires w and m to be known.
   v[hi .. 0] is subrange_bits(v, hi, 0); zero_extend is sail-riscv's zero_extend or sail_zero_extend.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_zero_extended_low_slice (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? slice, target_width_expression =
        match sail_application_of original with
        | Some ("zero_extend", [ target_width_expression; slice ])      -> Some (slice, target_width_expression)
        | Some ("sail_zero_extend", [ slice; target_width_expression ]) -> Some (slice, target_width_expression)
        | Some _                                                       -> None
        | None                                                         -> None
      in
      let=? bitvector, high_index =
        match sail_application_of slice with
        | Some ("subrange_bits", [ bitvector; high_index; low_index ]) -> begin
            match sail_integer_value high_index, sail_integer_value low_index with
            | None  , Some low when Z.equal low Z.zero -> Some (bitvector, high_index)  (* only when the high index is not known *)
            | None  , Some _                           -> None
            | None  , None                             -> None
            | Some _, _                                -> None
          end
        | Some _ -> None
        | None   -> None
      in
      let=? bitvector_width = sail_bitvector_width bitvector
      in
      let=? target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      and integer (value : Z.t) : Libsail.Ast_util.uannot S.exp =
        Libsail.Ast_util.mk_lit_exp (S.L_num value)
      in
      let replacement (ones : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp =
        let masked =
          call "and_vec" [
            untyped bitvector;
            call "not_vec" [
              call "sail_shiftleft" [
                ones;
                call "add_atom" [ untyped high_index; integer Z.one ]
              ]
            ]
          ]
        and resize = if Z.leq target_width bitvector_width then "truncate" else "sail_zero_extend"
        in
        call resize [ masked; untyped target_width_expression ]
      in
      first_well_typed annotation (List.map (untyped_sail_ones_calls (integer bitvector_width)) ~f:replacement)
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   Indices of slices and updates that Sail's solver knows, made literals.

     let n = unsigned(vlenb);
     assert(n == 32);
     let w = v[n - 1 .. 0]                 (subrange_bits(v, sub_atom(n, 1), 0))

   After the assert, Sail's flow typing knows n == 32, so the slice has type bits(32), but its index
   is not a literal, and muSail's slice operations take their indices as Rocq numbers. Each integer
   argument of such a call without an effect, whose value the solver finds unique in the environment
   of the call, becomes that value: subrange_bits(v, 31, 0). The call is type checked again in its
   environment; if that fails, it is kept as it is.
*)
let rewrite_solved_indices (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let indexing_functions = [ "subrange_bits"; "vector_subrange"; "update_subrange_bits"; "bitvector_access"; "vector_access"; "bitvector_update"; "vector_update"; "slice" ]
  in
  let solved_value (argument : Sail.type_annotation S.exp) : Z.t option =
    match sail_integer_value argument with
    | Some _ -> None   (* already a constant *)
    | None   -> begin
        if
          Libsail.Ast_util.effectful (TypeCheck.effect_of argument)
        then
          None
        else
          let environment = TypeCheck.env_of argument
          in
          match TypeCheck.destruct_atom_nexp environment (TypeCheck.typ_of argument) with
          | None      -> None
          | Some nexp -> (try TypeCheck.solve_unique environment nexp with _ -> None)
      end
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match sail_application_of original with
    | Some (name, arguments) when List.mem indexing_functions name ~equal:String.equal -> begin
        let solved = List.map arguments ~f:solved_value
        in
        if
          List.for_all solved ~f:Option.is_none
        then
          original
        else begin
          let replacement =
            untyped_sail_call name @@ List.map2_exn arguments solved ~f:(fun argument value ->
                match value with
                | Some value -> Libsail.Ast_util.mk_lit_exp (S.L_num value)
                | None       -> TypeCheck.strip_exp argument
              )
          in
          try TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation)
          with _ -> original
        end
      end
    | Some _ -> original
    | None   -> original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   An if whose condition is known at compile time becomes its live branch.

     if gteq_int(32, 64) then A else B          (sail-riscv: if sizeof(xlen) >= 64 then ... in execute_STORE)

   becomes B. Sail's flow typing checks A assuming the condition, so A may be ill-typed once the
   condition is false: in execute_STORE it calls mem_write_value at 8 bytes with a bits(32), and Rocq
   searched for the false width hypothesis for over 45 s. The condition is a literal, an integer
   comparison whose operands' values the types give, or not, and and or of those; value exclusions
   (exclude-functions-as-value: haveZbb() = false) are replaced before, so their conditions fold too.
*)
let rewrite_constant_conditions (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let rec value_of (condition : Sail.type_annotation S.exp) : bool option =
    let compare (operator : Z.t -> Z.t -> bool) (left : Sail.type_annotation S.exp) (right : Sail.type_annotation S.exp) : bool option =
      match sail_integer_value left, sail_integer_value right with
      | Some left, Some right -> Some (operator left right)
      | Some _   , None       -> None
      | None     , Some _     -> None
      | None     , None       -> None
    in
    match sail_application_of condition with
    | Some ("eq_int"  , [ left; right ]) -> compare Z.equal left right
    | Some ("neq_int" , [ left; right ]) -> compare (fun x y -> not (Z.equal x y)) left right
    | Some ("lt_int"  , [ left; right ]) -> compare Z.lt left right
    | Some ("lteq_int", [ left; right ]) -> compare Z.leq left right
    | Some ("gt_int"  , [ left; right ]) -> compare Z.gt left right
    | Some ("gteq_int", [ left; right ]) -> compare Z.geq left right
    | Some ("not_bool", [ operand ])     -> Option.map ~f:not (value_of operand)
    | Some ("and_bool", [ left; right ]) -> begin
        match value_of left, value_of right with
        | Some false, _          -> Some false
        | _         , Some false -> Some false
        | Some true , Some true  -> Some true
        | Some true , None       -> None
        | None      , Some true  -> None
        | None      , None       -> None
      end
    | Some ("or_bool" , [ left; right ]) -> begin
        match value_of left, value_of right with
        | Some true , _          -> Some true
        | _         , Some true  -> Some true
        | Some false, Some false -> Some false
        | Some false, None       -> None
        | None      , Some false -> None
        | None      , None       -> None
      end
    | Some _ -> None
    | None   -> begin
        let S.E_aux (unwrapped_condition, _) = condition
        in
        match unwrapped_condition with
        | E_lit (S.L_aux (S.L_true , _)) -> Some true
        | E_lit (S.L_aux (S.L_false, _)) -> Some false
        | _                              -> None
      end
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    match unwrapped_expression with
    | E_if (condition, when_true, when_false) -> begin
        match value_of condition with
        | Some true  -> when_true
        | Some false -> when_false
        | None       -> S.E_aux (unwrapped_expression, annotation)
      end
    | _ -> S.E_aux (unwrapped_expression, annotation)
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   Replaces each call to a function that the configuration excludes with a value
   (exclude-functions-as-value) with that value: a Sail expression, parsed and then
   type-checked at the type of the call, in the call's environment.

     f(x, read_reg())        with  (exclude-functions-as-value '(("f" "None()")))

   becomes

     let excluded_call_arguments = read_reg() in None()

   Arguments with an effect are still computed; the others are dropped.
   A replacement that does not parse or type-check leaves the call as it is;
   its translation then fails with an error (see statement_of_application).
*)
let replace_calls_by_values (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux     )
      (annotation           : Sail.type_annotation S.annot       ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match unwrapped_expression with
    | S.E_app (identifier, arguments) -> begin
        match Configuration.function_exclusion (Libsail.Ast_util.string_of_id identifier) with
        | Some (Value value) -> begin
            try
              let value_expression =
                Libsail.Initial_check.exp_of_string Libsail.Initial_check.initial_ctx value
              in
              let replacement =
                let effectful_arguments =
                  List.filter arguments ~f:(fun argument -> Libsail.Ast_util.effectful (Libsail.Type_check.effect_of argument))
                in
                let untyped = TypeCheck.strip_exp
                (* not a wildcard: the translation does not support let _ = ... (Match.ml) *)
                and unused_binder = Libsail.Ast_util.mk_pat (S.P_id (Libsail.Ast_util.mk_id "excluded_call_arguments"))
                in
                match effectful_arguments with
                | []         -> value_expression
                | [ single ] -> Libsail.Ast_util.mk_exp (S.E_let (unused_binder, untyped single, value_expression))
                | several    -> begin
                    let tuple = Libsail.Ast_util.mk_exp (S.E_tuple (List.map ~f:untyped several))
                    in
                    Libsail.Ast_util.mk_exp (S.E_let (unused_binder, tuple, value_expression))
                  end
              in
              TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation)
            with _ -> original
          end
        | Some (NoOp | Failure | Unconstrained) -> original
        | None                                  -> original
      end
    | _ -> original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   Rewrites each call to a function polymorphic in a type over a specialised union (see UnionInstances.collect),
   which muSail cannot define once for all types:

   - The function has several copies, one per type: the call goes to the copy at the call's type.

       is_val(r)    with r : Res(bool)    becomes    is_val_bool(r)

   - The function's calls are inlined: the call becomes the function's parameter pattern and body,

       MemoryOpResult_drop_meta(r)    becomes    let r' : ... = r in match r' { MemValue((v, m)) => MemValue(v), ... }

     type-checked again at the call's type in the call's environment, so that the union instances are those
     of the call. The function's type variables are replaced by the call's type arguments in the annotations
     of the pattern and body (see UnionInstances.substitute_in_pattern_annotations).

   - The function has one copy: the call stays, as the copy keeps the function's name.

   A call that does not type-check, inlined or as a call to a copy, stays as it is, but no definition has its name:
   the result lists these calls with Sail's reason, so that the caller is reported as not translated.
*)
let specialise_polymorphic_calls
    (union_instances : UnionInstances.t                  )
    (expression      : Sail.type_annotation S.exp        ) : Sail.type_annotation S.exp * string list
  =
  let module TypeCheck = Libsail.Type_check
  in
  let failures : string list ref = ref []
  in
  let fail (identifier : S.id) (what : string) (exception_ : exn) (original : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
    failures := Printf.sprintf "%s %s: %s" what (S.string_of_id identifier) (UnionInstances.describe_exception exception_) :: !failures;
    original
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : Sail.type_annotation S.annot  ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    match unwrapped_expression with
    | S.E_app (identifier, arguments) when Option.is_some (UnionInstances.renamed_call union_instances identifier original) -> begin
        (* a call to a function with a copy per type: a call to the copy at the call's type *)
        match UnionInstances.renamed_call union_instances identifier original with
        | None -> original
        | Some (copy_identifier, type_quantifier, typ) -> begin
            let typed (argument : Sail.type_annotation S.exp) : S.uannot S.exp =
              Libsail.Ast_util.mk_exp (S.E_typ (TypeCheck.typ_of argument, TypeCheck.strip_exp argument))
            in
            let environment = TypeCheck.Env.update_val_spec copy_identifier (type_quantifier, typ) (TypeCheck.env_of_annot annotation)
            in
            try TypeCheck.check_exp environment (Libsail.Ast_util.mk_exp (S.E_app (copy_identifier, List.map ~f:typed arguments))) (TypeCheck.typ_of_annot annotation)
            with exception_ -> fail identifier "the call to a copy of" exception_ original
          end
      end
    | S.E_app (identifier, arguments) -> begin
        match UnionInstances.inlined_function union_instances identifier with
        | None                   -> original
        | Some (pattern, body) -> begin
            (* each argument with its type, as the body's match needs to know the type of what it matches *)
            let typed (argument : Sail.type_annotation S.exp) : S.uannot S.exp =
              Libsail.Ast_util.mk_exp (S.E_typ (TypeCheck.typ_of argument, TypeCheck.strip_exp argument))
            in
            let argument =
              match arguments with
              | [ single ] -> typed single
              | several    -> Libsail.Ast_util.mk_exp (S.E_tuple (List.map ~f:typed several))
            in
            (* the type arguments of the call, e.g., 'a := payload for is_load(x) with x : Access(payload) *)
            let type_arguments : (S.kid * S.typ_arg) list =
              let instantiation =
                try Libsail.Ast_compare.KBindings.bindings (TypeCheck.instantiation_of original) with _ -> []
              in
              List.filter instantiation ~f:(fun (_kid, S.A_aux (argument, _location)) ->
                  match argument with
                  | A_typ _            -> true
                  | A_nexp _ | A_bool _ -> false
                )
            in
            let pattern =
              List.fold type_arguments ~init:(TypeCheck.strip_pat pattern) ~f:(fun pattern (kid, argument) ->
                  UnionInstances.substitute_in_pattern_annotations kid argument pattern)
            and body =
              List.fold type_arguments ~init:(TypeCheck.strip_exp body) ~f:(fun body (kid, argument) ->
                  UnionInstances.substitute_in_expression_annotations kid argument body)
            in
            let inlined =
              Libsail.Ast_util.mk_exp (S.E_let (pattern, argument, body))
            in
            try TypeCheck.check_exp (TypeCheck.env_of_annot annotation) inlined (TypeCheck.typ_of_annot annotation)
            with exception_ -> fail identifier "the inlined call to" exception_ original
          end
      end
    | _ -> original
  in
  let result =
    Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression
  in
  (result, List.rev !failures)


let extract_function_parts (function_clause : Sail.type_annotation Libsail.Ast.funcl) : sail_function_parts TC.t =
  let S.FCL_aux (S.FCL_funcl (identifier, clause), (_def_annot, _type_annotation)) = function_clause
  in
  let S.Pat_aux (unwrapped_clause, (location, _annotation)) = clause
  in
  match unwrapped_clause with
   | Pat_when (_, _, _) -> TC.not_yet_implemented [%here] location
   | Pat_exp (original_parameter_bindings, raw_body) -> begin
       (* parameters that are patterns, such as Regidx(i), become fresh names that the body matches on *)
       let parameter_bindings, demoted_parameters = ParameterPatterns.demote_parameters original_parameter_bindings
       in
       let body_without_messages, effectful_message_locations = drop_run_time_assert_messages raw_body
       in
       let* () =
         let warn (message_location : S.l) : unit TC.t =
           let warning_message = lazy begin
             PP.string begin
               Printf.sprintf
                 "Dropped the message of an assert although Sail considers its computation effectful, at %s"
                 (Sail.string_of_location message_location)
             end
           end
           in
           TC.log [%here] Logging.warning warning_message
         in
         TC.iter ~f:warn effectful_message_locations
       in
       let* union_instances = TC.union_instances
       in
       let specialised_body, specialisation_failures = specialise_polymorphic_calls union_instances body_without_messages
       in
       (* a call that could be neither inlined nor renamed would call a function that has no translation *)
       let* () =
         match specialisation_failures with
         | []           -> TC.return ()
         | _ :: _ as failures -> TC.not_yet_implemented ~message:(String.concat ~sep:"; " failures) [%here] location
       in
       let body        = S.anf @@ ParameterPatterns.match_demoted_parameters demoted_parameters @@ rewrite_zero_extended_low_slice @@ rewrite_zero_extended_ones @@ rewrite_truncated_zero_padding @@ rewrite_constant_conditions @@ rewrite_solved_indices @@ replace_calls_by_values @@ specialised_body
       (* the body's type, with widths that Sail proves equal to a size variable replaced by it (see normalise_widths) *)
       and return_type = normalise_widths (Libsail.Type_check.env_of raw_body) (Libsail.Type_check.typ_of raw_body)
       in
       TC.return @@ {
         identifier;
         parameter_bindings;
         body;
         return_type;
       }
     end


(*
   When bitvectors are compared using <, >, <= and >=, it is the integer value they represent that is actually being compared.
   However, bitvectors can use signed or unsigned representation.
   In other words, x=0b1111 is greater than y=0b0000 when interpreting them as unsigned integers,
   but x < y if signed representation is used.

   In Sail, the way to specify which way bitvectors should be compared is by using the signed/unsigned helper functions:

     signed(bv1) < signed(bv2)
     unsigned(bv1) >= unsigned(bv2)

   These functions convert bitvectors into integers, which are them compared using the standard integer-comparing functions
   gt_int, lt_int, lteq_int or gteq_int.

   muSail allows to compare bitvector directly using

      <ˢ    <ᵘ
      <=ˢ   <=ᵘ
      >ˢ    >ᵘ
      >=ˢ   >=ᵘ

   Our goal is to translate

      signed(bv1) < signed(bv2)

   into

      bv1 <ˢ bv2


   There is a slight complication, though: Sail rewrites its ASTs into A-normal form, so instead of

      signed(bv1) < signed(bv2)

   we receive

      let g1 = signed(bv1)
      and g2 = signed(bv2)
      in
      g1 < g2

   (For some reason, this transformation isn't visible in the rewrite dumps or string_of; we didn't investigate this peculiarity)

   We could have chosen to detect this pattern *during* the translation into nanosail statements,
   but we felt it was simpler to do it after the nanosail AST has been constructed.
   See the function translate_body.


   This function looks for the following pattern in the AST:

     let binder = f(expr1)
     in
     let binder2 = g(expr2)
     in
     comparison(left_id, right_id)

   where

     (binder, binder2 == left_id, right_id) or (binder, binder2 == right_id, left_id).

   If found, this AST is rewritten as

     comparison(expr1, expr2)

   or

     comparison(expr2, expr1)


   We expect the signedness of both operands to be the same.
   If signed is compared with unsigned (or vice versa), no transformation occurs.
   The resulting code should still be valid in this case,
but the specialized bitvector comparison operators will not be used.
*)
let rewrite_bitvector_comparisons (statement : Ast.Statement.t) : Ast.Statement.t =
  let rec rewrite (statement : Ast.Statement.t) : Ast.Statement.t =
    match (statement : Ast.Statement.t) with
    | Let { binder; binding_statement_type; binding_statement; body_statement } -> begin
        let result : Ast.Statement.t option =
          (* we found a let-construct in the AST; check if it is a bitvector comparison in A-normalized form.
             Statements may be wrapped in Located nodes (carrying Sail source locations);
             we strip those before matching on structure. *)
          match Ast.Statement.strip_location binding_statement, Ast.Statement.strip_location body_statement with
          | Call (f, f_arguments),
            Let {
              binder                 = binder2;
              binding_statement      = inner_binding_statement;
              binding_statement_type = _;
              body_statement         = inner_body_statement;
            } -> begin
              match Ast.Statement.strip_location inner_binding_statement, Ast.Statement.strip_location inner_body_statement with
              | Call (g, g_arguments),
                Expression (BinaryOperation (binary_operator, Variable (left_id, _), Variable (right_id, _))) -> begin
              (* multiple conditions need to be satisfied; relying on option monad to improve readability *)
              let open Monads.OptionNotation
              in
              (*
                 Determine the signedness of both operands.
                 We only supported signed/signed and unsigned/unsigned comparison.
                 We fall back on the default translation if we're dealing with mixed signedness.
              *)
              let=? signedness =
                match Ast.Identifier.to_string f, Ast.Identifier.to_string g with
                | "signed"  , "signed"   -> Some Ast.BinaryOperator.Signedness.Signed
                | "unsigned", "unsigned" -> Some Ast.BinaryOperator.Signedness.Unsigned
                | _                      -> None

              (*
                 We determined that f and g are signed/unsigned converters.
                 Now we check that they receive exactly one argument each.
                 If this is not the case (for some unfathomable reason),
                 we will fall back on the default translation.
              *)
              and=? f_argument =
                match f_arguments with
                | [x] -> Some x
                | _   -> None

              and=? g_argument =
                match g_arguments with
                | [x] -> Some x
                | _   -> None
              in

              (*
                 We check that the binders match the arguments.
                 If not, fall back to default implementation.
                 We do not assume that the binders appear in the same order as the arguments,
                 so

                   let x = signed(bv1) in let y = signed(bv2) = x < y
                   let y = signed(bv1) in let x = signed(bv2) = x < y

                 are both accepted.
              *)
              let=? left_operand, right_operand =
                if
                  Ast.Identifier.equal binder left_id && Ast.Identifier.equal binder2 right_id
                then
                  Some (f_argument, g_argument)
                else if
                  Ast.Identifier.equal binder right_id && Ast.Identifier.equal binder right_id
                then
                  Some (g_argument, f_argument)
                else
                  None
              in
              (*
                 We check that we're indeed dealing with a comparison (<. >, <= or >=),
                 otherwise default translation.
              *)
              let=? comparison =
                match binary_operator with
                | StandardComparison comparison -> Some comparison
                | _                             -> None
              in
              (*
                 All conditions have been satisfied.
                 We can rewrite the AST.
              *)
              Some begin
                Ast.Statement.Expression begin
                  Ast.Expression.BinaryOperation (Ast.BinaryOperator.BitvectorComparison (signedness, comparison), left_operand, right_operand)
                end
              end
                end
              | _ -> None
            end
          | _ -> None
        in
        match result with
        | Some transformation -> transformation
        | None -> begin
            (*
               The let-construct did not follow pattern
               We recursively rewrite but leave this let unchanged otherwise
            *)
            Let {
              binder;
              binding_statement_type;
              binding_statement = rewrite binding_statement;
              body_statement    = rewrite body_statement;
            }
          end
      end
    | Match (MatchList { matched; element_type; when_cons = (head_id, tail_id, when_cons); when_nil }) -> begin
        Match begin
          MatchList {
            matched;
            element_type;
            when_cons = (head_id, tail_id, rewrite when_cons);
            when_nil  = rewrite when_nil;
          }
        end
      end
    | Match (MatchProduct { matched; type_fst; type_snd; id_fst; id_snd; body }) -> begin
        Match begin
          MatchProduct {
            matched;
            type_fst;
            type_snd;
            id_fst;
            id_snd;
            body = rewrite body;
          }
        end
      end
    | Match (MatchTuple { matched; binders; body }) -> begin
        Match begin
          MatchTuple {
            matched;
            binders;
            body = rewrite body;
          }
        end
      end
    | Match (MatchBool { condition; when_true; when_false }) -> begin
        Match begin
          MatchBool {
            condition;
            when_true  = rewrite when_true;
            when_false = rewrite when_false;
          }
        end
      end
    | Match (MatchEnum { matched; matched_type; cases }) -> begin
        Match begin
          MatchEnum {
            matched;
            matched_type;
            cases = Ast.Identifier.Map.map_values ~f:rewrite cases
          }
        end
      end
    | Match (MatchVariant { matched; matched_type; cases }) -> begin
        Match begin
          MatchVariant {
            matched;
            matched_type;
            cases = Ast.Identifier.Map.map_values ~f:(fun (ids, b) -> (ids, rewrite b)) cases;
          }
        end
      end
    | Match (MatchSum { matched; left_type; right_type; when_left; when_right }) -> begin
        let rewrite_case ((binder, clause) : Ast.Identifier.t * Ast.Statement.t) : Ast.Identifier.t * Ast.Statement.t =
          (binder, rewrite clause)
        in
        Match begin
          MatchSum {
            matched;
            left_type;
            right_type;
            when_left  = rewrite_case when_left;
            when_right = rewrite_case when_right;
          }
        end
      end
    | DestructureRecord { record_type_identifier; field_identifiers; binders; destructured_record; body } -> begin
        DestructureRecord {
          record_type_identifier;
          field_identifiers;
          binders;
          destructured_record = rewrite destructured_record;
          body                = rewrite body;
        }
      end
    | Expression _          -> statement
    | Call (_, _)           -> statement
    | Seq (left, right)     -> Seq (rewrite left, rewrite right)
    | ReadRegister _        -> statement
    | WriteRegister _       -> statement
    | AssignVariable { variable_identifier; assigned_value } -> AssignVariable { variable_identifier; assigned_value = rewrite assigned_value }
    | Cast (statement, typ) -> Cast (rewrite statement, typ)
    | Fail (_, _)           -> statement
    | Unconstrained _       -> statement
    | Specialize { equalities; facts; rebinds; result_type; body } -> Specialize { equalities; facts; rebinds; result_type; body = rewrite body }
    | Located (location, inner_statement) -> Located (location, rewrite inner_statement)
    | Throw _               -> statement
    | Try { body; result_type; exception_binder; exception_type; handler; caught; channel } -> Try { body = rewrite body; result_type; exception_binder; exception_type; handler = rewrite handler; caught; channel }
  in
  rewrite statement


(*
   Translates a function's body.
*)
let translate_body
    (body      : S.typ S.aexp)
    (body_type : S.typ       ) : Ast.Statement.t TC.t
  =
  (* Step 1: translate from Sail to nanosail *)
  let* translation = statement_of_aexp (Some body_type) body
  in
  (* Step 2: find bitvector comparisons and rewrite them *)
  let translation = rewrite_bitvector_comparisons translation
  in
  TC.return translation


(*
   Sail's merge_function_clauses rewrite turns the clauses of a scattered function into one clause
   whose parameter is a single variable, merge#var, bound to the tuple of the arguments:

     val scatfoo : (MyEnum, int) -> int
     function scatfoo merge#var = match merge#var { (XXX, x) => x, (YYY, x) => x + 1 }

   Its callers pass the arguments separately (scatfoo(XXX, 1)), so the function gets one parameter
   per element, and its body rebuilds the tuple first:

     function scatfoo (merge#var#1, merge#var#2) = let merge#var = (merge#var#1, merge#var#2) in ...

   Only when the val spec declares that many parameters: a function of one tuple keeps it.
*)
let split_tuple_parameter
    (declared_parameter_count : int                             )
    (parameters               : (Ast.Identifier.t * Ast.Type.t) list)
    (body                     : Ast.Statement.t                 ) : (Ast.Identifier.t * Ast.Type.t) list * Ast.Statement.t
  =
  match parameters with
  | [ (identifier, Tuple element_types) ] when declared_parameter_count > 1 && List.length element_types = declared_parameter_count -> begin
      let element_parameters =
        List.mapi element_types ~f:(fun index element_type ->
            (Ast.Identifier.mk @@ Printf.sprintf "%s#%d" (Ast.Identifier.to_string identifier) (index + 1), element_type)
          )
      in
      let tuple =
        (* a pair is muSail's ty.prod, built with bop.pair; longer tuples are ty.tuple *)
        match List.map element_parameters ~f:(fun (element, element_type) -> Ast.Expression.Variable (element, element_type)) with
        | [ first; second ] -> Ast.Expression.BinaryOperation (Pair, first, second)
        | elements          -> Ast.Expression.Tuple elements
      in
      let body =
        Ast.Statement.Let {
          binder                 = identifier;
          binding_statement_type = Tuple element_types;
          binding_statement      = Expression tuple;
          body_statement         = body;
        }
      in
      (element_parameters, body)
    end
  | _ -> (parameters, body)


(* The number of loops in a function body: each becomes a helper function (see statement_of_loop) *)
let count_foreach_loops (body : S.typ S.aexp) : int =
  let count = ref 0
  in
  let visit (expression : S.typ S.aexp) : S.typ S.aexp =
    let S.AE_aux (unwrapped_expression, _) = expression
    in
    let () =
      match unwrapped_expression with
      | AE_for (_, _, _, _, _, _)        -> Int.incr count
      | AE_val _                         -> ()
      | AE_app (_, _, _)                 -> ()
      | AE_typ (_, _)                    -> ()
      | AE_assign (_, _)                 -> ()
      | AE_let (_, _, _, _, _, _)        -> ()
      | AE_block (_, _, _)               -> ()
      | AE_return (_, _)                 -> ()
      | AE_exit (_, _)                   -> ()
      | AE_throw (_, _)                  -> ()
      | AE_if (_, _, _, _)               -> ()
      | AE_field (_, _, _)               -> ()
      | AE_match (_, _, _)               -> ()
      | AE_try (_, _, _)                 -> ()
      | AE_struct_update (_, _, _)       -> ()
      | AE_loop (_, _, _)                -> Int.incr count
      | AE_short_circuit (_, _, _)       -> ()
    in
    expression
  in
  let _ : S.typ S.aexp = Libsail.Anf.fold_aexp visit body
  in
  !count


let translate_function_definition
    (full_sail_definition  : Sail.sail_definition         )
    (definition_annotation : Sail.definition_annotation   )
    (function_definition   : Sail.type_annotation S.fundef) : Ast.Definition.t TC.t
  =
  TC.translation_block [%here] (PP.string "Translating function") begin
    let S.FD_aux ((FD_function (_rec_opt, _tannot_opt, funcls)), (_location, type_annotation)) = function_definition
    in
    match funcls with
    | [function_clause] -> begin
        let* parts = extract_function_parts function_clause
        in
        let* function_name = Identifier.translate_identifier [%here] parts.identifier
        in
        let* () = TC.start_loop_functions function_name (count_foreach_loops parts.body)
        in
        let* parameters    = translate_parameter_bindings parts.parameter_bindings
        and* return_type   = translate_return_type parts.return_type
        and* function_body = TC.with_locals_in_scope (Libsail.Ast_compare.IdSet.elements @@ Libsail.Ast_util.pat_ids parts.parameter_bindings) (translate_body parts.body parts.return_type)
        and* type_constraints =
          (* the quantifier of the function's val spec, as Sail's type checker saw it *)
          let environment = Libsail.Type_check.env_of_pat parts.parameter_bindings
          in
          match Libsail.Type_check.Env.get_val_spec_orig parts.identifier environment with
          | (type_quantifier, _)           -> TypeQuantifier.translate_type_quantifier_constraints ~environment:(Some environment) type_quantifier
          | exception Libsail.Type_error.Type_error _ -> TC.return []
        in
        let* () =
          let S.Typ_annot_opt_aux (unwrapped_tannot_opt, _tannot_location) = _tannot_opt
          in
          let* tannot_opt_message =
            match unwrapped_tannot_opt with
            | Typ_annot_opt_none -> TC.return @@ PP.string "None"
            | Typ_annot_opt_some (type_quantifier, typ) -> begin
                let* type_quantifier' = TypeQuantifier.translate_type_quantifier type_quantifier
                and* typ'             = Type.translate_type typ
                in
                TC.return begin
                  PP.description_list [
                    (
                      PP.string "Type quantifier",
                      FExpr.pp @@ Ast.TypeQuantifier.to_fexpr type_quantifier'
                    );
                    (
                      PP.string "Type",
                      FExpr.pp @@ Ast.Type.to_fexpr typ'
                    )
                  ]
                end
              end
          in
          let message = lazy begin
            let properties =
              PP.description_list [
                (
                  PP.string "Function name",
                  PP.string @@ Ast.Identifier.to_string function_name
                );
                (
                  PP.string "Original",
                  PP.string @@ StringOf.Sail.definition full_sail_definition
                );
                (
                  PP.string "Parameter bindings",
                  PP.string @@ StringOf.Sail.pat parts.parameter_bindings
                );
                (
                  PP.string "type_annotation",
                  PP.string @@ StringOf.Sail.type_annotation type_annotation
                );
                (
                  PP.string "tannot_opt",
                  tannot_opt_message
                );
              ]
            in
            PP.vertical [
              PP.format "Translated function %s" (Ast.Identifier.to_string function_name);
              PP.indent properties;
            ]
          end
          in
          TC.log [%here] Logging.info message
        in
        let* is_function_polymorphic : bool =
          let* top_level_type_constraint =
            TC.lookup_definition_opt (Ast.Definition.Select.top_level_type_constraint_definition_named function_name)
          in
          match top_level_type_constraint with
          | Some top_level_type_constraint -> begin
              TC.return top_level_type_constraint.polymorphic
            end
          | None -> begin
              let* () =
                let message = lazy begin
                  PP.format "No top level type constraint found for function %s; assuming it is not polymorphic" (Ast.Identifier.to_string function_name)
                end
                in
                TC.log [%here] Logging.warning message
              in
              TC.return false
            end
        in
        let parameters, function_body =
          let declared_parameter_count =
            let environment = Libsail.Type_check.env_of_pat parts.parameter_bindings
            in
            match Libsail.Type_check.Env.get_val_spec_orig parts.identifier environment with
            | (_, S.Typ_aux (Typ_fn (parameter_types, _), _)) -> List.length parameter_types
            | (_, _)                                         -> 1
            | exception Libsail.Type_error.Type_error _      -> 1
          in
          split_tuple_parameter declared_parameter_count parameters function_body
        in
        let function_body =
          Ast.Statement.simplify function_body
        in
        (*
           The returns that Sail's rewrites leave, such as returns inside loops, are Throws of f's early-return channel
           (see statement_of_early_return); they are resolved in f's body and its loop helpers before the monomorphs copy the body.
        *)
        let* function_body =
          let enclosing : Ast.Definition.Function.t =
            {
              function_name;
              function_type    = { parameters; return_type };
              function_body;
              polymorphic      = is_function_polymorphic;
              monomorphs       = [];
              type_constraints = [];
            }
          in
          let* helpers = TC.loop_functions
          in
          match Exceptions.resolve_early_returns ~enclosing ~helpers with
          | Ok (enclosing, helpers) -> begin
              let* () = TC.set_loop_functions helpers
              in
              TC.return enclosing.function_body
            end
          | Error message -> TC.not_yet_implemented ~message [%here] (Libsail.Ast_util.id_loc parts.identifier)
        in
        let* monomorphs : Ast.Definition.Function.t list =
          match is_function_polymorphic, Configuration.requested_monomorphizations_for function_name with
          | true, None -> begin
              (* we encountered a polymorphic function, but no monomorphizations were requested *)
              let* () =
                let message = lazy begin
                  PP.vertical [
                    PP.format "Encountered polymorphic function %s" (Ast.Identifier.to_string function_name);
                    PP.format "No monomorphizations were requested";
                  ]
                end
                in
                TC.log [%here] Logging.warning message
              in
              TC.return []
            end
          | false, Some _ -> begin
              (* we encountered a monomorphic function, yet monomorphizations were requested; gently inform user of their foolishness *)
              let* () =
                let message = lazy begin
                  PP.format "Monomorphization was requested for the monomorphic function %s" (Ast.Identifier.to_string function_name)
                end
                in
                TC.log [%here] Logging.error message
              in
              TC.return []
            end
          | false, None -> begin
              (* monomorphic function, no monomorphization requests *)
              TC.return []
            end
          | true, Some monomorphization_requests -> begin
              (* polymorphic function with monomorphization requests *)
              let generate_monomorph (monomorphization_request : Configuration.monomorphization_request) : Ast.Definition.Function.t TC.t =
                let substitution (identifier : Ast.Identifier.t) : Ast.Numeric.Expression.t =
                  match List.Assoc.find monomorphization_request.substitutions ~equal:Ast.Identifier.equal identifier with
                  | Some value -> Ast.Numeric.Expression.Constant (Z.of_int value)
                  | None       -> Ast.Numeric.Expression.Id identifier
                in
                let substituted_parameters =
                  let substitute_parameter
                      (parameter_identifier : Ast.Identifier.t)
                      (parameter_type       : Ast.Type.t      ) : Ast.Identifier.t * Ast.Type.t
                    =
                    (
                      parameter_identifier,
                      Ast.Type.simplify @@ Ast.Type.substitute_numeric_expression_identifier substitution parameter_type
                    )
                  in
                  List.map ~f:(Fn.uncurry substitute_parameter) parameters
                in
                let substituted_return_type =
                  Ast.Type.simplify @@ Ast.Type.substitute_numeric_expression_identifier substitution return_type
                in
                let substituted_function_body =
                  Ast.Statement.simplify @@ Ast.Statement.substitute_numeric_expression_identifier substitution function_body
                in
                let monomorph : Ast.Definition.Function.t =
                  {
                    function_name = monomorphization_request.monomorphization_identifier;
                    function_type = {
                      parameters  = substituted_parameters;
                      return_type = substituted_return_type;
                    };
                    function_body = substituted_function_body;
                    polymorphic   = false;
                    monomorphs    = [];
                    type_constraints = [];
                  }
                in
                let* () =
                  let message = lazy begin
                    PP.vertical [
                      PP.format "Generated monomorph";
                      PP.description_list [
                        (
                          PP.string "Polymorphic function name",
                          PP.string @@ Ast.Identifier.to_string function_name
                        );
                        (
                          PP.string "Applied substitutions",
                          PP.vertical begin
                            List.map
                              monomorphization_request.substitutions
                              ~f:(fun (identifier, value) -> begin
                                    PP.horizontal [
                                      PP.string @@ Ast.Identifier.to_string identifier;
                                      PP.string " -> ";
                                      PP.integer value
                                    ]
                                  end)
                          end
                        );
                        (
                          PP.string "Monomorphization",
                          FExpr.pp @@ Ast.Definition.Function.to_fexpr monomorph;
                        )
                      ]
                    ]
                  end
                  in
                  TC.log [%here] Logging.info message
                in
                TC.return monomorph
              in
              TC.map
                monomorphization_requests
                ~f:generate_monomorph
            end
        in
        TC.return @@ Ast.Definition.FunctionDefinition {
          function_name;
          function_type = {
            parameters;
            return_type;
          };
          function_body;
          polymorphic = is_function_polymorphic;
          monomorphs;
          type_constraints;
        }
      end
    | _ -> TC.not_yet_implemented [%here] definition_annotation.loc
  end

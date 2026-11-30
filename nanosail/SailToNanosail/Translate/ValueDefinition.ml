module Big_int = Nat_big_num

module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_defs
  include Libsail.Anf
end

module TC = TranslationContext
open Monads.Notations.Star(TC)


let rec value_of_expression (expression : Sail.type_annotation S.exp) : Ast.Value.t TC.t =
  let S.E_aux (unwrapped_expression, (location, type_annotation)) = expression
  in
  match unwrapped_expression with
  | E_lit literal                            -> Literal.value_of_literal literal (Libsail.Type_check.typ_of_annot (location, type_annotation))
  | E_vector bitvector_elements              -> value_of_bitvector_expression ~location ~type_annotation ~bitvector_elements
  | E_block _                                -> TC.not_yet_implemented [%here] location
  | E_id _                                   -> TC.not_yet_implemented [%here] location
  | E_typ (_, _)                             -> TC.not_yet_implemented [%here] location
  | E_app (_, _)                             -> TC.not_yet_implemented [%here] location
  | E_tuple _                                -> TC.not_yet_implemented [%here] location
  | E_if (_, _, _)                           -> TC.not_yet_implemented [%here] location
  | E_loop (_, _, _, _)                      -> TC.not_yet_implemented [%here] location
  | E_for (_, _, _, _, _, _)                 -> TC.not_yet_implemented [%here] location
  | E_vector_append (_, _)                   -> TC.not_yet_implemented [%here] location
  | E_list _                                 -> TC.not_yet_implemented [%here] location
  | E_cons (_, _)                            -> TC.not_yet_implemented [%here] location
  | E_struct (_, _)                          -> TC.not_yet_implemented [%here] location
  | E_struct_update (_, _)                   -> TC.not_yet_implemented [%here] location
  | E_field (_, _)                           -> TC.not_yet_implemented [%here] location
  | E_match (_, _)                           -> TC.not_yet_implemented [%here] location
  | E_let (_, _, _)                          -> TC.not_yet_implemented [%here] location
  | E_assign (_, _)                          -> TC.not_yet_implemented [%here] location
  | E_sizeof _                               -> TC.not_yet_implemented [%here] location
  | E_return _                               -> TC.not_yet_implemented [%here] location
  | E_exit _                                 -> TC.not_yet_implemented [%here] location
  | E_config _                               -> TC.not_yet_implemented [%here] location
  | E_ref _                                  -> TC.not_yet_implemented [%here] location
  | E_throw _                                -> TC.not_yet_implemented [%here] location
  | E_try (_, _)                             -> TC.not_yet_implemented [%here] location
  | E_assert (_, _)                          -> TC.not_yet_implemented [%here] location
  | E_var (_, _, _)                          -> TC.not_yet_implemented [%here] location
  | E_undef                                  -> TC.not_yet_implemented [%here] location
  | E_internal_plet (_, _, _)                -> TC.not_yet_implemented [%here] location
  | E_internal_return _                      -> TC.not_yet_implemented [%here] location
  | E_internal_value _                       -> TC.not_yet_implemented [%here] location
  | E_internal_assume (_, _)                 -> TC.not_yet_implemented [%here] location
  | E_constraint _                           -> TC.not_yet_implemented [%here] location

and value_of_bitvector_expression
      ~(location : S.l)
      ~(type_annotation : 'a)
      ~(bitvector_elements : Sail.type_annotation S.exp list) : Ast.Value.t TC.t
  =
  let _ = type_annotation in
  (*
    We expect the elements of the vector to be bools (bits).
  *)
  let convert_value_to_bool (value : Ast.Value.t) : bool TC.t =
    match value with
     | Bit b       -> TC.return b
     | Unit        -> TC.not_yet_implemented [%here] location
     | Bool _      -> TC.not_yet_implemented [%here] location
     | Int _       -> TC.not_yet_implemented [%here] location
     | String _    -> TC.not_yet_implemented [%here] location
     | Prod (_, _) -> TC.not_yet_implemented [%here] location
     | Bitvector _ -> TC.not_yet_implemented [%here] location
     | Record _    -> TC.not_yet_implemented [%here] location
     | Enum _      -> TC.not_yet_implemented [%here] location
     | Union _     -> TC.not_yet_implemented [%here] location
     | Sum _       -> TC.not_yet_implemented [%here] location
  in
  let* bitvector_values = TC.map ~f:value_of_expression bitvector_elements
  in
  let* bitvector_bits = TC.map ~f:convert_value_to_bool bitvector_values
  in
  TC.return @@ Ast.Value.Bitvector bitvector_bits


(*
   Converts a value computed by Sail's interpreter to a nanosail value.
   The Sail type of the value is needed to find the names of record and enum types.
*)
let rec value_of_sail_value
      (env      : Libsail.Type_check.env)
      (location : S.l                   )
      (typ      : S.typ                 )
      (value    : S.value               ) : Ast.Value.t TC.t
  =
  let S.Typ_aux (unwrapped_type, _) = Libsail.Type_check.Env.expand_synonyms env typ
  in
  match value with
  | V_int n          -> TC.return @@ Ast.Value.Int n
  | V_bool b         -> TC.return @@ Ast.Value.Bool b
  | V_unit           -> TC.return @@ Ast.Value.Unit
  | V_string s       -> TC.return @@ Ast.Value.String s
  | V_bitvector bits -> begin
      let bool_of_bit (bit : Libsail.Extraction.Bit.bit) : bool TC.t =
        match bit with
        | B0 -> TC.return false
        | B1 -> TC.return true
      in
      let* bits = TC.map ~f:bool_of_bit bits
      in
      TC.return @@ Ast.Value.Bitvector bits
    end
  | V_member constructor_identifier -> begin
      match unwrapped_type with
      | Typ_id type_identifier -> begin
          let* type_identifier        = Identifier.translate_identifier [%here] type_identifier
          and* constructor_identifier = Identifier.translate_identifier [%here] constructor_identifier
          in
          TC.return @@ Ast.Value.Enum { type_identifier; constructor_identifier }
        end
      | Typ_internal_unknown
      | Typ_var _
      | Typ_fn (_, _)
      | Typ_bidir (_, _)
      | Typ_tuple _
      | Typ_app (_, _)
      | Typ_exist (_, _, _) -> TC.fail [%here] "enum value whose type is not an enum type"
    end
  | V_record field_values -> begin
      match unwrapped_type with
      | Typ_id sail_type_identifier -> begin
          let* type_identifier = Identifier.translate_identifier [%here] sail_type_identifier
          in
          let _type_quantifier, field_types = Libsail.Type_check.Env.get_record sail_type_identifier env
          in
          (* Take the fields in the order of the record's definition *)
          let field_value ((field_type, field_identifier) : S.typ * S.id) : (Ast.Identifier.t * Ast.Value.t) TC.t =
            let has_identifier ((identifier, _value) : S.id * S.value) : bool =
              Libsail.Ast_compare.Id.compare identifier field_identifier = 0
            in
            match List.find_opt has_identifier field_values with
            | Some (_, field_value) -> begin
                let* field_identifier' = Identifier.translate_identifier [%here] field_identifier
                and* field_value'      = value_of_sail_value env location field_type field_value
                in
                TC.return (field_identifier', field_value')
              end
            | None -> TC.fail [%here] "record value lacks a field"
          in
          let* fields = TC.map ~f:field_value field_types
          in
          TC.return @@ Ast.Value.Record { type_identifier; fields }
        end
      | Typ_app (_, _)        -> TC.not_yet_implemented ~message:"value of a parameterised record type" [%here] location
      | Typ_internal_unknown
      | Typ_var _
      | Typ_fn (_, _)
      | Typ_bidir (_, _)
      | Typ_tuple _
      | Typ_exist (_, _, _)   -> TC.fail [%here] "record value whose type is not a record type"
    end
  | V_tuple _        -> TC.not_yet_implemented ~message:"tuple value"  [%here] location
  | V_vector _       -> TC.not_yet_implemented ~message:"vector value" [%here] location
  | V_list _         -> TC.not_yet_implemented ~message:"list value"   [%here] location
  | V_real _         -> TC.not_yet_implemented ~message:"real value"   [%here] location
  | V_ref _          -> TC.not_yet_implemented ~message:"reference"    [%here] location
  | V_ctor (constructor_identifier, arguments) -> value_of_union_value env location typ constructor_identifier arguments


(*
   Converts a constructor value computed by Sail's interpreter.

   The interpreter gives the constructor's arguments as a list, one per element of a tuple payload
   ([V_unit] for a constructor of unit). A union translated as a sum (translate-union-as-sum, such as option)
   gives a Sum value; other unions give a Union value, whose fields are flattened as in the union's definition.
*)
and value_of_union_value
      (env                    : Libsail.Type_check.env)
      (location               : S.l                   )
      (typ                    : S.typ                 )
      (constructor_identifier : S.id                  )
      (arguments              : S.value list          ) : Ast.Value.t TC.t
  =
  let S.Typ_aux (unwrapped_type, _) = Libsail.Type_check.Env.expand_synonyms env typ
  in
  let union_type : (S.id * S.typ_arg list) option =
    match unwrapped_type with
    | Typ_id identifier                -> Some (identifier, [])
    | Typ_app (identifier, arguments)  -> Some (identifier, arguments)
    | Typ_internal_unknown
    | Typ_var _
    | Typ_fn (_, _)
    | Typ_bidir (_, _)
    | Typ_tuple _
    | Typ_exist (_, _, _)              -> None
  in
  match union_type with
  | None -> TC.fail [%here] "union value whose type is not a union type"
  | Some (union_identifier, type_arguments) -> begin
      match Libsail.Ast_compare.Bindings.find_opt union_identifier (Libsail.Type_check.Env.get_variants env) with
      | None -> TC.fail [%here] "union value whose type is not a union type"
      | Some (type_quantifier, constructors) -> begin
          let has_identifier (S.Tu_aux (Tu_ty_id (_, identifier), _) : S.type_union) : bool =
            Libsail.Ast_compare.Id.compare identifier constructor_identifier = 0
          in
          (* the payload's type, with the union's type parameters replaced by the type's arguments *)
          let* payload_type : S.typ =
            match List.find_opt has_identifier constructors with
            | None -> TC.fail [%here] "union value with an unknown constructor"
            | Some (S.Tu_aux (Tu_ty_id (payload_type, _), _)) -> begin
                let parameters = List.map Libsail.Ast_util.kopt_kid (Libsail.Ast_util.quant_kopts type_quantifier)
                in
                if
                  List.length parameters <> List.length type_arguments
                then
                  TC.fail [%here] "union type with a different number of arguments than its definition has parameters"
                else
                  TC.return @@ List.fold_left2 (fun payload_type kid argument -> Libsail.Ast_util.typ_subst kid argument payload_type) payload_type parameters type_arguments
              end
          in
          (* flattened as the union's definition flattens them (Variant.translate_regular_variant), by the translated type *)
          let* field_types : S.typ list =
            let* translated_payload_type = Type.translate_type payload_type
            in
            match translated_payload_type with
            | Unit     -> TC.return []
            | Tuple _  -> begin
                let S.Typ_aux (unwrapped_payload_type, _) = Libsail.Type_check.Env.expand_synonyms env payload_type
                in
                match unwrapped_payload_type with
                | Typ_tuple types      -> TC.return types
                | Typ_internal_unknown
                | Typ_id _
                | Typ_var _
                | Typ_fn (_, _)
                | Typ_bidir (_, _)
                | Typ_app (_, _)
                | Typ_exist (_, _, _)  -> TC.fail [%here] "union constructor whose payload translates to a tuple but is no Sail tuple"
              end
            | Int _
            | Bool
            | String
            | Bit
            | List _
            | Enum _
            | Bitvector _
            | Sum (_, _)
            | Variant _
            | Record _
            | Application (_, _)
            | Alias (_, _)
            | Range (_, _)
            | Function _
            | TypeVariable _
            | Nat
            | Vector (_, _)
            | Implicit _ -> TC.return [ payload_type ]
          in
          let* field_values : S.value list =
            match field_types, arguments with
            | [], []                                                               -> TC.return []
            | [], [ V_unit ]                                                       -> TC.return []
            | _ , _ when List.length field_types = List.length arguments           -> TC.return arguments
            | _ , [ V_tuple elements ] when List.length field_types = List.length elements -> TC.return elements
            | _ , _                                                                -> TC.fail [%here] "union value whose arguments do not match its constructor"
          in
          let* fields : Ast.Value.t list =
            TC.map ~f:(fun (field_type, field_value) -> value_of_sail_value env location field_type field_value) (List.combine field_types field_values)
          in
          let* type_identifier        = Identifier.translate_identifier [%here] union_identifier
          and* constructor_identifier = Identifier.translate_identifier [%here] constructor_identifier
          in
          match Configuration.sum_union_for type_identifier with
          | Some sum_union -> begin
              let* side : Ast.SumSide.t =
                if Ast.Identifier.equal constructor_identifier sum_union.left_constructor then TC.return Ast.SumSide.Left
                else if Ast.Identifier.equal constructor_identifier sum_union.right_constructor then TC.return Ast.SumSide.Right
                else TC.fail [%here] "value of a union translated as a sum with a constructor that is neither side"
              in
              (* each side of the sum holds one value: unit for a constructor of unit (see Variant.translate_sum) *)
              let* value : Ast.Value.t =
                match fields with
                | []        -> TC.return Ast.Value.Unit
                | [ field ] -> TC.return field
                | _         -> TC.not_yet_implemented ~message:"value of a sum whose side holds a tuple" [%here] location
              in
              let* translated_type = Type.translate_type typ
              in
              match translated_type with
              | Sum (left_type, right_type) -> TC.return @@ Ast.Value.Sum { side; left_type; right_type; value }
              | Int _
              | Bool
              | String
              | Bit
              | List _
              | Unit
              | Enum _
              | Bitvector _
              | Tuple _
              | Variant _
              | Record _
              | Application (_, _)
              | Alias (_, _)
              | Range (_, _)
              | Function _
              | TypeVariable _
              | Nat
              | Vector (_, _)
              | Implicit _ -> TC.fail [%here] "value of a union translated as a sum whose type is not a sum"
            end
          | None -> begin
              match type_arguments with
              | [] -> TC.return @@ Ast.Value.Union { type_identifier; constructor_identifier; fields }
              | _  -> TC.not_yet_implemented ~message:"value of a parameterised union type" [%here] location
            end
        end
    end


(*
   The value of a top-level let.

   Literals are translated directly. Other expressions (calls, structs, struct updates,
   references to other top-level lets, ...) are evaluated at translation time by Sail's
   interpreter (see SailToNanosail.translate); the Rocq definition holds the resulting value.
*)
let value_of_top_level_let
      (identifier : S.id                         )
      (expression : Sail.type_annotation S.exp   ) : Ast.Value.t TC.t
  =
  let S.E_aux (unwrapped_expression, (location, _)) = expression
  in
  let is_literal : bool =
    match unwrapped_expression with
    | E_lit _                  -> true
    | E_vector _               -> true
    | E_block _                -> false
    | E_id _                   -> false
    | E_typ (_, _)             -> false
    | E_app (_, _)             -> false
    | E_tuple _                -> false
    | E_if (_, _, _)           -> false
    | E_loop (_, _, _, _)      -> false
    | E_for (_, _, _, _, _, _) -> false
    | E_vector_append (_, _)   -> false
    | E_list _                 -> false
    | E_cons (_, _)            -> false
    | E_struct (_, _)          -> false
    | E_struct_update (_, _)   -> false
    | E_field (_, _)           -> false
    | E_match (_, _)           -> false
    | E_let (_, _, _)          -> false
    | E_assign (_, _)          -> false
    | E_sizeof _               -> false
    | E_return _               -> false
    | E_exit _                 -> false
    | E_config _               -> false
    | E_ref _                  -> false
    | E_throw _                -> false
    | E_try (_, _)             -> false
    | E_assert (_, _)          -> false
    | E_var (_, _, _)          -> false
    | E_undef                  -> false
    | E_internal_plet (_, _, _)-> false
    | E_internal_return _      -> false
    | E_internal_value _       -> false
    | E_internal_assume (_, _) -> false
    | E_constraint _           -> false
  in
  if is_literal
  then value_of_expression expression
  else begin
      let* evaluated_value = TC.lookup_evaluated_top_level_value identifier
      in
      match evaluated_value with
      | Some (Ok value) -> begin
          let env = Libsail.Type_check.env_of expression
          and typ = Libsail.Type_check.typ_of expression
          in
          value_of_sail_value env location typ value
        end
      | Some (Error reason) -> TC.not_yet_implemented ~message:("Sail's interpreter could not evaluate this top-level let: " ^ reason) [%here] location
      | None                -> TC.not_yet_implemented ~message:"Sail's interpreter did not evaluate this top-level let" [%here] location
    end


let translate_value_definition
      (_definition_annotation : Sail.definition_annotation    )
      (pattern                : Sail.type_annotation S.pat    )
      (expression             : Sail.type_annotation S.exp    )
  =
  TC.translation_block [%here] (PP.string "Translating value definition") begin
    let S.P_aux (pattern, (pattern_location, _)) = pattern
    in
    let* identifier, translation =
      match pattern with
      | S.P_id identifier -> begin
          match identifier with
          | S.Id_aux (S.Id identifier, _identifier_location) -> begin
              let sail_identifier = S.Id_aux (S.Id identifier, _identifier_location)
              and identifier      = Ast.Identifier.mk identifier
              in
              let* value = value_of_top_level_let sail_identifier expression
              in
              TC.return (identifier, Ast.Definition.ValueDefinition { identifier; value })
            end
          | S.Id_aux (S.Operator _, _) -> TC.not_yet_implemented [%here] pattern_location
          | S.Id_aux (S.And_bool, _)   -> TC.not_yet_implemented [%here] pattern_location
          | S.Id_aux (S.Or_bool, _)    -> TC.not_yet_implemented [%here] pattern_location
        end
      | S.P_typ (_typ, pattern)         -> begin
          let S.P_aux (unwrapped_pattern, _) = pattern
          in
          match unwrapped_pattern with
          | S.P_id identifier -> begin
              match identifier with
              | S.Id_aux (S.Id identifier, _identifier_location) -> begin
                  let sail_identifier = S.Id_aux (S.Id identifier, _identifier_location)
                  and identifier      = Ast.Identifier.mk identifier
                  in
                  let* value = value_of_top_level_let sail_identifier expression
                  in
                  TC.return @@ (identifier, Ast.Definition.ValueDefinition { identifier; value })
                end
              | S.Id_aux (S.Operator _, _) -> TC.not_yet_implemented [%here] pattern_location
              | S.Id_aux (S.And_bool, _)   -> TC.not_yet_implemented [%here] pattern_location
              | S.Id_aux (S.Or_bool, _)    -> TC.not_yet_implemented [%here] pattern_location
            end
          | S.P_lit _                     -> TC.not_yet_implemented [%here] pattern_location
          | S.P_wild                      -> TC.not_yet_implemented [%here] pattern_location
          | S.P_or (_, _)                 -> TC.not_yet_implemented [%here] pattern_location
          | S.P_not _                     -> TC.not_yet_implemented [%here] pattern_location
          | S.P_as (_, _)                 -> TC.not_yet_implemented [%here] pattern_location
          | S.P_typ (_, _)                -> TC.not_yet_implemented [%here] pattern_location
          | S.P_var (_, _)                -> TC.not_yet_implemented [%here] pattern_location
          | S.P_app (_, _)                -> TC.not_yet_implemented [%here] pattern_location
          | S.P_vector _                  -> TC.not_yet_implemented [%here] pattern_location
          | S.P_vector_concat _           -> TC.not_yet_implemented [%here] pattern_location
          | S.P_vector_subrange (_, _, _) -> TC.not_yet_implemented [%here] pattern_location
          | S.P_tuple _                   -> TC.not_yet_implemented [%here] pattern_location
          | S.P_list _                    -> TC.not_yet_implemented [%here] pattern_location
          | S.P_cons (_, _)               -> TC.not_yet_implemented [%here] pattern_location
          | S.P_string_append _           -> TC.not_yet_implemented [%here] pattern_location
          | S.P_struct (_, _, _)          -> TC.not_yet_implemented [%here] pattern_location
        end
      | S.P_lit _                      -> TC.not_yet_implemented [%here] pattern_location
      | S.P_wild                       -> TC.not_yet_implemented [%here] pattern_location
      | S.P_or (_, _)                  -> TC.not_yet_implemented [%here] pattern_location
      | S.P_not _                      -> TC.not_yet_implemented [%here] pattern_location
      | S.P_as (_, _)                  -> TC.not_yet_implemented [%here] pattern_location
      | S.P_var (_, _)                 -> TC.not_yet_implemented [%here] pattern_location
      | S.P_app (_, _)                 -> TC.not_yet_implemented [%here] pattern_location
      | S.P_vector _                   -> TC.not_yet_implemented [%here] pattern_location
      | S.P_vector_concat _            -> TC.not_yet_implemented [%here] pattern_location
      | S.P_vector_subrange (_, _, _)  -> TC.not_yet_implemented [%here] pattern_location
      | S.P_tuple _                    -> TC.not_yet_implemented [%here] pattern_location
      | S.P_list _                     -> TC.not_yet_implemented [%here] pattern_location
      | S.P_cons (_, _)                -> TC.not_yet_implemented [%here] pattern_location
      | S.P_string_append _            -> TC.not_yet_implemented [%here] pattern_location
      | S.P_struct (_, _, _)           -> TC.not_yet_implemented [%here] pattern_location
    in
    let* () = TC.log [%here] Logging.info @@ lazy (PP.format "Translated value definition %s" @@ Ast.Identifier.to_string identifier)
    in
    TC.return translation
  end

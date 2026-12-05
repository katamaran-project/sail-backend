open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* Name for the inductive type listing all variant/union types *)
let records_inductive_type_identifier = Identifier.mk "Records"

let derive_constructor_from_identifier identifier =
  RocqIdentifier.record_constructor_name identifier


(*
   A record family (see Ast.TypeDef.Record.family_parameters): struct S('m) = { value : bits(8 * 'm) } becomes Record S (kid__m : nat),
   whose tag in Records takes the parameter too (Rs (kid__m : nat)).
*)
let is_family (record_definition : Ast.TypeDef.Record.t) : bool =
  not (List.is_empty record_definition.family_parameters)


let parameter_identifiers (record_definition : Ast.TypeDef.Record.t) : Identifier.t list =
  record_definition.family_parameters


(* name applied to the parameters of the record: Rs kid__m, S kid__m *)
let applied_to_parameters (record_definition : Ast.TypeDef.Record.t) (name : PP.t) : PP.t =
  Families.applied_to_parameters (parameter_identifiers record_definition) name


(* The tag of the record in Records, as a pattern binding its parameters *)
let tag_pattern (record_definition : Ast.TypeDef.Record.t) : PP.t =
  applied_to_parameters record_definition (RocqIdentifier.pp @@ RocqIdentifier.reified_record_name record_definition.identifier)


(* The Rocq type of the record at the parameters bound by tag_pattern *)
let denoted_type (record_definition : Ast.TypeDef.Record.t) : PP.t =
  applied_to_parameters record_definition (RocqIdentifier.pp record_definition.identifier)


let pp_record_definition (record_definition : Ast.TypeDef.Record.t) : PP.t GC.t =
  GC.generation_block [%here] "Record definition" begin
    let generate_field field_identifier field_type =
      let* field_type' = Type.pp_value_type field_type
      in
      let projection_identifier =
        RocqIdentifier.record_field_projection_name record_definition.identifier field_identifier
      in
      GC.return (RocqIdentifier.pp projection_identifier, field_type')
    in
    let identifier  = RocqIdentifier.pp record_definition.identifier
    and type_name   = RocqIdentifier.pp @@ Identifier.mk "Set"
    and constructor_identifier = derive_constructor_from_identifier record_definition.identifier
    and parameters  =
      Families.binders (parameter_identifiers record_definition)
    in
    let constructor = RocqIdentifier.pp constructor_identifier
    in
    let* fields     = GC.map ~f:(Fn.uncurry generate_field) record_definition.fields
    in
    let record = Coq.pp_record ~identifier ~parameters ~type_name ~constructor ~fields
    in
    (* the constructor and projections of a family take its parameters implicitly: MkS v, S_value r *)
    let projection_identifiers =
      List.map record_definition.fields ~f:(fun (field_identifier, _) ->
          RocqIdentifier.record_field_projection_name record_definition.identifier field_identifier)
    in
    match Families.implicit_arguments (parameter_identifiers record_definition) (constructor_identifier :: projection_identifiers) with
    | []                -> GC.return record
    | (_ :: _) as arguments -> GC.return @@ PP.vertical (record :: arguments)
  end


let generate_tags (record_definitions : (Sail.sail_definition * Ast.TypeDef.Record.t) list) =
  let record_definitions =
    List.map ~f:snd record_definitions
  in
  let identifier = RocqIdentifier.pp records_inductive_type_identifier
  and typ = PP.string "Set"
  and tag_of_record (record_definition : Ast.TypeDef.Record.t) =
    let id = RocqIdentifier.reified_record_name record_definition.identifier
    in
    RocqIdentifier.pp id
  and tag_parameters (record_definition : Ast.TypeDef.Record.t) : PP.t =
    PP.separate_horizontally ~separator:PP.space @@ Families.binders (parameter_identifiers record_definition)
  in
  GC.block begin
    GC.pp_inductive_type
      identifier
      typ
      (fun add_constructor ->
         GC.iter
           ~f:(fun record_definition ->
               add_constructor ~parameters:(tag_parameters record_definition) @@ tag_of_record record_definition
             )
           record_definitions
      )
  end


let generate_tag_match
    ?(scope               : string option                                      = None)
    ~(matched_identifier  : Identifier.t                                         )
    ~(record_definitions  : Ast.TypeDef.Record.t list                        )
    ~(record_case_handler : Ast.TypeDef.Record.t -> (PP.t * PP.t) GC.t       ) () : PP.t GC.t
  =
  let scope = Option.map ~f:PP.string scope
  in
  let* cases = GC.map ~f:record_case_handler record_definitions
  in
  GC.return @@ Coq.pp_match ~scope (RocqIdentifier.pp matched_identifier) cases



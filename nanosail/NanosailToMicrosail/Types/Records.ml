open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* Name for the inductive type listing all variant/union types *)
let records_inductive_type_identifier = Ast.Identifier.mk "Records"

let derive_constructor_from_identifier identifier =
  Identifier.record_constructor_name identifier


(*
   A record family (see Ast.TypeFamily): struct S('m) = { value : bits(8 * 'm) } becomes Record S (kid__m : nat),
   whose tag in Records takes the parameter too (Rs (kid__m : nat)).
*)
let is_family (record_definition : Ast.Definition.Type.Record.t) : bool =
  Ast.TypeFamily.is_family record_definition.type_quantifier


let parameter_identifiers (record_definition : Ast.Definition.Type.Record.t) : Ast.Identifier.t list =
  Ast.TypeFamily.parameters record_definition.type_quantifier


(* name applied to the parameters of the record: Rs kid__m, S kid__m *)
let applied_to_parameters (record_definition : Ast.Definition.Type.Record.t) (name : PP.t) : PP.t =
  Families.applied_to_parameters (parameter_identifiers record_definition) name


(* The tag of the record in Records, as a pattern binding its parameters *)
let tag_pattern (record_definition : Ast.Definition.Type.Record.t) : PP.t =
  applied_to_parameters record_definition (Identifier.pp @@ Identifier.reified_record_name record_definition.identifier)


(* The Rocq type of the record at the parameters bound by tag_pattern *)
let denoted_type (record_definition : Ast.Definition.Type.Record.t) : PP.t =
  applied_to_parameters record_definition (Identifier.pp record_definition.identifier)


let pp_record_definition (record_definition : Ast.Definition.Type.Record.t) : PP.t GC.t =
  GC.generation_block [%here] "Record definition" begin
    let generate_field field_identifier field_type =
      let* field_type' = Type.coq_type_of_nanotype field_type
      in
      let projection_identifier =
        Identifier.record_field_projection_name record_definition.identifier field_identifier
      in
      GC.return (Identifier.pp projection_identifier, field_type')
    in
    let identifier  = Identifier.pp record_definition.identifier
    and type_name   = Identifier.pp @@ Ast.Identifier.mk "Set"
    and constructor_identifier = derive_constructor_from_identifier record_definition.identifier
    and parameters  =
      Families.binders (parameter_identifiers record_definition)
    in
    let constructor = Identifier.pp constructor_identifier
    in
    let* fields     = GC.map ~f:(Fn.uncurry generate_field) record_definition.fields
    in
    let record = Coq.pp_record ~identifier ~parameters ~type_name ~constructor ~fields
    in
    (* the constructor and projections of a family take its parameters implicitly: MkS v, S_value r *)
    let projection_identifiers =
      List.map record_definition.fields ~f:(fun (field_identifier, _) ->
          Identifier.record_field_projection_name record_definition.identifier field_identifier)
    in
    match Families.implicit_arguments (parameter_identifiers record_definition) (constructor_identifier :: projection_identifiers) with
    | []                -> GC.return record
    | (_ :: _) as arguments -> GC.return @@ PP.vertical (record :: arguments)
  end


let generate_tags (record_definitions : (Sail.sail_definition * Ast.Definition.Type.Record.t) list) =
  let record_definitions =
    Ast.Definition.Select.drop_sail_definitions record_definitions
  in
  let identifier = Identifier.pp records_inductive_type_identifier
  and typ = PP.string "Set"
  and tag_of_record (record_definition : Ast.Definition.Type.Record.t) =
    let id = Identifier.reified_record_name record_definition.identifier
    in
    Identifier.pp id
  and tag_parameters (record_definition : Ast.Definition.Type.Record.t) : PP.t =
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
    ~(matched_identifier  : Ast.Identifier.t                                         )
    ~(record_definitions  : Ast.Definition.Type.Record.t list                        )
    ~(record_case_handler : Ast.Definition.Type.Record.t -> (PP.t * PP.t) GC.t       ) () : PP.t GC.t
  =
  let scope = Option.map ~f:PP.string scope
  in
  let* cases = GC.map ~f:record_case_handler record_definitions
  in
  GC.return @@ Coq.pp_match ~scope (Identifier.pp matched_identifier) cases



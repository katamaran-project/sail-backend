open ExtBase
open Monads.Notations.Star(GenerationContext)


module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* Name for the inductive type listing all enum types *)
let enums_inductive_type_identifier = Identifier.mk "Enums"


let pp_enum_definition (enum_definition : Ast.TypeDef.Enum.t) : PP.t GC.t =
  GC.generation_block [%here] "Enum Definition" begin
    let identifier = RocqIdentifier.pp enum_definition.identifier
    and typ = RocqIdentifier.pp @@ Identifier.mk "Set"
    in
    GC.pp_inductive_type identifier typ (fun add_constructor ->
        GC.iter ~f:add_constructor @@ List.map ~f:RocqIdentifier.pp enum_definition.cases
      )
  end


let generate_tags (enum_definitions : (Sail.sail_definition * Ast.TypeDef.Enum.t) list) : PP.t GC.t =
  let enum_definitions =
    List.map ~f:snd enum_definitions
  in
  let identifier = RocqIdentifier.pp enums_inductive_type_identifier
  and typ = PP.string "Set"
  and tag_of_enum (enum_definition : Ast.TypeDef.Enum.t) =
    let id = RocqIdentifier.reified_enum_name enum_definition.identifier
    in
    RocqIdentifier.pp id
  in
  GC.block begin
    GC.pp_inductive_type
      identifier
      typ
      (
        fun add_constructor -> begin
            let* () = add_constructor @@ RocqIdentifier.pp Registers.regname_tag
            in
            GC.iter
              ~f:(fun enum_identifier ->
                  add_constructor @@ tag_of_enum enum_identifier
                )
              enum_definitions
          end
      )
  end


let generate_enum_finiteness (enum_definition  : Ast.TypeDef.Enum.t) =
  let identifier = RocqIdentifier.pp @@ enum_definition.identifier
  and type_name  = RocqIdentifier.pp @@ enum_definition.identifier
  and values     = List.map ~f:RocqIdentifier.pp enum_definition.cases
  in
  Coq.pp_finite_instance ~identifier ~type_name ~values


let generate_finiteness (enum_definitions : (Sail.sail_definition * Ast.TypeDef.Enum.t) list) =
  let definitions = List.map ~f:snd enum_definitions
  in
  List.map ~f:generate_enum_finiteness definitions

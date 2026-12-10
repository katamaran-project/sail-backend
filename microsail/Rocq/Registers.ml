open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* Name for the inductive type listing all registers *)
let regname_inductive_type_identifier =
  Identifier.mk "RegName" (* todo make configurable *)


let regname_tag =
  Identifier.mk "regname" (* todo make configurable *)


(* todo improve name *)
let pp_reg_inductive_type (registers : (Sail.sail_definition * Ast.Reg.t) list) : PP.t GC.t =
  let identifier =
    PP.annotate [%here] @@ PP.string "Reg"
  and typ =
    PP.annotate [%here] @@ PP.string "Ty -> Set"
  in
  GC.generation_block [%here] "Reg Inductive Type" begin
    GC.block begin
      GC.pp_annotate [%here] begin
        GC.pp_inductive_type identifier typ (fun add_constructor ->
            let make_constructor ((sail_definition, register) : Sail.sail_definition * Ast.Reg.t) : unit GC.t =
              let identifier =
                PP.annotate [%here] @@ RocqIdentifier.pp register.identifier
              in
              let* register_type =
                GC.pp_annotate [%here] @@ Type.pp_ty register.typ
              in
              let typ =
                PP.annotate [%here] begin
                  Coq.pp_application
                    (PP.string "Reg")
                    [ PP.(surround parens) register_type ]
                end
              in
              add_constructor ~typ ~origin:(Definition { kind = Register; originals = [ sail_definition ] }) identifier
            in
            GC.iter ~f:make_constructor registers
          )
      end
    end
  end


let pp_reg_definition () : PP.t GC.t =
  GC.block begin
      GC.return @@ PP.annotate [%here] @@ PP.string "Definition 𝑹𝑬𝑮 : Ty -> Set := Reg."
    end


let translate_regname (register_identifier : Identifier.t) : Identifier.t =
  let prefix = "RegName_"
  in
  Identifier.mk @@ Printf.sprintf "%s%s" prefix (Identifier.to_string register_identifier)

(*
  Defines RegName inductive type enumerating all registers

  (*
    Registers' initial values

    R1
      <initial value R1>
    R2
      <initial value R2>
    R3
      <initial value R3>
    R4
      <initial value R4>
 *)
  Inductive RegName : Set :=
  | translate_regname(R1)
  | translate_regname(R2)
  | translate_regname(R3)
  | translate_regname(R4)
  .

*)
let pp_regname_inductive_type (registers : Ast.Reg.t list) : PP.t GC.t =
  let register_names =
    List.map ~f:(fun (register : Ast.Reg.t) -> register.identifier) registers
  in
  let* inductive_type =
    let type_name =
      PP.annotate [%here] begin
          RocqIdentifier.pp regname_inductive_type_identifier
        end
    and typ =
      PP.annotate [%here] begin
          PP.string "Set"
        end
    in
    GC.block begin
      GC.pp_inductive_type type_name typ (fun add_constructor ->
          GC.iter register_names ~f:(fun name -> add_constructor @@ RocqIdentifier.pp @@ translate_regname name)
        )
      end

  and* initial_values =
    let format_initial_value (initial_value : Ast.Reg.initial_value) : PP.t GC.t =
      match initial_value with
      | NoneSpecified -> GC.return @@ PP.string "<no initial value specified>"
      | Specified value -> ValueDefinitions.pp_value value
      | RawSpecified raw_string -> GC.return @@ PP.horizontal [ PP.string "<raw> "; PP.string raw_string ]
    in
    let format_register (register : Ast.Reg.t) : (PP.t * PP.t) GC.t =
      let register_id =
        RocqIdentifier.pp register.identifier
      in
      let* initial_value =
        format_initial_value register.initial_value
      in
      GC.return @@ (register_id, initial_value)
    in
    let* description_pairs =
      GC.map ~f:format_register registers
    in
    GC.return @@ PP.description_list description_pairs

  in
  GC.generation_block [%here] "Regname Inductive Type" begin
    GC.block begin
      GC.return begin
        PP.annotate [%here] begin
          PP.vertical [
            Coq.pp_multiline_comment @@ PP.vertical [
              PP.string "Registers' initial values";
              PP.string "";
              initial_values;
            ];
            inductive_type
          ]
        end
      end
    end
  end


(*
   EqDec instance for sigT Reg (see EqDec.pp_register_instance).
*)
let pp_instance_reg_eq_dec (register_names : PP.t list) : PP.t GC.t =
  GC.block begin
    GC.generation_block [%here] "REG_eq_dec Instance" begin
      GC.return @@ PP.annotate [%here] @@ EqDec.pp_register_instance register_names
    end
  end


let pp_reg_finite (register_names : PP.t list) : PP.t GC.t =
  let enum_values =
    let enum_value_of_register_name register_name =
      PP.annotate [%here] @@ Coq.pp_application
        (PP.string "existT")
        [
          PP.underscore;
          register_name
        ]
    in
    PP.annotate [%here] @@ Coq.pp_list (List.map ~f:enum_value_of_register_name register_names)
  in
  GC.block begin
    GC.generation_block [%here] "REG_finite Instance" begin
      GC.return begin
        PP.(
          Coq.pp_sentence @@ vertical (
            [
              string "Program Instance 𝑹𝑬𝑮_finite : finite.Finite (sigT Reg) :=";
              PP.indent begin
                Coq.pp_record_value [
                  (string "finite.enum", enum_values)
                ]
              end
            ]
          )
        )
      end
    end
  end


let pp_obligation_tactic () : PP.t GC.t =
  GC.generation_block [%here] "Obligation Tactic" begin
    GC.return begin
      PP.vertical @@ List.map ~f:PP.string [
        "Local Obligation Tactic :=";
        "  finite_from_eqdec."
      ]
    end
  end


let pp_regdeclkit (registers : (Sail.sail_definition * Ast.Reg.t) list) : PP.t GC.t =
  let register_names =
    List.map registers ~f:(fun ((_, register) : Sail.sail_definition * Ast.Reg.t) -> RocqIdentifier.pp register.identifier)
  in
  let* section_contents =
    let* items = GC.sequence [
      pp_reg_inductive_type registers;
      pp_reg_definition ();
      pp_instance_reg_eq_dec register_names;
      pp_obligation_tactic ();
      pp_reg_finite register_names
    ]
    in
    GC.return @@ PP.annotate [%here] @@ PP.paragraphs items
  in
  GC.block begin
    GC.return begin
      PP.annotate [%here] begin
        Coq.pp_section (PP.string "RegDeclKit") section_contents
      end
    end
  end


let pp_register_finiteness (registers : Ast.Reg.t list) : PP.t GC.t =
  let translated_register_identifiers =
    List.map registers ~f:(fun (register : Ast.Reg.t) -> translate_regname register.identifier)
  in
  let identifier = PP.annotate [%here] @@ RocqIdentifier.pp regname_inductive_type_identifier
  and type_name  = PP.annotate [%here] @@ RocqIdentifier.pp regname_inductive_type_identifier
  and values     = List.map ~f:(fun id -> PP.annotate [%here] @@ RocqIdentifier.pp id) translated_register_identifiers
  in
  GC.block begin
      GC.return @@ PP.annotate [%here] @@ Coq.pp_finite_instance ~identifier ~type_name ~values
    end

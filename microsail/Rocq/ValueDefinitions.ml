open ExtBase
open Monads.Notations.Star(GenerationContext)


module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(*
   Rocq term for a value (see Ast.Val), of type Val σ where σ is the µSail type of the value.

   Records use Rocq's record syntax with the prefixed projection names (see RocqIdentifier.record_field_projection_name):

     {| Capability_tag := false; Capability_address := @bv.mk 32 0 I; ... |}

   Enum values are the constructors of the enum's inductive type.
   Union values are the constructors of the union's inductive type, applied to the fields,
   and values of a union translated as a sum are injections (inl or inr).
*)
let rec pp_value (value : Ast.Val.t) : PP.t GC.t =
  match value with
  | Unit         -> GC.return @@ PP.annotate [%here] @@ PP.(string "tt")
  | Int n        -> GC.return @@ PP.annotate [%here] @@ Coq.pp_scope ~scope:(PP.string "Z") PP.(string @@ Z.to_string n)
  | Bool b       -> GC.return @@ PP.annotate [%here] @@ PP.string @@ if b then "true" else "false"
  | String s     -> GC.return @@ PP.annotate [%here] @@ Coq.pp_string s
  | Hole         -> GC.not_yet_implemented [%here]
  | Bit b        -> GC.return @@ PP.annotate [%here] @@ MuSail.Value.pp_bit b
  | Bitvector { size; value } -> GC.return @@ PP.annotate [%here] @@ MuSail.Value.pp_bitvector size value
  | Record { type_identifier; fields } -> begin
      let pp_field (field_identifier, field_value) : (PP.t * PP.t) GC.t =
        let* pp_field_value = pp_value field_value
        in
        let pp_field_identifier =
          RocqIdentifier.pp @@ RocqIdentifier.record_field_projection_name type_identifier field_identifier
        in
        GC.return (pp_field_identifier, PP.(surround parens) pp_field_value)
      in
      let* pp_fields = GC.map ~f:pp_field fields
      in
      GC.return @@ PP.annotate [%here] @@ Coq.pp_record_value pp_fields
    end
  | Enum { constructor } -> begin
      GC.return @@ PP.annotate [%here] @@ RocqIdentifier.pp_reference ~target:Constructor constructor
    end
  | Union { constructor; fields } -> begin
      let* pp_fields = GC.map ~f:pp_value fields
      in
      let pp_constructor = RocqIdentifier.pp_reference ~target:Constructor constructor
      in
      match pp_fields with
      | [] -> GC.return @@ PP.annotate [%here] @@ pp_constructor
      | _  -> GC.return @@ PP.annotate [%here] @@ PP.separate_horizontally ~separator:PP.space (pp_constructor :: List.map ~f:PP.(surround parens) pp_fields)
    end
  | Injection { side; value } -> begin
      let* pp_inner_value = pp_value value
      in
      let injection =
        match side with
        | Left  -> "inl"
        | Right -> "inr"
      in
      GC.return @@ PP.annotate [%here] @@ PP.separate_horizontally ~separator:PP.space [ PP.string injection; PP.(surround parens) pp_inner_value ]
    end


(* Definition width_value : Z := 8%Z; the definition is an error if its Rocq name is ambiguous (see NanosailToMicrosail.ValueNames) *)
let pp_value_definition ((sail_definition, value_definition) : Sail.sail_definition * (Ast.Val.definition, string) Result.t) : PP.t GC.t =
  GC.block begin
      match value_definition with
      | Error message -> GC.fail [%here] message
      | Ok { identifier; typ; value } -> begin
          let identifier = PP.annotate [%here] @@ RocqIdentifier.pp identifier
          in
          let* body = pp_value value
          in
          let* result_type =
            GC.lift_option (Some (Type.pp_value_type typ))
          in
          GC.return begin
            PP.annotate_origin (Definition { kind = Value; originals = [ sail_definition ] }) @@
              PP.annotate [%here] @@ Coq.pp_definition ~identifier ~result_type body
          end
        end
    end


let generate (value_definitions : (Sail.sail_definition * (Ast.Val.definition, string) Result.t) list) : PP.t GC.t =
  let* coq_lines =
    GC.map ~f:pp_value_definition value_definitions
  in
  GC.return @@ PP.annotate [%here] @@ PP.vertical coq_lines

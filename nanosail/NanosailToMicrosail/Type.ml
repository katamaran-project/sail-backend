open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* Prints a type of the muSail IR (see MuSailIR.Ty) *)
let rec pp_ty (typ : MuSailIR.Ty.t) : PP.t GC.t =
  (* ty.<name> *)
  let ty (name : string) : PP.t =
    Identifier.pp @@ Ast.Identifier.mk @@ "ty." ^ name
  in
  (* ty.record (Rs w) or ty.union (Us w): a family at the index *)
  let pp_family (keyword : string) (tag : Ast.Identifier.t) (index : MuSailIR.Ty.size) : PP.t GC.t =
    let* pp_index = Numeric.Expression.pp_size_argument index
    in
    GC.return @@ PP.horizontal [ PP.string keyword; PP.string " ("; Identifier.pp tag; PP.space; pp_index; PP.string ")" ]
  in
  let pp_argument (argument : MuSailIR.Ty.argument) : PP.t GC.t =
    match argument with
    | Type typ               -> pp_ty typ
    | Numeric size           -> Numeric.Expression.pp_size size
    | Constraint constraint_ -> Numeric.Constraint.pp constraint_
  in
  GC.pp_annotate [%here] begin
    match typ with
    | Unit   -> GC.return @@ ty "unit"
    | Bool   -> GC.return @@ ty "bool"
    | Int    -> GC.return @@ ty "int"
    | String -> GC.return @@ ty "string"
    | Bit    -> GC.return @@ ty "bvec 1"
    (* ty.bvec (8), ty.bvec (8 * n) *)
    | Bitvector width -> begin
        let* pp_width = Numeric.Expression.pp_size width
        in
        GC.return @@ Coq.pp_application (ty "bvec") [ PP.(surround parens) pp_width ]
      end
    | Enum identifier -> begin
        GC.return @@ PP.string @@ Printf.sprintf "ty.enum %s" @@ Ast.Identifier.to_string @@ Identifier.reified_enum_name identifier
      end
    | Record { identifier; index = None } -> begin
        GC.return @@ PP.string @@ Printf.sprintf "ty.record %s" @@ Ast.Identifier.to_string @@ Identifier.reified_record_name identifier
      end
    | Record { identifier; index = Some index } -> pp_family "ty.record" (Identifier.reified_record_name identifier) index
    | Union { identifier; index = None } -> begin
        GC.return @@ PP.string @@ Printf.sprintf "ty.union %s" @@ Ast.Identifier.to_string @@ Identifier.reified_variant_name identifier
      end
    | Union { identifier; index = Some index } -> pp_family "ty.union" (Identifier.reified_variant_name identifier) index
    (* (<constructor> (<argument>) ...) *)
    | Application { constructor; arguments } -> begin
        let* pp_constructor = pp_ty constructor
        and* pp_arguments   = GC.map arguments ~f:(fun argument -> GC.lift ~f:PP.(surround parens) @@ pp_argument argument)
        in
        GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space (pp_constructor :: pp_arguments)
      end
    | List element -> begin
        let* pp_element = pp_ty element
        in
        GC.return @@ PP.(surround parens) @@ Coq.pp_application (ty "list") [ pp_element ]
      end
    | Prod (first, second) -> begin
        let* pp_first  = pp_ty first
        and* pp_second = pp_ty second
        in
        GC.return @@ Coq.pp_application (PP.string "ty.prod") [ PP.(surround parens) pp_first; PP.(surround parens) pp_second ]
      end
    | Tuple elements -> begin
        let* pp_elements = GC.map elements ~f:pp_ty
        in
        GC.return @@ Coq.pp_application (PP.string "ty.tuple") [ Coq.pp_list pp_elements ]
      end
    | Sum (left, right) -> begin
        let* pp_left  = pp_ty left
        and* pp_right = pp_ty right
        in
        GC.return @@ PP.(surround parens) @@ Coq.pp_application (ty "sum") [ PP.(surround parens) pp_left; PP.(surround parens) pp_right ]
      end
    | Alias identifier    -> GC.return @@ Identifier.pp @@ Ast.Identifier.add_prefix "ty." identifier
    | Variable identifier -> GC.return @@ Identifier.pp identifier
    | Hole                -> GC.not_yet_implemented [%here]
    | Failure message     -> GC.fail [%here] message
  end


(*
   Prints the Rocq type of the values of a type of the muSail IR, Val σ: Z for ty.int, bv 8 for ty.bvec 8,
   the record or union itself for ty.record or ty.union, Val σ * Val τ for a pair, and unit * Val σ1 * ...
   for a ty.tuple (Katamaran's EnvRec). A type variable has no such type here: a hole.
*)
let rec pp_value_type (typ : MuSailIR.Ty.t) : PP.t GC.t =
  (* <name> (<index>): a family at the index *)
  let pp_family (identifier : Ast.Identifier.t) (index : MuSailIR.Ty.size) : PP.t GC.t =
    let* pp_index = Numeric.Expression.pp_size index
    in
    GC.return @@ Coq.pp_application (Identifier.pp identifier) [ PP.(surround parens) pp_index ]
  in
  let pp_argument (argument : MuSailIR.Ty.argument) : PP.t GC.t =
    match argument with
    | Type typ               -> pp_ty typ
    | Numeric size           -> Numeric.Expression.pp_size size
    | Constraint constraint_ -> Numeric.Constraint.pp constraint_
  in
  GC.pp_annotate [%here] begin
    match typ with
    | Unit   -> GC.return @@ PP.string "Datatypes.unit"
    | Bool   -> GC.return @@ PP.string "Datatypes.bool"
    | Int    -> GC.return @@ PP.string "Z"
    | String -> GC.return @@ PP.string "String.string"
    | Bit    -> GC.return @@ PP.string "(bv 1)"
    | Bitvector width -> begin
        let* pp_width = Numeric.Expression.pp_size_argument width
        in
        GC.return @@ Coq.pp_application (PP.string "bv") [ pp_width ]
      end
    | Enum identifier                           -> GC.return @@ Identifier.pp identifier
    | Record { identifier; index = None }       -> GC.return @@ Identifier.pp identifier
    | Record { identifier; index = Some index } -> pp_family identifier index
    | Union { identifier; index = None }        -> GC.return @@ Identifier.pp identifier
    | Union { identifier; index = Some index }  -> pp_family identifier index
    | Application { constructor; arguments } -> begin
        let* pp_constructor = pp_value_type constructor
        and* pp_arguments   = GC.map arguments ~f:(fun argument -> GC.lift ~f:PP.(surround parens) @@ pp_argument argument)
        in
        GC.return @@ Coq.pp_application pp_constructor pp_arguments
      end
    | List element -> begin
        let* pp_element = pp_value_type element
        in
        GC.return @@ Coq.pp_application (PP.string "list") [ PP.(surround parens) pp_element ]
      end
    | Prod (first, second) -> begin
        let* pp_first  = pp_value_type first
        and* pp_second = pp_value_type second
        in
        GC.return @@ Coq.pp_tuple_type [ pp_first; pp_second ]
      end
    (*
       Val (ty.tuple [σ1; σ2; σ3]) is ((unit * Val σ1) * Val σ2) * Val σ3, so a record field of such a type
       must be unit * T1 * T2 * T3 for record_fold to fit (a pair is ty.prod, just T1 * T2)
    *)
    | Tuple elements -> begin
        let* pp_elements = GC.map elements ~f:pp_value_type
        in
        GC.return @@ Coq.pp_tuple_type (PP.string "unit" :: pp_elements)
      end
    | Sum (left, right) -> begin
        let* pp_left  = pp_value_type left
        and* pp_right = pp_value_type right
        in
        GC.return @@ Coq.pp_application (PP.string "Datatypes.sum") [ PP.(surround parens) pp_left; PP.(surround parens) pp_right ]
      end
    | Alias identifier -> GC.return @@ Identifier.pp identifier
    | Variable _       -> GC.not_yet_implemented [%here]
    | Hole             -> GC.not_yet_implemented [%here]
    | Failure message  -> GC.fail [%here] message
  end


(* A nanosail type, translated into the muSail IR (see MuSailIR.Translation.of_type) and printed: ty.bvec 8 *)
let pp_type (typ : Ast.Type.t) : PP.t GC.t =
  let* context = TranslationContext.get
  in
  pp_ty @@ MuSailIR.Translation.of_type ~context typ


(* The Rocq type of the values of a nanosail type, translated into the muSail IR and printed: bv 8 *)
let coq_type_of_nanotype (typ : Ast.Type.t) : PP.t GC.t =
  let* context = TranslationContext.get
  in
  pp_value_type @@ MuSailIR.Translation.of_type ~context typ

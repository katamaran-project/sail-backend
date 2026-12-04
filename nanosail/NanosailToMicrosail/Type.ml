open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


let rec pp_type (typ : Ast.Type.t) : PP.t GC.t =
  (* Tuple of two elements get represented as products *)
  let pp_tuple (subtypes : Ast.Type.t list) =
    let pp_product
        (t1 : Ast.Type.t)
        (t2 : Ast.Type.t) : PP.t GC.t
      =
      let* t1' =
        GC.pp_annotate [%here] @@ pp_type t1
      and* t2' =
        GC.pp_annotate [%here] @@ pp_type t2
      in
      GC.return begin
        PP.annotate [%here] begin
          Coq.pp_application (PP.string "ty.prod") [
            PP.(surround parens) t1';
            PP.(surround parens) t2';
          ]
        end
      end
    in
    match subtypes with
    | []       -> GC.fail [%here] "should not occur"
    | [_]      -> GC.fail [%here] "should not occur"
    | [t1; t2] -> pp_product t1 t2
    | _        -> begin
        let* pp_elts = GC.map ~f:pp_type subtypes
        in
        GC.return begin
          PP.annotate [%here] begin
            Coq.pp_application
              (PP.string "ty.tuple")
              [ Coq.pp_list pp_elts ]
          end
        end
      end

  and pp_list element_type =
    let* pp_element_type = pp_type element_type
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.(surround parens) begin
          Coq.pp_application
            (Identifier.pp @@ Ast.Identifier.mk "ty.list")
            [ pp_element_type ]
        end
      end
    end

  and pp_application
      (constructor    : Ast.Type.t             )
      (type_arguments : Ast.TypeArgument.t list) : PP.t GC.t
    =
    let* pp_constructor =
      GC.pp_annotate [%here] @@ pp_type constructor
    and* pp_type_arguments =
      GC.map ~f:(GC.(compose (return <. PP.(surround parens)) pp_type_argument)) type_arguments
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.(surround parens) begin
          PP.separate_horizontally ~separator:PP.space (pp_constructor :: pp_type_arguments)
        end
      end
    end

  (*
     ty.sum <left_type> <right_type>
  *)
  and pp_sum
      (left_type  : Ast.Type.t)
      (right_type : Ast.Type.t) : PP.t GC.t
    =
    let* pp_left_type  = GC.pp_annotate [%here] @@ pp_type left_type
    and* pp_right_type = GC.pp_annotate [%here] @@ pp_type right_type
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.(surround parens) begin
          Coq.pp_application
            (Identifier.pp @@ Ast.Identifier.mk "ty.sum")
            [
              PP.(surround parens) pp_left_type;
              PP.(surround parens) pp_right_type;
            ]
        end
      end
    end

  and pp_bitvector (nexpr : Ast.Numeric.Expression.t) : PP.t GC.t =
    let* pp_nexpr =
      (*
         Simplified, so that Rocq sees the width Sail means: bits(8 * 'n / 8) must be ty.bvec n,
         since (8 * n) / 8 is not convertible to n for a variable n.
      *)
      GC.pp_annotate [%here] @@ Numeric.Expression.pp @@ Ast.Numeric.Expression.simplify nexpr
    in
    GC.return begin
      PP.annotate [%here] begin
        Coq.pp_application
          (Identifier.pp @@ Ast.Identifier.mk "ty.bvec")
          [ PP.(surround parens) pp_nexpr ]
      end
    end

  and pp_enum (identifier : Ast.Identifier.t) : PP.t GC.t =
    let tag =
      Identifier.reified_enum_name identifier
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.string @@ Printf.sprintf "ty.enum %s" @@ Ast.Identifier.to_string tag
      end
    end

  and pp_record (identifier : Ast.Identifier.t) : PP.t GC.t =
    let tag =
      Identifier.reified_record_name identifier
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.string @@ Printf.sprintf "ty.record %s" @@ Ast.Identifier.to_string tag
      end
    end

  and pp_variant (identifier : Ast.Identifier.t) : PP.t GC.t =
    let tag =
      Identifier.reified_variant_name identifier
    in
    GC.return begin
      PP.annotate [%here] begin
        PP.string @@ Printf.sprintf "ty.union %s" @@ Ast.Identifier.to_string tag
      end
    end

  and pp_alias id _typ =
    GC.return @@ PP.annotate [%here] @@ Identifier.pp @@ Ast.Identifier.add_prefix "ty." id

  and ty s =
    GC.return @@ PP.annotate [%here] @@ Identifier.pp @@ Ast.Identifier.mk @@ "ty." ^ s

  and pp_type_variable id =
    GC.return @@ PP.annotate [%here] @@ Identifier.pp id

  in
  match typ with
  | Unit                             -> GC.pp_annotate [%here] @@ ty "unit"
  | Bool                             -> GC.pp_annotate [%here] @@ ty "bool"
  | Int _                            -> GC.pp_annotate [%here] @@ ty "int"
  | String                           -> GC.pp_annotate [%here] @@ ty "string"
  | Bit                              -> GC.pp_annotate [%here] @@ ty "bvec 1"   (* Sail's library: type bit = bitvector(1) *)
  | Record id                        -> GC.pp_annotate [%here] @@ pp_record id
  | Variant id                       -> GC.pp_annotate [%here] @@ pp_variant id
  | Application (Variant id, [ NumericExpression width ]) -> begin
      (* a width family (see SailToNanosail.UnionInstances): ty.union (Ures_bits width) *)
      let* pp_width = Numeric.Expression.pp_argument @@ Ast.Numeric.Expression.simplify width
      in
      GC.return @@ PP.annotate [%here] @@ PP.horizontal [
        PP.string "ty.union (";
        Identifier.pp @@ Identifier.reified_variant_name id;
        PP.space;
        pp_width;
        PP.string ")";
      ]
    end
  | Application (Record id, [ NumericExpression width ]) -> begin
      (* a record family (see Types.Records): ty.record (Rs width) *)
      let* pp_width = Numeric.Expression.pp_argument @@ Ast.Numeric.Expression.simplify width
      in
      GC.return @@ PP.annotate [%here] @@ PP.horizontal [
        PP.string "ty.record (";
        Identifier.pp @@ Identifier.reified_record_name id;
        PP.space;
        pp_width;
        PP.string ")";
      ]
    end
  | Application (constructor, targs) -> GC.pp_annotate [%here] @@ pp_application constructor targs
  | Enum id                          -> GC.pp_annotate [%here] @@ pp_enum id
  | List typ                         -> GC.pp_annotate [%here] @@ pp_list typ
  | Tuple ts                         -> GC.pp_annotate [%here] @@ pp_tuple ts
  | Sum (left_type, right_type)      -> GC.pp_annotate [%here] @@ pp_sum left_type right_type
  | Bitvector nexpr                  -> GC.pp_annotate [%here] @@ pp_bitvector nexpr
  | Alias (id, typ)                  -> GC.pp_annotate [%here] @@ pp_alias id typ
  | TypeVariable id                  -> GC.pp_annotate [%here] @@ pp_type_variable id
  | Range (_, _)                     -> GC.pp_annotate [%here] @@ ty "int"
  | Nat                              -> GC.pp_annotate [%here] @@ ty "int"
  | Vector _                         -> GC.not_yet_implemented [%here]
  | Implicit _                       -> GC.not_yet_implemented [%here]
  | Function _                       -> begin
      (*
          Should not occur
          As far as we know, these types only appear in top level type constraints,
          which are not translated into muSail
      *)
      GC.not_yet_implemented [%here]
    end


and coq_type_of_nanotype (nanotype : Ast.Type.t) =
  let coq_type_of_bitvector_type n =
    let* n' =
      GC.pp_annotate [%here] @@ Numeric.Expression.pp_argument n
    in
    GC.return begin
      PP.annotate [%here] begin
        Coq.pp_application
          (PP.string "bv")
          [ n' ]
      end
    end

  and coq_type_of_list_type t =
    let* t' =
      GC.pp_annotate [%here] @@ coq_type_of_nanotype t
    in
    GC.return begin
      PP.annotate [%here] begin
        Coq.pp_application
          (PP.string "list")
          [ PP.(surround parens) t' ]
      end
    end

  and coq_type_of_application t ts =
    let* t   = GC.pp_annotate [%here] @@ coq_type_of_nanotype t
    and* ts' =
      let aux (type_argument : Ast.TypeArgument.t) : PP.t GC.t =
        GC.pp_annotate [%here] @@ GC.lift ~f:PP.(surround parens) @@ pp_type_argument type_argument
      in
      GC.map ~f:aux ts
    in
    GC.return @@ PP.annotate [%here] @@ Coq.pp_application t ts'

  and coq_type_of_tuple ts =
    let* ts' = GC.map ~f:coq_type_of_nanotype ts
    in
    match ts' with
    | []       -> GC.fail [%here] "should not occur"
    | [_]      -> GC.fail [%here] "should not occur"
    | [t1; t2] -> GC.return @@ PP.annotate [%here] @@ Coq.pp_tuple_type [ t1; t2 ]
    (*
       Three or more elements are muSail's ty.tuple, whose values are Katamaran's EnvRec:
       Val (ty.tuple [σ1; σ2; σ3]) is ((unit * Val σ1) * Val σ2) * Val σ3, so a record field of
       such a type must be unit * T1 * T2 * T3 for record_fold to fit (a pair is ty.prod, just T1 * T2).
    *)
    | _        -> GC.return @@ PP.annotate [%here] @@ Coq.pp_tuple_type (PP.string "unit" :: ts')

  (*
     The values of ty.sum σ τ are of type Val σ + Val τ.
  *)
  and coq_type_of_sum left_type right_type =
    let* left_type'  = GC.pp_annotate [%here] @@ coq_type_of_nanotype left_type
    and* right_type' = GC.pp_annotate [%here] @@ coq_type_of_nanotype right_type
    in
    GC.return begin
      PP.annotate [%here] begin
        Coq.pp_application
          (PP.string "Datatypes.sum")
          [
            PP.(surround parens) left_type';
            PP.(surround parens) right_type';
          ]
      end
    end

  in
  match nanotype with
  | Unit                -> GC.return @@ PP.annotate [%here] @@ PP.string "Datatypes.unit"
  | Bool                -> GC.return @@ PP.annotate [%here] @@ PP.string "Datatypes.bool"
  | Int _               -> GC.return @@ PP.annotate [%here] @@ PP.string "Z"
  | String              -> GC.return @@ PP.annotate [%here] @@ PP.string "String.string"
  | Record id           -> GC.return @@ PP.annotate [%here] @@ Identifier.pp id
  | Enum id             -> GC.return @@ PP.annotate [%here] @@ Identifier.pp id
  | Variant id          -> GC.return @@ PP.annotate [%here] @@ Identifier.pp id
  | Alias (id, _)       -> GC.return @@ PP.annotate [%here] @@ Identifier.pp id
  | Bitvector n         -> GC.pp_annotate [%here] @@ coq_type_of_bitvector_type n
  | List t              -> GC.pp_annotate [%here] @@ coq_type_of_list_type t
  | Application (t, ts) -> GC.pp_annotate [%here] @@ coq_type_of_application t ts
  | Tuple ts            -> GC.pp_annotate [%here] @@ coq_type_of_tuple ts
  | Sum (l, r)          -> GC.pp_annotate [%here] @@ coq_type_of_sum l r
  | Bit                 -> GC.return @@ PP.annotate [%here] @@ PP.string "(bv 1)"  (* type bit = bitvector(1) *)
  | Range (_, _)        -> GC.return @@ PP.annotate [%here] @@ PP.string "Z"  (* ranges are erased to ty.int, whose values are Z *)
  | Function _          -> GC.not_yet_implemented [%here]
  | TypeVariable _      -> GC.not_yet_implemented [%here]
  | Nat                 -> GC.return @@ PP.annotate [%here] @@ PP.string "Z"
  | Vector _            -> GC.not_yet_implemented [%here]
  | Implicit _          -> GC.not_yet_implemented [%here]

and pp_type_argument (type_argument : Ast.TypeArgument.t) : PP.t GC.t =
  match type_argument with
  | Type t              -> GC.pp_annotate [%here] @@ pp_type t
  | NumericExpression e -> GC.pp_annotate [%here] @@ Numeric.Expression.pp e
  | Bool nc             -> GC.pp_annotate [%here] @@ Numeric.Constraint.pp nc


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

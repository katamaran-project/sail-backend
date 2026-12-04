(*
   The names of the Rocq definitions of a program's top-level values (Sail lets).

   Sail has separate namespaces for types and values, Rocq has one. A model can define a constant
   twice, as a type and as a value of the same name:

     type width : Int = 32
     let width = sizeof(width)

   The type keeps its name, because types refer to it (bv (width + 1)),
   and the value's definition gets the suffix _value (width_value).
   Values that share no name with a type keep their name.

   This module decides, once per program; Rocq.ValueDefinitions prints the definitions
   and Expressions.pp_top_level_value the uses (exp_val ty.int width_value).
*)
open ExtBase

module Definition = Nanosail.Ast.Definition
module Program    = Nanosail.Ast.Program


(*
   What a value becomes, for each name that a type has: width to Renamed width_value.
   A name that two types have (Sail rejects that) is Ambiguous: the value cannot be named.
*)
type name =
  | Renamed   of Identifier.t
  | Ambiguous

let equal_name (name : name) (name' : name) : bool =
  match name, name' with
  | Renamed identifier , Renamed identifier' -> Identifier.equal identifier identifier'
  | Renamed _          , Ambiguous           -> false
  | Ambiguous          , Ambiguous           -> true
  | Ambiguous          , Renamed _           -> false


(* Keyed by every type name, not only by the names of values: a TopLevelValue is looked up by its name alone *)
type t = name Identifier.Map.t

let equal (names : t) (names' : t) : bool =
  Identifier.Map.equal equal_name names names'


let of_program (program : Program.t) : t =
  let type_names : Identifier.t list =
    List.map ~f:Definition.Type.identifier @@
      Definition.Select.(select (without_sail_definition @@ type_definition @@ of_anything) program.definitions)
  in
  List.fold type_names ~init:Identifier.Map.empty ~f:(fun names type_name ->
      Identifier.Map.update names type_name ~f:(fun existing ->
          match existing with
          | None   -> Renamed (Identifier.add_suffix "_value" type_name)
          | Some _ -> Ambiguous
        )
    )


type error =
  | AmbiguousName of Identifier.t  (* two types have the name of the value *)

let equal_error (error : error) (error' : error) : bool =
  match error, error' with
  | AmbiguousName identifier, AmbiguousName identifier' -> Identifier.equal identifier identifier'


(* The name of the Rocq definition of the top-level value with the given Sail name *)
let rocq_name (names : t) (identifier : Identifier.t) : (Identifier.t, error) Result.t =
  match Identifier.Map.find names identifier with
  | None                   -> Ok identifier
  | Some (Renamed renamed) -> Ok renamed
  | Some Ambiguous         -> Error (AmbiguousName identifier)

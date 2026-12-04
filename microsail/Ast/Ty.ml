(*
   muSail types (Katamaran's Ty), as the translation decides them. Rocq.Type.pp_ty prints
   them.

     bits(8 * 'n / 8)    becomes   Bitvector (Size n)        printed   ty.bvec (n)
     range(0, 7)         becomes   Int                       printed   ty.int
     (int, bool, unit)   becomes   Tuple [Int; Bool; Unit]   printed   ty.tuple [ty.int; ty.bool; ty.unit]

   The sizes inside a type are decided too (see size).
*)
open ExtBase

module Identifier = Nanosail.Ast.Identifier
module Numeric    = Nanosail.Ast.Numeric


(*
   A size inside a type, such as the width of a bitvector, as Rocq gets it: simplified where the type
   asks for it, with the numeric type abbreviations inlined if the configuration asks for it, or a hole
   if Rocq cannot express it inside the function (see Translation.Sizes).
*)
type size =
  | Size    of Numeric.Expression.t
  | Hole    of { message : string }
  | Failure of string                 (* a size the translation rejects, such as an ambiguous abbreviation *)

let equal_size (size : size) (size' : size) : bool =
  match size, size' with
  | Size expression, Size expression'         -> Numeric.Expression.equal expression expression'
  | Hole { message }, Hole { message = message' } -> String.equal message message'
  | Failure message, Failure message'         -> String.equal message message'
  | Size _   , _ -> false
  | Hole _   , _ -> false
  | Failure _, _ -> false

let size_to_string (size : size) : string =
  match size with
  | Size expression   -> Numeric.Expression.to_string expression
  | Hole { message }  -> Printf.sprintf "?(%s)" message
  | Failure message   -> Printf.sprintf "Failure(%s)" message


type t =
  | Unit                                                             (* ty.unit *)
  | Bool                                                             (* ty.bool *)
  | Int                                                              (* ty.int, also for Sail's ranges and nat *)
  | String                                                           (* ty.string *)
  | Bit                                                              (* ty.bvec 1: Sail's bit is bitvector(1) *)
  | Bitvector   of size                                              (* ty.bvec (8) *)
  | Enum        of Identifier.t                                      (* ty.enum Eenum *)
  (* ty.record Rrecord, or ty.record (Rrecord w) for a record family (see Nanosail.Ast.TypeFamily) *)
  | Record      of { identifier : Identifier.t; index : size option }
  (* ty.union Uunion, or ty.union (Uunion w) for a width family *)
  | Union       of { identifier : Identifier.t; index : size option }
  (* (U a b): a type applied to arguments, other than a family *)
  | Application of { constructor : t; arguments : argument list }
  | List        of t                                                 (* ty.list *)
  | Prod        of t * t                                             (* ty.prod: a pair *)
  | Tuple       of t list                                            (* ty.tuple: three or more elements *)
  | Sum         of t * t                                             (* ty.sum *)
  | Alias       of Identifier.t                                      (* ty.<name>: a type abbreviation *)
  | Variable    of Identifier.t                                      (* a type variable *)
  | Hole                                                             (* a type muSail cannot express yet: vectors, ... *)
  | Failure     of string                                            (* a type the translation rejects *)

(* An argument of an Application *)
and argument =
  | Type       of t
  | Numeric    of size                 (* a size, such as 8 in (V 8) *)
  | Constraint of Numeric.Constraint.t


let rec equal (typ : t) (typ' : t) : bool =
  match typ, typ' with
  | Unit, Unit                       -> true
  | Bool, Bool                       -> true
  | Int, Int                         -> true
  | String, String                   -> true
  | Bit, Bit                         -> true
  | Bitvector size, Bitvector size'  -> equal_size size size'
  | Enum identifier, Enum identifier' -> Identifier.equal identifier identifier'
  | Record { identifier; index }, Record { identifier = identifier'; index = index' } -> begin
      Identifier.equal identifier identifier' && Option.equal equal_size index index'
    end
  | Union { identifier; index }, Union { identifier = identifier'; index = index' } -> begin
      Identifier.equal identifier identifier' && Option.equal equal_size index index'
    end
  | Application { constructor; arguments }, Application { constructor = constructor'; arguments = arguments' } -> begin
      equal constructor constructor' && List.equal equal_argument arguments arguments'
    end
  | List element, List element'      -> equal element element'
  | Prod (first, second), Prod (first', second') -> equal first first' && equal second second'
  | Tuple elements, Tuple elements'  -> List.equal equal elements elements'
  | Sum (left, right), Sum (left', right') -> equal left left' && equal right right'
  | Alias identifier, Alias identifier'       -> Identifier.equal identifier identifier'
  | Variable identifier, Variable identifier' -> Identifier.equal identifier identifier'
  | Hole, Hole                       -> true
  | Failure message, Failure message' -> String.equal message message'
  | Unit, _          -> false
  | Bool, _          -> false
  | Int, _           -> false
  | String, _        -> false
  | Bit, _           -> false
  | Bitvector _, _   -> false
  | Enum _, _        -> false
  | Record _, _      -> false
  | Union _, _       -> false
  | Application _, _ -> false
  | List _, _        -> false
  | Prod _, _        -> false
  | Tuple _, _       -> false
  | Sum _, _         -> false
  | Alias _, _       -> false
  | Variable _, _    -> false
  | Hole, _          -> false
  | Failure _, _     -> false

and equal_argument (argument : argument) (argument' : argument) : bool =
  match argument, argument' with
  | Type typ, Type typ'                     -> equal typ typ'
  | Numeric size, Numeric size'             -> equal_size size size'
  | Constraint constraint_, Constraint constraint_' -> Numeric.Constraint.equal constraint_ constraint_'
  | Type _, _       -> false
  | Numeric _, _    -> false
  | Constraint _, _ -> false


(* A readable form, for tests: bvec(8), (int * bool), union U[w] *)
let rec to_string (typ : t) : string =
  let index_to_string (index : size option) : string =
    match index with
    | None       -> ""
    | Some index -> Printf.sprintf "[%s]" (size_to_string index)
  in
  match typ with
  | Unit                                  -> "unit"
  | Bool                                  -> "bool"
  | Int                                   -> "int"
  | String                                -> "string"
  | Bit                                   -> "bit"
  | Bitvector size                        -> Printf.sprintf "bvec(%s)" (size_to_string size)
  | Enum identifier                       -> "enum " ^ Identifier.to_string identifier
  | Record { identifier; index }          -> Printf.sprintf "record %s%s" (Identifier.to_string identifier) (index_to_string index)
  | Union { identifier; index }           -> Printf.sprintf "union %s%s" (Identifier.to_string identifier) (index_to_string index)
  | Application { constructor; arguments } -> begin
      Printf.sprintf "%s(%s)" (to_string constructor) (String.concat ~sep:", " @@ List.map arguments ~f:argument_to_string)
    end
  | List element                          -> Printf.sprintf "list(%s)" (to_string element)
  | Prod (first, second)                  -> Printf.sprintf "(%s * %s)" (to_string first) (to_string second)
  | Tuple elements                        -> Printf.sprintf "tuple(%s)" (String.concat ~sep:", " @@ List.map elements ~f:to_string)
  | Sum (left, right)                     -> Printf.sprintf "(%s + %s)" (to_string left) (to_string right)
  | Alias identifier                      -> "alias " ^ Identifier.to_string identifier
  | Variable identifier                   -> "'" ^ Identifier.to_string identifier
  | Hole                                  -> "?"
  | Failure message                       -> Printf.sprintf "Failure(%s)" message

and argument_to_string (argument : argument) : string =
  match argument with
  | Type typ               -> to_string typ
  | Numeric size           -> size_to_string size
  | Constraint constraint_ -> Numeric.Constraint.to_string constraint_

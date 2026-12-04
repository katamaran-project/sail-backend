(*
   muSail foreign functions (the FunX constructors), as the translation decides them from the externs that
   the function bodies call as foreign functions (see Nanosail.Ast.Extern and Translation.ForeignCalls).
   Rocq.ForeignFunctions prints them, in FunDeclKit and ForeignKit.

     val gcd_int = pure {_: "gcd_int"} : (int, int) -> int

   becomes

     identifier          gcd_int
     implicit_parameters []
     parameter_types     [ Int; Int ]
     result_type         Int
     pure                true
     semantics           Given "Z.gcd arg1 arg2"

   The semantics never fails and never changes the registers; a pure foreign function leaves the memory
   unchanged too. Its result is given by a Rocq term over arg1, arg2, ..., or else unconstrained.
*)
open ExtBase

module Identifier = Nanosail.Ast.Identifier
module Semantics  = Configuration.ForeignFunctionSemantics


type t =
  {
    identifier          : Identifier.t;
    implicit_parameters : (Identifier.t * Nanosail.Ast.Kind.t) list;    (* the widths and type variables of the signature (see Nanosail.Ast.TypeLevelParameters.of_types) *)
    parameter_types     : Ty.t list;
    result_type         : Ty.t;
    pure                : bool;
    semantics           : Semantics.t;
  }


let equal (foreign_function : t) (foreign_function' : t) : bool =
  let equal_parameter ((identifier, kind) : Identifier.t * Nanosail.Ast.Kind.t) ((identifier', kind') : Identifier.t * Nanosail.Ast.Kind.t) : bool =
    Identifier.equal identifier identifier' && Fun.equal_kind kind kind'
  in
  Identifier.equal foreign_function.identifier foreign_function'.identifier
  && List.equal equal_parameter foreign_function.implicit_parameters foreign_function'.implicit_parameters
  && List.equal Ty.equal foreign_function.parameter_types foreign_function'.parameter_types
  && Ty.equal foreign_function.result_type foreign_function'.result_type
  && Bool.equal foreign_function.pure foreign_function'.pure
  && Semantics.equal foreign_function.semantics foreign_function'.semantics


let to_string (foreign_function : t) : string =
  let semantics =
    match foreign_function.semantics with
    | Given term    -> term
    | Unconstrained -> "unconstrained"
  in
  Printf.sprintf "%s %s : [%s] -> %s := %s"
    (if foreign_function.pure then "pure" else "monadic")
    (Identifier.to_string foreign_function.identifier)
    (String.concat ~sep:"; " @@ List.map ~f:Ty.to_string foreign_function.parameter_types)
    (Ty.to_string foreign_function.result_type)
    semantics

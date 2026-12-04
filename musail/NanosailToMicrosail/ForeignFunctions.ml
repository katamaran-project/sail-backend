(*
   Sail externs as muSail foreign functions.

   A Sail extern is a val specification with an extern binding and no Sail body, e.g.

     val emod_int = pure {ocaml: "modulus", ..., _: "emod_int"} : (int, int) -> int

   A call to an extern is translated in one of two ways (see MuSailIR.Translation.of_call):

   * If the extern corresponds to a muSail operation (a shift, a slice, bitvector subtraction,
     equality, ...), the call becomes that operation.
   * Otherwise, the extern is a foreign function: a constructor of FunX with the extern's
     signature, and the call a stm_foreign. Only the externs that are called this way get a
     constructor (see MuSailIR.Translation.foreign_functions and MuSailIR.Translation.ForeignCalls).

   Externs are recognised by their binding (see Ast.Extern.binding_key), not by their Sail name:
   models declare the same builtins under different names (a model may call Sail's sail_shiftleft
   shiftl, for instance).

   The semantics of a foreign function (ForeignCall, see pp_foreign_call_case) never fails and never
   changes the registers: Sail externs cannot write Sail registers. A pure extern leaves the
   memory unchanged; a monadic one may change it in any way. Its result is

   * given by a Rocq term (Semantics.Given): the configuration's (foreign-function-semantics),
     or else the default for the extern's binding (see MuSailIR.Translation.default_semantics);
   * or else unconstrained: any value of the result type. A proof about a caller must then hold
     for every value the call may return, which is how undefined values are treated as well.

   The translation decides all of this (see MuSailIR.Foreign); this module prints it.

   No foreign function reads the memory, so leaving the memory unchanged for pure externs that
   in reality write it (such as tag writes declared pure) cannot be observed.
*)
open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end

module Foreign = MuSailIR.Foreign


(* The names of the parameters, in the signature (FunX) and in the semantics *)
let parameter_name (index : int) : string =
  Printf.sprintf "arg%d" (index + 1)


(* Name of the Rocq definition that computes the result of a foreign function with given semantics *)
let semantics_name (foreign_function : Foreign.t) : PP.t =
  PP.string @@ "semantics_" ^ Ast.Identifier.to_string foreign_function.identifier


(*
   The FunX constructor of the foreign function, e.g.

     | popcount {kid__n : nat} : FunX [ "arg1" ∷ ty.bvec (kid__n) ] (ty.int)

   as the pair of its name and of the rest, for GenerationContext.pp_inductive_type.
*)
let pp_constructor (foreign_function : Foreign.t) : (PP.t * PP.t * PP.t) GC.t =
  let* pp_parameter_types = GC.map ~f:Type.pp_ty foreign_function.parameter_types
  and* pp_result_type     = Type.pp_ty foreign_function.result_type
  in
  let pp_parameters =
    Coq.pp_list @@ List.mapi pp_parameter_types ~f:(fun index pp_type -> MuSail.pp_bind (PP.string @@ parameter_name index) pp_type)
  in
  let pp_implicit_parameters =
    TypeLevelParameterPrinting.pp_binders foreign_function.implicit_parameters
  in
  let pp_type =
    PP.separate_horizontally ~separator:PP.space [ PP.string "FunX"; pp_parameters; PP.(surround parens) pp_result_type ]
  in
  GC.return (Identifier.pp foreign_function.identifier, pp_implicit_parameters, pp_type)


(*
   For a foreign function with given semantics:

     Definition semantics_f {kid__n : nat} (arg1 : Val (ty.bvec kid__n)) (arg2 : Val ty.int) : Val ty.int :=
       <term>.
*)
let pp_semantics_definition (foreign_function : Foreign.t) (term : string) : PP.t GC.t =
  let* pp_parameter_types = GC.map ~f:Type.pp_ty foreign_function.parameter_types
  and* pp_result_type     = Type.pp_ty foreign_function.result_type
  in
  let val_of (pp_type : PP.t) : PP.t =
    Coq.pp_application (PP.string "Val") [ PP.(surround parens) pp_type ]
  in
  let implicit_parameters =
    TypeLevelParameterPrinting.as_definition_parameters foreign_function.implicit_parameters
  and parameters =
    List.mapi pp_parameter_types ~f:(fun index pp_type -> (PP.string @@ parameter_name index, Some (val_of pp_type)))
  in
  GC.return begin
    Coq.pp_definition
      ~identifier:(semantics_name foreign_function)
      ~implicit_parameters
      ~parameters
      ~result_type:(Some (val_of pp_result_type))
      (PP.string term)
  end


(*
   The arguments of the foreign function, as values taken from the environment args:
   the last one is env.head args, the one before it env.head (env.tail args), and so on.
*)
let pp_arguments_from_environment (foreign_function : Foreign.t) : PP.t list =
  let count = List.length foreign_function.parameter_types
  in
  List.init count ~f:(fun index ->
      let tails = count - 1 - index
      in
      let rec environment (tails : int) : string =
        if tails = 0 then "args" else Printf.sprintf "(env.tail %s)" (environment (tails - 1))
      in
      PP.string @@ Printf.sprintf "(env.head %s)" (environment tails)
    )


(*
   The case of ForeignCall for the foreign function, e.g.

     | @f _ => fun args res => γ' = γ /\ μ' = μ /\ res = inr (semantics_f (env.head args))
*)
let pp_foreign_call_case (foreign_function : Foreign.t) : PP.t =
  let pattern =
    String.concat ~sep:" " @@ ("@" ^ Ast.Identifier.to_string foreign_function.identifier) :: List.map ~f:(Fn.const "_") foreign_function.implicit_parameters
  in
  let memory =
    if foreign_function.pure then [ "μ' = μ" ] else []
  in
  let result =
    match foreign_function.semantics with
    | Given _       -> begin
        let arguments = List.map ~f:PP.to_string @@ pp_arguments_from_environment foreign_function
        in
        Printf.sprintf "res = inr (%s)" (String.concat ~sep:" " (PP.to_string (semantics_name foreign_function) :: arguments))
      end
    | Unconstrained -> "exists v, res = inr v"
  in
  PP.string @@ Printf.sprintf "| %s => fun args res => %s" pattern (String.concat ~sep:" /\\ " (List.concat [ [ "γ' = γ" ]; memory; [ result ] ]))


(* The proof of ForeignProgress for the foreign function, after destruct f *)
let pp_foreign_progress_case (foreign_function : Foreign.t) : PP.t =
  match foreign_function.semantics with
  | Given _       -> PP.string "- exists γ, μ; eexists. cbn. repeat split; reflexivity."
  | Unconstrained -> PP.string "- exists γ, μ, (inr unconstrained_inhabitant). cbn. repeat split; eauto."

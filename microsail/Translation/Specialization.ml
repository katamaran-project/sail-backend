(*
   What a branch that Sail's flow typing specialises (Statement.Specialize) decides and casts in Rocq.
   This module decides; Translation.of_specialization builds the decisions, lets and casts.

   In f(n : int('n), v : bits('n)) -> bits('n), the then-branch of if n == 8 is translated with 'n
   replaced by 8 (the body has type bits(8)). In Rocq, kid__n is a parameter of f, so the branch decides
   kid__n = 8, casts v to bits(8) for the body, and casts the body's value back to bits(kid__n):

     match PeanoNat.Nat.eq_dec kid__n 8 with
     | left Heq_kid__n => stm_let "v" (ty.bvec 8) (stm_exp (sail_cast (fun kid__n => ty.bvec kid__n) Heq_kid__n (exp_var "v")))
                            (stm_let "ж_specialized" (ty.bvec 8) <body>
                               (stm_exp (sail_cast (fun kid__n => ty.bvec kid__n) (eq_sym Heq_kid__n) (exp_var "ж_specialized"))))
     | right _         => stm_fail (ty.bvec kid__n) "unreachable: Sail's typing fixes kid__n = 8 here"
     end
*)
open ExtBase

module Numeric             = Nanosail.Ast.Numeric
module Type                = Nanosail.Ast.Type
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters


(*
   One step of a cast along a decided equality kid__n = 8: sail_cast (fun kid__n => family) Heq_kid__n e.
   The family is the type as a function of kid__n, with the variables decided before it already replaced.
*)
type step = {
  variable : Identifier.t;
  family   : Type.t;
}

let equal_step (step : step) (step' : step) : bool =
  Identifier.equal step.variable step'.variable
  && Type.equal step.family step'.family

let step_to_string (step : step) : string =
  Printf.sprintf "%s => %s" (Identifier.to_string step.variable) (Type.to_string step.family)


(*
   A cast between a type and the type with the decided variables replaced by their values (substituted),
   one variable at a time; the steps are in the order they apply. A variable that the type no longer
   mentions once the earlier ones are replaced takes no step.
*)
type cast = {
  substituted : Type.t;
  steps       : step list;
}

let equal_cast (cast : cast) (cast' : cast) : bool =
  Type.equal cast.substituted cast'.substituted
  && List.equal equal_step cast.steps cast'.steps

let cast_to_string (cast : cast) : string =
  Printf.sprintf "%s by [%s]" (Type.to_string cast.substituted) (String.concat ~sep:"; " @@ List.map cast.steps ~f:step_to_string)


type t = {
  (* the equalities on parameters, decided one by one with PeanoNat.Nat.eq_dec, in order *)
  equalities      : (Identifier.t * Z.t) list;

  (* the facts over parameters, decided as one conjunction with sail_decide *)
  facts           : Numeric.Constraint.t list;

  (*
     If the result type mentions a decided variable: the cast of the body's value back to the result type.
     Its substituted type is the body's type, and its steps go from there back to the result type (eq_sym Heq_kid__n).
  *)
  result          : cast option;

  (* the variables whose type mentions a decided variable, in order, each cast to its substituted type (Heq_kid__n) *)
  rebinds         : (Identifier.t * cast) list;

  (* the message of stm_fail in the branches that Sail's typing rules out *)
  failure_message : string;
}

let equal (specialization : t) (specialization' : t) : bool =
  List.equal (fun (identifier, value) (identifier', value') -> Identifier.equal identifier identifier' && Z.equal value value')
    specialization.equalities specialization'.equalities
  && List.equal Numeric.Constraint.equal specialization.facts specialization'.facts
  && Option.equal equal_cast specialization.result specialization'.result
  && List.equal (fun (identifier, cast) (identifier', cast') -> Identifier.equal identifier identifier' && equal_cast cast cast')
    specialization.rebinds specialization'.rebinds
  && String.equal specialization.failure_message specialization'.failure_message

let to_string (specialization : t) : string =
  String.concat ~sep:"\n" [
    Printf.sprintf "equalities: %s" (String.concat ~sep:", " @@ List.map specialization.equalities ~f:(fun (identifier, value) -> Printf.sprintf "%s = %s" (Identifier.to_string identifier) (Z.to_string value)));
    Printf.sprintf "facts: %s" (String.concat ~sep:", " @@ List.map specialization.facts ~f:Numeric.Constraint.to_string);
    Printf.sprintf "result: %s" (Option.value_map specialization.result ~default:"none" ~f:cast_to_string);
    Printf.sprintf "rebinds: %s" (String.concat ~sep:", " @@ List.map specialization.rebinds ~f:(fun (identifier, cast) -> Printf.sprintf "%s : %s" (Identifier.to_string identifier) (cast_to_string cast)));
    Printf.sprintf "failure message: %s" specialization.failure_message;
  ]


(* Whether the type mentions the size variable once printed (see TypeLevelParameters.of_type): bits('n) does, int('n) does not *)
let mentions (typ : Type.t) (identifier : Identifier.t) : bool =
  List.exists (TypeLevelParameters.of_type typ) ~f:(fun (identifier', _) -> Identifier.equal identifier identifier')


(* The cast from typ to typ with the equalities substituted, kid__n before kid__m for [ kid__n = 8; kid__m = 2 ] *)
let cast_along (equalities : (Identifier.t * Z.t) list) (typ : Type.t) : cast =
  let substitute_one ((identifier, value) : Identifier.t * Z.t) (typ : Type.t) : Type.t =
    Type.simplify @@ Type.substitute_numeric_expression_identifier (Numeric.size_variable_substitution [ (identifier, value) ]) typ
  in
  let substituted, reversed_steps =
    List.fold equalities ~init:(typ, []) ~f:(fun (partially_substituted, reversed_steps) (identifier, value) ->
        let reversed_steps =
          if mentions partially_substituted identifier
          then { variable = identifier; family = partially_substituted } :: reversed_steps
          else reversed_steps
        in
        (substitute_one (identifier, value) partially_substituted, reversed_steps)
      )
  in
  { substituted; steps = List.rev reversed_steps }


(*
   What the branch decides and casts, given which size variables are parameters of the enclosing function
   (the type-level identifiers in scope). The body is already substituted (see Statement.Specialize).
*)
let of_branch
    ~(is_parameter : Identifier.t -> bool             )
    ~(equalities   : (Identifier.t * Z.t) list        )
    ~(facts        : Numeric.Constraint.t list        )
    ~(rebinds      : (Identifier.t * Type.t) list     )
    ~(result_type  : Type.t                           ) : t
  =
  let decided_equalities, decided_facts = TypeLevelParameters.decided_in_rocq ~is_parameter equalities facts
  in
  let mentions_decided (typ : Type.t) : bool =
    List.exists decided_equalities ~f:(fun (identifier, _) -> mentions typ identifier)
  in
  let result : cast option =
    if mentions_decided result_type
    then begin
      (* the body has the substituted type: the cast goes back, undoing the last variable first *)
      let forwards = cast_along decided_equalities result_type
      in
      Some { forwards with steps = List.rev forwards.steps }
    end
    else None
  in
  let rebinds : (Identifier.t * cast) list =
    List.filter_map rebinds ~f:(fun (identifier, typ) ->
        if mentions_decided typ
        then Some (identifier, cast_along decided_equalities typ)
        else None
      )
  in
  let failure_message : string =
    match decided_equalities with
    | []     -> "unreachable: Sail's typing ensures this branch's constraints"
    | _ :: _ -> begin
        Printf.sprintf "unreachable: Sail's typing fixes %s here"
          (String.concat ~sep:", " @@ List.map decided_equalities ~f:(fun (identifier, value) -> Printf.sprintf "%s = %s" (Identifier.to_string identifier) (Z.to_string value)))
      end
  in
  {
    equalities = decided_equalities;
    facts      = decided_facts;
    result;
    rebinds;
    failure_message;
  }

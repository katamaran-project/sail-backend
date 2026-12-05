open Base
open OUnit2

module Specialization = Nanosail.NanosailToMicrosail.Specialization
module Type           = Nanosail.Ast.Type
module Identifier     = Nanosail.Ast.Identifier
module Numeric        = Nanosail.Ast.Numeric
module Constraint     = Nanosail.Ast.Numeric.Constraint


(*
   Nanosail.NanosailToMicrosail.Specialization.of_branch: what a branch that Sail's flow typing specialises decides and casts in Rocq.
   Size variables are written kid__n as the translation names them; 'n and 'm are parameters of the
   enclosing function, 'k is not.
*)

let id = Identifier.mk

(* the identifier of the size variable 'n *)
let kid (name : string) : Identifier.t = id ("kid__" ^ name)

(* 'n, a size variable *)
let var (name : string) : Numeric.Expression.t = Var (kid name)

let constant (value : int) : Numeric.Expression.t = Constant (Z.of_int value)

let bits (width : Numeric.Expression.t) : Type.t = Bitvector width
let int_of (size : Numeric.Expression.t) : Type.t = Int (Some size)

let is_parameter (identifier : Identifier.t) : bool =
  List.mem [ kid "n"; kid "m" ] identifier ~equal:Identifier.equal

(* 'n == 8 *)
let fixes (name : string) (value : int) : Identifier.t * Z.t = (kid name, Z.of_int value)

(* sail_cast (fun kid__n => family) *)
let step (name : string) (family : Type.t) : Specialization.step = { variable = kid name; family }

let cast (substituted : Type.t) (steps : Specialization.step list) : Specialization.cast = { substituted; steps }

let ensures = "unreachable: Sail's typing ensures this branch's constraints"


let test_of_branch =
  let test
      (description  : string                                   )
      ?(equalities  : (Identifier.t * Z.t) list           = [] )
      ?(facts       : Constraint.t list                   = [] )
      ?(rebinds     : (string * Type.t) list              = [] )
      ?(result_type : Type.t                              = Unit)
      (expected     : Specialization.t                         ) =
    description >:: fun _ -> begin
        let rebinds = List.map rebinds ~f:(fun (name, typ) -> (id name, typ))
        in
        assert_equal
          ~printer:Specialization.to_string
          ~cmp:Specialization.equal
          expected
          (Specialization.of_branch ~is_parameter ~equalities ~facts ~rebinds ~result_type)
      end
  in
  "of_branch" >::: [
    test "'n == 8 on a parameter is decided; 'k == 4 on another size variable is not"
      ~equalities:[ fixes "n" 8; fixes "k" 4 ]
      { equalities = [ fixes "n" 8 ]; facts = []; result = None; rebinds = [];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8 here" };

    test "'n > 4 over a parameter is decided; 'k > 4 is not"
      ~facts:[ GreaterThan (var "n", constant 4); GreaterThan (var "k", constant 4) ]
      { equalities = []; facts = [ GreaterThan (var "n", constant 4) ]; result = None; rebinds = [];
        failure_message = ensures };

    test "a result of type bits('n) with 'n == 8 is cast back from bits(8)"
      ~equalities:[ fixes "n" 8 ] ~result_type:(bits (var "n"))
      { equalities = [ fixes "n" 8 ]; facts = [];
        result = Some (cast (bits (constant 8)) [ step "n" (bits (var "n")) ]);
        rebinds = [];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8 here" };

    test "a result of type int('n) is not cast: ty.int has no index"
      ~equalities:[ fixes "n" 8 ] ~result_type:(int_of (var "n"))
      { equalities = [ fixes "n" 8 ]; facts = []; result = None; rebinds = [];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8 here" };

    test "with 'n == 8 and 'm == 2, a rebind casts 'n first, and the result cast goes back 'm first"
      ~equalities:[ fixes "n" 8; fixes "m" 2 ]
      ~rebinds:[ ("v", Tuple [ bits (var "n"); bits (var "m") ]) ]
      ~result_type:(Tuple [ bits (var "n"); bits (var "m") ])
      { equalities = [ fixes "n" 8; fixes "m" 2 ]; facts = [];
        result = Some (cast (Tuple [ bits (constant 8); bits (constant 2) ]) [
            step "m" (Tuple [ bits (constant 8); bits (var "m") ]);
            step "n" (Tuple [ bits (var "n"); bits (var "m") ]);
          ]);
        rebinds = [
          (id "v", cast (Tuple [ bits (constant 8); bits (constant 2) ]) [
              step "n" (Tuple [ bits (var "n"); bits (var "m") ]);
              step "m" (Tuple [ bits (constant 8); bits (var "m") ]);
            ]);
        ];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8, kid__m = 2 here" };

    test "a type that does not mention 'm takes no step for it"
      ~equalities:[ fixes "n" 8; fixes "m" 2 ]
      ~rebinds:[ ("v", bits (var "n")) ]
      { equalities = [ fixes "n" 8; fixes "m" 2 ]; facts = []; result = None;
        rebinds = [ (id "v", cast (bits (constant 8)) [ step "n" (bits (var "n")) ]) ];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8, kid__m = 2 here" };

    test "only the variables whose type mentions a decided variable are rebound, in order"
      ~equalities:[ fixes "n" 8 ]
      ~rebinds:[ ("a", bits (var "n")); ("w", int_of (var "n")); ("x", bits (var "k")); ("b", bits (var "n")) ]
      { equalities = [ fixes "n" 8 ]; facts = []; result = None;
        rebinds = [
          (id "a", cast (bits (constant 8)) [ step "n" (bits (var "n")) ]);
          (id "b", cast (bits (constant 8)) [ step "n" (bits (var "n")) ]);
        ];
        failure_message = "unreachable: Sail's typing fixes kid__n = 8 here" };

    test "nothing is decided or cast when the equalities are on no parameter"
      ~equalities:[ fixes "k" 8 ] ~rebinds:[ ("v", bits (var "k")) ] ~result_type:(bits (var "k"))
      { equalities = []; facts = []; result = None; rebinds = []; failure_message = ensures };
  ]


let test_suite =
  "Specialization" >::: [
    test_of_branch;
  ]

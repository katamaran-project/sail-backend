open Base
open OUnit2

module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters
module Ast                 = Nanosail.Ast
module Type                = Nanosail.Ast.Type
module Identifier          = Nanosail.Ast.Identifier
module Kind                = Nanosail.Ast.Kind
module Expression          = Nanosail.Ast.Numeric.Expression
module Constraint          = Nanosail.Ast.Numeric.Constraint
module Statement           = Nanosail.Ast.Statement


(*
   Ast.TypeLevelParameters: which size variables (and type variables) a function takes as implicit arguments
   in Rocq, which of them Rocq infers at a call, and which of its constraints become a hypothesis.
   The types and functions below are built by hand, with size variables written kid__n as the translation
   names them (Var); constants such as xlen are Id.
*)

let id = Identifier.mk

(* 'n, a size variable *)
let var (name : string) : Expression.t = Var (id ("kid__" ^ name))

(* the identifier of the size variable 'n *)
let kid (name : string) : Identifier.t = id ("kid__" ^ name)

let constant (value : int) : Expression.t = Constant (Z.of_int value)

let times (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Mul, left, right)
let plus  (left : Expression.t) (right : Expression.t) : Expression.t = BinaryOperation (Add, left, right)

let bits (width : Expression.t) : Type.t = Bitvector width
let int_of (size : Expression.t) : Type.t = Int (Some size)

let equal_to (left : Expression.t) (right : Expression.t) : Constraint.t = Equal (NumericExpression left, NumericExpression right)

let identifiers_printer (identifiers : Identifier.t list) : string =
  String.concat ~sep:", " (List.map identifiers ~f:Identifier.to_string)

let parameters_printer (parameters : (Identifier.t * Kind.t) list) : string =
  String.concat ~sep:", " (List.map parameters ~f:(fun (identifier, kind) -> Identifier.to_string identifier ^ " : " ^ Kind.to_string kind))

let constraints_printer (constraints : Constraint.t list) : string =
  String.concat ~sep:"; " (List.map constraints ~f:Constraint.to_string)

let assert_identifiers (expected : Identifier.t list) (actual : Identifier.t list) : unit =
  assert_equal ~printer:identifiers_printer ~cmp:(List.equal Identifier.equal) expected actual

let assert_parameters (expected : (Identifier.t * Kind.t) list) (actual : (Identifier.t * Kind.t) list) : unit =
  let equal_parameter (identifier, kind) (identifier', kind') = Identifier.equal identifier identifier' && String.equal (Kind.to_string kind) (Kind.to_string kind')
  in
  assert_equal ~printer:parameters_printer ~cmp:(List.equal equal_parameter) expected actual

let assert_constraints (expected : Constraint.t list) (actual : Constraint.t list) : unit =
  assert_equal ~printer:constraints_printer ~cmp:(List.equal Constraint.equal) expected actual

let mk_function
    ~(parameters  : (Identifier.t * Type.t) list)
    ~(return_type : Type.t                      )
    ?(constraints : Constraint.t list = []      )
    (body         : Statement.t                 ) : Ast.Definition.Function.t
  =
  {
    function_name    = id "f";
    function_type    = { parameters; return_type };
    function_body    = body;
    polymorphic      = false;
    monomorphs       = [];
    type_constraints = constraints;
  }

(* let x : typ = <unit> in () : a body whose only type is typ *)
let body_with_type (typ : Type.t) : Statement.t =
  Let {
    binder                 = id "x";
    binding_statement_type = typ;
    binding_statement      = Expression (Value Unit);
    body_statement         = Expression (Value Unit);
  }


let of_type_tests =
  "of_type, of_types" >::: [
    "an integer type has no parameters: ty.int has no index" >:: (fun _ ->
        assert_parameters [] (TypeLevelParameters.of_type (int_of (var "n"))));

    "a bitvector's width" >:: (fun _ ->
        assert_parameters [ (kid "n", Int) ] (TypeLevelParameters.of_type (bits (times (constant 8) (var "n")))));

    "a type variable has kind Type" >:: (fun _ ->
        assert_parameters [ (id "a", Type) ] (TypeLevelParameters.of_type (TypeVariable (id "a"))));

    "the types' parameters, without duplicates, in order of appearance" >:: (fun _ ->
        assert_parameters
          [ (kid "m", Int); (kid "n", Int) ]
          (TypeLevelParameters.of_types [ bits (var "m"); Tuple [ bits (var "n"); bits (var "m") ]; int_of (var "p") ]));
  ]


let numeric_tests =
  "numeric_variables, numeric_identifiers" >::: [
    "a constant (Id) is no size variable" >:: (fun _ ->
        assert_identifiers [ kid "n" ] (TypeLevelParameters.numeric_variables (plus (var "n") (Id (id "xlen")))));

    "but it is an identifier" >:: (fun _ ->
        assert_identifiers [ kid "n"; id "xlen" ] (TypeLevelParameters.numeric_identifiers (plus (var "n") (Id (id "xlen")))));
  ]


let constraint_variables_tests =
  let assert_variables (expected : Identifier.t list option) (actual : Identifier.t list option) =
    assert_equal ~printer:(Option.value_map ~default:"None" ~f:identifiers_printer) ~cmp:(Option.equal (List.equal Identifier.equal)) expected actual
  in
  "constraint_variables" >::: [
    "a comparison of sizes" >:: (fun _ ->
        assert_variables (Some [ kid "p"; kid "n" ]) (TypeLevelParameters.constraint_variables (equal_to (var "p") (times (constant 8) (var "n")))));

    "a conjunction" >:: (fun _ ->
        assert_variables
          (Some [ kid "n"; kid "m" ])
          (TypeLevelParameters.constraint_variables (And (GreaterThan (var "n", constant 0), LessThanOrEqualTo (var "m", constant 8)))));

    "a set" >:: (fun _ ->
        assert_variables (Some [ kid "n" ]) (TypeLevelParameters.constraint_variables (Set (kid "n", [ Z.of_int 1; Z.of_int 2 ]))));

    "true has no variables, but Rocq can express it" >:: (fun _ ->
        assert_variables (Some []) (TypeLevelParameters.constraint_variables True));

    "an equality of types cannot be expressed" >:: (fun _ ->
        assert_variables None (TypeLevelParameters.constraint_variables (Equal (Type Unit, Type Unit))));

    "a conjunction with a part that cannot be expressed" >:: (fun _ ->
        assert_variables None (TypeLevelParameters.constraint_variables (And (GreaterThan (var "n", constant 0), App (id "is_mem_width", [])))));
  ]


let constraints_over_tests =
  let is_given (variables : string list) (identifier : Identifier.t) : bool =
    List.exists variables ~f:(fun variable -> Identifier.equal identifier (kid variable))
  in
  let over (variables : string list) = TypeLevelParameters.constraints_over ~is_variable:(is_given variables)
  and within (variables : string list) = TypeLevelParameters.constraints_within ~is_variable:(is_given variables)
  in
  let positive_n    : Constraint.t = GreaterThan (var "n", constant 0)
  and small_n       : Constraint.t = LessThanOrEqualTo (var "n", constant 8)
  and p_is_8_n      : Constraint.t = equal_to (var "p") (times (constant 8) (var "n"))
  and m_at_least_n  : Constraint.t = GreaterThanOrEqualTo (var "m", var "n")
  and closed        : Constraint.t = LessThanOrEqualTo (constant 2, constant 4)
  and inexpressible : Constraint.t = App (id "is_mem_width", [])
  in
  "constraints_over, constraints_within" >::: [
    "those over the given variables, in order" >:: (fun _ ->
        assert_constraints [ positive_n; small_n; p_is_8_n ] (over [ "n"; "p" ] [ positive_n; small_n; p_is_8_n; m_at_least_n; closed ]));

    "one with another variable is left out" >:: (fun _ ->
        assert_constraints [] (over [ "n" ] [ m_at_least_n ]));

    "one without variables says nothing about them" >:: (fun _ ->
        assert_constraints [] (over [ "n" ] [ closed; True ]));

    "one that Rocq cannot express is left out" >:: (fun _ ->
        assert_constraints [] (over [ "n" ] [ inexpressible ]));

    (* constraints_within, for loop helpers, keeps the constraints without variables too *)
    "within: those over the given variables and those without variables, in order" >:: (fun _ ->
        assert_constraints [ positive_n; small_n; p_is_8_n; closed ] (within [ "n"; "p" ] [ positive_n; small_n; p_is_8_n; m_at_least_n; closed ]));

    "within: one without variables is kept, even with none given" >:: (fun _ ->
        assert_constraints [ closed; True ] (within [] [ closed; True ]));

    "within: one with another variable, or that Rocq cannot express, is left out" >:: (fun _ ->
        assert_constraints [] (within [ "n" ] [ m_at_least_n; inexpressible ]));
  ]


let integer_type_variables_tests =
  "integer_type_variables" >::: [
    "the sizes of integer types, and only those" >:: (fun _ ->
        assert_identifiers
          [ kid "n"; kid "m"; kid "p" ]
          (TypeLevelParameters.integer_type_variables [ int_of (plus (var "n") (var "m")); bits (var "w"); Int None; int_of (var "p") ]));

    "through an alias" >:: (fun _ ->
        assert_identifiers [ kid "n" ] (TypeLevelParameters.integer_type_variables [ Alias (id "width", int_of (var "n")) ]));
  ]


let of_signature_tests =
  "of_signature" >::: [
    (*
       val store : forall 'n 'p, 0 < 'n <= 8 & 'p == 8 * 'n. (int('n), bits('p)) -> unit
       'p is in a type, so Rocq infers it; 'n is related to it by a constraint, so it is a parameter too
    *)
    "store: a size variable that a constraint relates to the types" >:: (fun _ ->
        let constraints : Constraint.t list = [ GreaterThan (var "n", constant 0); LessThanOrEqualTo (var "n", constant 8); equal_to (var "p") (times (constant 8) (var "n")) ]
        in
        let signature = TypeLevelParameters.of_signature ~value_parameters:[] ~types:[ int_of (var "n"); bits (var "p"); Unit ] ~constraints
        in
        assert_parameters [ (kid "p", Int); (kid "n", Int) ] signature.parameters;
        assert_identifiers [ kid "p" ] signature.inferable;
        assert_constraints constraints signature.hypotheses);

    "the closure is transitive" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_signature ~value_parameters:[] ~types:[ bits (var "a") ] ~constraints:[ equal_to (var "a") (var "b"); equal_to (var "b") (var "c") ]
        in
        assert_parameters [ (kid "a", Int); (kid "b", Int); (kid "c", Int) ] signature.parameters);

    "a constraint over other size variables is no hypothesis" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_signature ~value_parameters:[] ~types:[ bits (var "n") ] ~constraints:[ GreaterThanOrEqualTo (var "m", var "k") ]
        in
        assert_parameters [ (kid "n", Int) ] signature.parameters;
        assert_constraints [] signature.hypotheses);

    "value parameters: after the types' variables, sorted, without those the types mention" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_signature ~value_parameters:[ kid "q"; kid "n"; kid "m" ] ~types:[ bits (var "n") ] ~constraints:[]
        in
        assert_parameters [ (kid "n", Int); (kid "m", Int); (kid "q", Int) ] signature.parameters;
        assert_identifiers [ kid "n" ] signature.inferable);
  ]


let of_function_tests =
  "of_function" >::: [
    (* read_is_val(width : int('n)) with a body of type bits(8 * 'n): callers pass 'n by name *)
    "an int('n) parameter that a type in the body mentions" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_function @@
            mk_function ~parameters:[ (id "width", int_of (var "n")) ] ~return_type:Bool (body_with_type (bits (times (constant 8) (var "n"))))
        in
        assert_parameters [ (kid "n", Int) ] signature.parameters;
        assert_identifiers [] signature.inferable);

    "an int('n) parameter that no type mentions is no parameter" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_function @@
            mk_function ~parameters:[ (id "width", int_of (var "n")) ] ~return_type:Bool (body_with_type Bool)
        in
        assert_parameters [] signature.parameters);

    "the parameter and result types, and the constraints" >:: (fun _ ->
        let signature =
          TypeLevelParameters.of_function @@
            mk_function
              ~parameters:[ (id "v", bits (var "n")) ]
              ~return_type:(bits (var "m"))
              ~constraints:[ GreaterThanOrEqualTo (var "m", var "n") ]
              (body_with_type Unit)
        in
        assert_parameters [ (kid "n", Int); (kid "m", Int) ] signature.parameters;
        assert_identifiers [ kid "n"; kid "m" ] signature.inferable;
        assert_constraints [ GreaterThanOrEqualTo (var "m", var "n") ] signature.hypotheses);
  ]


let test_suite =
  "type-level parameters" >::: [
    of_type_tests;
    numeric_tests;
    constraint_variables_tests;
    constraints_over_tests;
    integer_type_variables_tests;
    of_signature_tests;
    of_function_tests;
  ]

open Base
open OUnit2

module NamedSizeArguments  = Nanosail.NanosailToMicrosail.NamedSizeArguments
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters
module Ast                 = Nanosail.Ast
module Type                = Nanosail.Ast.Type
module Identifier          = Nanosail.Ast.Identifier
module Expression          = Nanosail.Ast.Expression
module Numeric             = Nanosail.Ast.Numeric
module Constraint          = Nanosail.Ast.Numeric.Constraint


(*
   Nanosail.NanosailToMicrosail.NamedSizeArguments.of_call: which size variables a call passes by name, and at which sizes.
   The callees are built by hand, with size variables written kid__n as the translation names them;
   their bodies have type unit, so that only their parameter and result types and constraints matter.
*)

let id = Identifier.mk

(* the identifier of the size variable 'n *)
let kid (name : string) : Identifier.t = id ("kid__" ^ name)

(* 'n, a size variable *)
let var (name : string) : Numeric.Expression.t = Var (kid name)

let constant (value : int) : Numeric.Expression.t = Constant (Z.of_int value)

let times (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Numeric.Expression.t = BinaryOperation (Mul, left, right)

let bits (width : Numeric.Expression.t) : Type.t = Bitvector width
let int_of (size : Numeric.Expression.t) : Type.t = Int (Some size)

let equal_to (left : Numeric.Expression.t) (right : Numeric.Expression.t) : Constraint.t = Equal (NumericExpression left, NumericExpression right)

(* 4, an integer literal argument *)
let literal (value : int) : Expression.t = Value (Int (Z.of_int value))

(* a variable argument of the given type *)
let variable (name : string) (typ : Type.t) : Expression.t = Variable (id name, typ)

(* an argument whose type Expression.infer_type does not know *)
let uninferred : Expression.t = List []

let mk_function
    ~(parameters  : (string * Type.t) list )
    ~(return_type : Type.t                 )
    ?(constraints : Constraint.t list = [] )
    (name         : string                 ) : Ast.Definition.Function.t
  =
  {
    function_name    = id name;
    function_type    = { parameters = List.map parameters ~f:(fun (name, typ) -> (id name, typ)); return_type };
    function_body    = Expression (Value Unit);
    polymorphic      = false;
    monomorphs       = [];
    type_constraints = constraints;
  }

let bound (names : string list) : Identifier.Set.t option =
  Some (Identifier.Set.of_list (List.map names ~f:kid))

(* (kid__n := size) *)
let named ?(divided_by : int option) (name : string) (size : Numeric.Expression.t) : NamedSizeArguments.t =
  { parameter = kid name; size; divided_by = Option.map divided_by ~f:Z.of_int }

let printer (named_size_arguments : NamedSizeArguments.t list) : string =
  String.concat ~sep:" " (List.map named_size_arguments ~f:NamedSizeArguments.to_string)


(* val store_bytes : forall 'n 'p, 'p == 8 * 'n. (int('n), bits('p)) -> unit *)
let store_bytes =
  mk_function "store_bytes"
    ~parameters:[ ("width", int_of (var "n")); ("value", bits (var "p")) ]
    ~return_type:Unit
    ~constraints:[ equal_to (var "p") (times (constant 8) (var "n")) ]

(* val read : forall 'n 'p, 'p == 8 * 'n. int('n) -> bits('p) *)
let read =
  mk_function "read"
    ~parameters:[ ("width", int_of (var "n")) ]
    ~return_type:(bits (var "p"))
    ~constraints:[ equal_to (var "p") (times (constant 8) (var "n")) ]

(* val write : forall 'n 'p, 'p == 8 * 'n. bits('p) -> unit: 'n only through the constraint *)
let write =
  mk_function "write"
    ~parameters:[ ("value", bits (var "p")) ]
    ~return_type:Unit
    ~constraints:[ equal_to (var "p") (times (constant 8) (var "n")) ]

(* val check : forall 'n 'q, 'q >= 'n. (int('n), bits('q)) -> unit: no equation for 'n *)
let check =
  mk_function "check"
    ~parameters:[ ("width", int_of (var "n")); ("value", bits (var "q")) ]
    ~return_type:Unit
    ~constraints:[ GreaterThanOrEqualTo (var "q", var "n") ]


let test_of_call =
  let test
      (description         : string                         )
      (function_definition : Ast.Definition.Function.t       )
      (arguments           : Expression.t list               )
      ~(bound              : Identifier.Set.t option         )
      (expected            : NamedSizeArguments.t list       ) =
    description >:: fun _ -> begin
        let signature = TypeLevelParameters.of_function function_definition
        in
        assert_equal
          ~printer
          ~cmp:(List.equal NamedSizeArguments.equal)
          expected
          (NamedSizeArguments.of_call function_definition signature arguments ~bound)
      end
  in
  "of_call" >::: [
    test "store_bytes(4, v): 'n from the integer literal, 'p inferred"
      store_bytes [ literal 4; variable "v" (bits (constant 32)) ] ~bound:(bound [])
      [ named "n" (constant 4) ];

    test "store_bytes(w, v) with w : int('m): 'n from the argument's type"
      store_bytes [ variable "w" (int_of (var "m")); variable "v" (bits (constant 32)) ] ~bound:(bound [ "m" ])
      [ named "n" (var "m") ];

    test "read(2): 'p computed from 'p == 8 * 'n at a constant size"
      read [ literal 2 ] ~bound:(bound [])
      [ named "p" (constant 16); named "n" (constant 2) ];

    test "read(w) with w : int('m): 'p only in the result type, not at a constant size"
      read [ variable "w" (int_of (var "m")) ] ~bound:(bound [ "m" ])
      [ named "n" (var "m") ];

    test "write(v) with v : bits('m): 'n derived from 'p == 8 * 'n, as 'm / 8"
      write [ variable "v" (bits (var "m")) ] ~bound:(bound [ "m" ])
      [ named "n" (var "m") ~divided_by:8 ];

    test "write(v) with v : bits(8 * 'm): 'n derived as 'm, without division"
      write [ variable "v" (bits (times (constant 8) (var "m"))) ] ~bound:(bound [ "m" ])
      [ named "n" (var "m") ];

    test "write(v) with v : bits(32): 'n derived as 32 / 8"
      write [ variable "v" (bits (constant 32)) ] ~bound:(bound [])
      [ named "n" (constant 32) ~divided_by:8 ];

    test "write(v) with v : bits('m) and 'm not in scope: left to Rocq"
      write [ variable "v" (bits (var "m")) ] ~bound:(bound [])
      [];

    test "write(v) with no size variables in scope at all: left to Rocq"
      write [ variable "v" (bits (var "m")) ] ~bound:None
      [];

    test "check(x, v) with an argument whose type is not inferred: no size for 'n"
      check [ uninferred; variable "v" (bits (constant 32)) ] ~bound:(bound [])
      [];

    (* val load : forall 'n 'p, 'p == 8 * 'n. F('n) -> bits('p), with F a width family *)
    test "load(r) with r : F(4): 'n shown by the family's index, 'p computed from it"
      (mk_function "load"
         ~parameters:[ ("r", Application (Variant (id "F"), [ NumericExpression (var "n") ])) ]
         ~return_type:(bits (var "p"))
         ~constraints:[ equal_to (var "p") (times (constant 8) (var "n")) ])
      [ variable "r" (Application (Variant (id "F"), [ NumericExpression (constant 4) ])) ] ~bound:(bound [])
      [ named "p" (constant 32) ];

    test "a call with too few arguments shows no sizes"
      store_bytes [ literal 4 ] ~bound:(bound [])
      [];
  ]


let test_suite =
  "NamedSizeArguments" >::: [
    test_of_call;
  ]

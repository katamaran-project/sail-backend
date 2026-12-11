open Base
open OUnit2

module Exp         = Microsail.Ast.Exp
module Stm         = Microsail.Ast.Stm
module Translation = Nanosail.NanosailToMicrosail
module Ast         = Nanosail.Ast
module Expression  = Nanosail.Ast.Expression
module Identifier  = Nanosail.Ast.Identifier
module ValueNames  = Nanosail.NanosailToMicrosail.ValueNames
module Statement   = Nanosail.Ast.Statement


(*
   Nanosail.NanosailToMicrosail: what nanosail expressions and statements become in microsail. In these tests,
   the program has

     type width : Int = 32      and   let width = 64     so the value width is named width_value in Rocq
     type size and type size                              two types named size: the value size cannot be named
     union U('n) = { ... }                                a width family, with the parameter kid__n
     union V = { ... }                                    a union without parameters
     union W twice                                        a union defined twice
     struct R('n) = { ... }                               a record family, with the parameter kid__n
     val internal_error : forall 'a. string -> 'a         a result type that nothing determines
     val read : forall 'n. int('n) -> bits(8 * 'n)        a call passes 'n by name: read (kid__n := 4)
     read_w(...)                                          a call that passes 'n by name as kid__w: (read_w (kid__n := kid__w))
     val gcd_int = pure {_: "gcd_int"} : (int, int) -> int
                                                          an extern: a foreign function
     val access  = pure {_: "vector_access"} : (bitvector(4), int) -> bitvector(1)
                                                          an extern: a slice if the index is known
     let limit = 16                                       a top-level integer
*)

let id = Identifier.mk

let int (value : int) : Expression.t = Value (Int (Z.of_int value))

let x : Expression.t = Variable (id "x", Int None)
let y : Expression.t = Variable (id "y", Int None)
let b : Expression.t = Variable (id "b", Bit)
let c : Expression.t = Variable (id "c", Bit)

let bit (value : bool) : Expression.t = Value (Bit value)

let context : Translation.context = {
  value_names      = Identifier.Map.of_alist_exn [ (id "width", ValueNames.Renamed (id "width_value")); (id "size", ValueNames.Ambiguous) ];
  union_parameters = (fun identifier ->
      match Identifier.to_string identifier with
      | "U" -> Ok [ id "kid__n" ]
      | "W" -> Error "expected exactly one matching definition"
      | _   -> Ok []
    );
  record_parameters = (fun identifier ->
      match Identifier.to_string identifier with
      | "R" -> Ok [ id "kid__n" ]
      | _   -> Ok []
    );
  result_type_is_ambiguous = (fun identifier -> Ok (String.equal (Identifier.to_string identifier) "internal_error"));
  top_level_integers = Identifier.Map.of_alist_exn [ (id "limit", Z.of_int 16) ];
  externs = begin
    let extern (name : string) (binding : string) (parameter_types : Ast.Type.t list) (result_type : Ast.Type.t) : Nanosail.Ast.Extern.t =
      { identifier = id name; sail_name = name; pure = true; bindings = [ ("_", binding) ]; parameter_types; result_type }
    in
    let in_order = [
      extern "gcd_int" "gcd_int" [ Int None; Int None ] (Int None);
      extern "access" "vector_access" [ Bitvector (Constant (Z.of_int 4)); Int None ] (Bitvector (Constant Z.one));
    ]
    in
    { in_order; by_name = Identifier.Map.of_alist_exn @@ List.map in_order ~f:(fun (extern : Nanosail.Ast.Extern.t) -> (extern.identifier, extern)) }
  end;
  named_size_arguments = (fun ~bound:_ identifier arguments ->
      (* read(4) passes 4 *)
      match Identifier.to_string identifier, arguments with
      | "read", [ Value (Int size) ] -> Ok [ { parameter = id "kid__n"; size = Constant size; divided_by = None } ]
      | "read_w", _                  -> Ok [ { parameter = id "kid__n"; size = Var (id "kid__w"); divided_by = None } ]
      | _                            -> Ok []
    );
  bound_type_level_identifiers = None;
  inline_abbreviations = None;
  signatures = Translation.Signatures.of_functions [];
  numeric_abbreviations = Ast.Identifier.Map.empty;
}

let test (description : string) (expression : Expression.t) (expected : Exp.t) =
  description >:: fun _ -> begin
      assert_equal ~printer:Exp.to_string ~cmp:Exp.equal expected (Translation.of_expression ~context expression)
    end


let test_values =
  "values" >::: [
    test "4 is an integer literal" (int 4) (Int (Z.of_int 4));

    test "true is a boolean literal" (Value (Bool true)) (Bool true);

    test "a bit is a bit, a bitvector(1)" (bit true) (Bit true);

    test "an enum value has its type: exp_val (ty.enum E) A"
      (Value (Enum { type_identifier = id "E"; constructor_identifier = id "A" }))
      (Value { typ = Enum (id "E"); value = Enum { constructor = id "A" } });

    test "a bitvector value cannot be translated: a hole" (Value (Bitvector [ true ])) (Hole { message = None });
  ]


let test_variables =
  "variables" >::: [
    test "a local variable" x (Variable (id "x"));

    test "a top-level value keeps its name if no type has it"
      (TopLevelValue (id "limit", Int None)) (TopLevelValue { typ = Int; rocq_name = id "limit" });

    test "a top-level value named like a type is renamed: width_value"
      (TopLevelValue (id "width", Int None)) (TopLevelValue { typ = Int; rocq_name = id "width_value" });

    test "a top-level value named like two types cannot be named: the translation fails"
      (TopLevelValue (id "size", Int None)) (Failure "expected exactly one matching definition");
  ]


let test_operations =
  "operations" >::: [
    test "x + 1" (BinaryOperation (Plus, x, int 1)) (BinaryOperation { operator = Plus; left = Variable (id "x"); right = Int Z.one });

    test "x <=s y, a signed bitvector comparison"
      (BinaryOperation (BitvectorComparison (Signed, LessThanOrEqualTo), x, y))
      (BinaryOperation { operator = BitvectorComparison (Signed, LessThanOrEqualTo); left = Variable (id "x"); right = Variable (id "y") });

    test "-x is a negation" (UnaryOperation (Neg, x)) (Negation (Variable (id "x")));

    test "not x" (UnaryOperation (Not, x)) (Not (Variable (id "x")));
  ]


let test_constructors =
  let variant (type_name : string) (fields : Expression.t list) : Expression.t =
    Variant { type_identifier = id type_name; constructor_identifier = id "C"; fields }
  and union (type_name : string) (parameters : string list) (field : Exp.t) : Exp.t =
    Union { tag = { type_identifier = id type_name; parameters = List.map parameters ~f:id }; constructor_identifier = id "C"; field }
  in
  "constructors" >::: [
    test "C() of V has the field tt" (variant "V" []) (union "V" [] Unit);

    test "C(x) of V has the field x" (variant "V" [ x ]) (union "V" [] (Variable (id "x")));

    test "C(x, y) of V has the pair of x and y as its field"
      (variant "V" [ x; y ]) (union "V" [] (BinaryOperation { operator = Pair; left = Variable (id "x"); right = Variable (id "y") }));

    test "C(x, y, 1) of V has the tuple as its field"
      (variant "V" [ x; y; int 1 ]) (union "V" [] (Tuple [ Variable (id "x"); Variable (id "y"); Int Z.one ]));

    test "C(x) of the family U has U's parameter in its tag" (variant "U" [ x ]) (union "U" [ "kid__n" ] (Variable (id "x")));

    test "C(x) of W, defined twice: the translation fails" (variant "W" [ x ]) (Failure "expected exactly one matching definition");

    test "a record of a family has its indices simplified: (Rs 8), not (Rs (2 * 4))"
      (Record { type_identifier = id "S"; indices = [ BinaryOperation (Mul, Constant (Z.of_int 2), Constant (Z.of_int 4)) ]; fields = [ id "a" ] })
      (Record { type_identifier = id "S"; indices = [ Size (Constant (Z.of_int 8)) ]; fields = [ id "a" ] });

    test "inl(x) of int + bool has the type of the other side, bool"
      (Injection { side = Left; left_type = Int None; right_type = Bool; value = x })
      (Injection { side = Left; other_type = Bool; value = Variable (id "x") });

    test "inr(x) of bool + int has the type of the other side, bool"
      (Injection { side = Right; left_type = Bool; right_type = Int None; value = x })
      (Injection { side = Right; other_type = Bool; value = Variable (id "x") });
  ]


let test_bitvectors =
  let append (low_width : int) (high_width : int) (low : Exp.t) (high : Exp.t) : Exp.t =
    BinaryOperation { operator = BitvectorAppend { low_width = Constant (Z.of_int low_width); high_width = Constant (Z.of_int high_width) }; left = low; right = high }
  in
  "bitvectors" >::: [
    test "[0b1, 0b0] is the literal 0b10" (Bitvector [ bit true; bit false ]) (BitvectorLiteral { size = 2; value = Z.of_int 2 });

    test "[b, 0b1, 0b0, c] is (b @ 0b10) @ c, appended from c, the least significant"
      (Bitvector [ b; bit true; bit false; c ])
      (append 3 1 (append 1 2 (Variable (id "c")) (BitvectorLiteral { size = 2; value = Z.of_int 2 })) (Variable (id "b")));
  ]


(* Types *)

let test_types =
  let module Ty = Microsail.Ast.Ty
  in
  let kid_n = id "kid__n"
  in
  let constant (value : int) : Ast.Numeric.Expression.t = Constant (Z.of_int value)
  and size_constant (value : int) : Microsail.Ast.Numeric.Expression.t = Constant (Z.of_int value)
  in
  let test ?(context : Translation.context = context) (description : string) (typ : Ast.Type.t) (expected : Ty.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Ty.to_string ~cmp:Ty.equal expected (Translation.of_type ~context typ)
      end
  in
  (* type xlen : Int = 32, inlined *)
  let inlining : Translation.context =
    { context with inline_abbreviations = Some (Identifier.Map.of_alist_exn [ (id "xlen", [ (Ast.TypeQuantifier.TypeQuantifier [], constant 32) ]) ]) }
  (* inside a function that binds no size variable *)
  and binding_nothing : Translation.context =
    { context with bound_type_level_identifiers = Some Identifier.Set.empty }
  in
  "types" >::: [
    test "range(0, 7) is ty.int" (Range (constant 0, constant 7)) Int;
    test "nat is ty.int" Nat Int;
    test "bit is ty.bvec 1" Bit Bit;

    test "bits(8 * 'n / 8) is ty.bvec n: the width is simplified"
      (Bitvector (BinaryOperation (Div, BinaryOperation (Mul, constant 8, Var kid_n), constant 8)))
      (Bitvector (Size (Var kid_n)));

    test "(int, bool) is a pair, ty.prod" (Tuple [ Int None; Bool ]) (Prod (Int, Bool));
    test "(int, bool, unit) is a ty.tuple" (Tuple [ Int None; Bool; Unit ]) (Tuple [ Int; Bool; Unit ]);
    test "a tuple of one element: the translation fails" (Tuple [ Bool ]) (Failure "should not occur");

    test "U(8) of the width family U is ty.union (U 8)"
      (Application (Variant (id "U"), [ NumericExpression (constant 8) ]))
      (Union { identifier = id "U"; index = Some (Size (size_constant 8)) });

    test "a vector is a hole" (Vector (Bool, constant 4)) Hole;

    test ~context:inlining "bits(xlen) with xlen inlined is ty.bvec 32" (Bitvector (Id (id "xlen"))) (Bitvector (Size (size_constant 32)));

    test ~context:binding_nothing "bits('n) where the function does not bind 'n has a hole for its width"
      (Bitvector (Var kid_n))
      (Bitvector (Hole { message = "the width depends on kid__n, which the function's signature does not bind (a value-dependent or existential size)" }));

    (*
       In a loop, data[(8 * ('o + 1) * 's) - 1 .. 8 * 'o * 's] with 'o the loop counter's existential: the width
       mentions 'o, which the function does not bind, but is 8 * 's once the products of 'o and 's cancel
    *)
    begin
      let kid_o = id "kid__o" and kid_s = id "kid__s"
      in
      let binding_s : Translation.context =
        { context with bound_type_level_identifiers = Some (Identifier.Set.singleton kid_s) }
      and ( + ) left right : Ast.Numeric.Expression.t = BinaryOperation (Add, left, right)
      and ( - ) left right : Ast.Numeric.Expression.t = BinaryOperation (Sub, left, right)
      and ( * ) left right : Ast.Numeric.Expression.t = BinaryOperation (Mul, left, right)
      in
      let o : Ast.Numeric.Expression.t = Var kid_o and s : Ast.Numeric.Expression.t = Var kid_s
      in
      "a width that mentions an unbound variable" >::: [
        test ~context:binding_s "is normalised when that removes the variable: bits(((8 * ('o + 1) * 's) - 1) - 8 * 'o * 's + 1) is ty.bvec (8 * s)"
          (Bitvector ((((constant 8 * (o + constant 1)) * s - constant 1) - (constant 8 * o) * s) + constant 1))
          (Bitvector (Size (BinaryOperation (Mul, size_constant 8, Var kid_s))));

        test ~context:binding_s "has a hole when the variable stays: bits('o * 's)"
          (Bitvector (o * s))
          (Bitvector (Hole { message = "the width depends on kid__o, which the function's signature does not bind (a value-dependent or existential size)" }));

        test ~context:binding_s "a width without unbound variables is not normalised: bits('s + 's) stays s + s"
          (Bitvector (s + s))
          (Bitvector (Size (BinaryOperation (Add, Var kid_s, Var kid_s))));
      ]
    end;
  ]


(*
   The sizes in a function body that are not inside a type are decided in the same way (see
   Translation.decide_size): an operator's width, a record family's index, a named size argument.
*)
let test_sizes =
  let unbound_w = "the width depends on kid__w, which the function's signature does not bind (a value-dependent or existential size)"
  in
  (* inside a function that binds no size variable *)
  let binding_nothing : Translation.context =
    { context with bound_type_level_identifiers = Some Identifier.Set.empty }
  (* type xlen : Int = 32, inlined *)
  and inlining : Translation.context =
    { context with inline_abbreviations = Some (Identifier.Map.of_alist_exn [ (id "xlen", [ (Ast.TypeQuantifier.TypeQuantifier [], Ast.Numeric.Expression.Constant (Z.of_int 32)) ]) ]) }
  in
  let test_statement ~(context : Translation.context) (description : string) (statement : Statement.t) (expected : Stm.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Stm.to_string ~cmp:Stm.equal expected (Translation.of_statement ~context ~scope:Identifier.Map.empty statement)
      end
  and test_expression ~(context : Translation.context) (description : string) (expression : Expression.t) (expected : Exp.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Exp.to_string ~cmp:Exp.equal expected (Translation.of_expression ~context expression)
      end
  in
  let v : Expression.t = Variable (id "v", Bitvector (Var (id "kid__w")))
  and u : Expression.t = Variable (id "u", Bitvector (Constant (Z.of_int 2)))
  in
  "sizes outside types" >::: [
    test_statement ~context:binding_nothing "bitvector_concat(v, u) with v : bits('w) and 'w unbound: bop.bvapp's high width is a hole"
      (Call (id "bitvector_concat", [ v; u ]))
      (Expression (BinaryOperation {
           operator = BitvectorAppend { low_width = Constant (Z.of_int 2); high_width = Size (Hole { message = unbound_w }) };
           left     = Variable (id "u");
           right    = Variable (id "v");
         }));

    test_expression ~context:inlining "a record of a family at the index xlen: (Rs 32), with xlen inlined"
      (Record { type_identifier = id "S"; indices = [ Id (id "xlen") ]; fields = [ id "a" ] })
      (Record { type_identifier = id "S"; indices = [ Size (Constant (Z.of_int 32)) ]; fields = [ id "a" ] });

    test_statement ~context:binding_nothing "read_w() passes kid__w by name, which the function does not bind: a hole"
      (Call (id "read_w", []))
      (Call { callee = { name = id "read_w"; named_size_arguments = [ { parameter = id "kid__n"; size = Hole { message = unbound_w }; divided_by = None } ] }; arguments = [] });
  ]


(* Statements *)

let test_statement (description : string) (statement : Statement.t) (expected : Stm.t) =
  description >:: fun _ -> begin
      assert_equal ~printer:Stm.to_string ~cmp:Stm.equal expected (Translation.of_statement ~context ~scope:Identifier.Map.empty statement)
    end

let call (name : string) (arguments : Expression.t list) : Statement.t = Call (id name, arguments)

let let_in ?(typ : Ast.Type.t = Int None) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
  Let { binder = id binder; binding_statement_type = typ; binding_statement; body_statement }

(* A call to a function of the program, without named size arguments *)
let stm_call (name : string) (arguments : Exp.t list) : Stm.t =
  Call { callee = { name = id name; named_size_arguments = [] }; arguments }

let enum_match (matched : string) (cases : (string * Statement.t) list) : Statement.t =
  Match (MatchEnum { matched = id matched; matched_type = id "E"; cases = Identifier.Map.of_alist_exn @@ List.map cases ~f:(fun (constructor, clause) -> (id constructor, clause)) })

let n : Expression.t = Variable (id "n", Int None)

(* sail_ones(n): n ones if n is known, a call to the Sail function sail_ones otherwise *)
let ones : Statement.t = call "sail_ones" [ n ]
let ones_known (width : int) : Stm.t = Expression (Ones (Z.of_int width))
let ones_unknown : Stm.t = stm_call "sail_ones" [ Variable (id "n") ]


(* Whether n is known where sail_ones(n) is: the scope at each call *)
let test_scopes =
  "compile-time integers at calls" >::: [
    test_statement "let n = 8 in sail_ones(n): n is known, 8 ones"
      (let_in "n" (Expression (int 8)) ones)
      (Let { binder = id "n"; typ = Int; bound = Expression (Int (Z.of_int 8)); body = ones_known 8 });

    test_statement "let n = limit + 1 in sail_ones(n): n is 17, from the top-level limit"
      (let_in "n" (Expression (BinaryOperation (Plus, TopLevelValue (id "limit", Int None), int 1))) ones)
      (Let {
          binder = id "n";
          typ    = Int;
          bound  = Expression (BinaryOperation { operator = Plus; left = TopLevelValue { typ = Int; rocq_name = id "limit" }; right = Int Z.one });
          body   = ones_known 17;
        });

    test_statement "let n = 8 in { n = 9; sail_ones(n) }: n is unknown, since it is assigned"
      (let_in "n" (Expression (int 8)) (Seq (AssignVariable { variable_identifier = id "n"; assigned_value = Expression (int 9) }, ones)))
      (Let {
          binder = id "n";
          typ    = Int;
          bound  = Expression (Int (Z.of_int 8));
          body   = Sequence {
              left           = Assign { variable_identifier = id "n"; assigned_value = Expression (Int (Z.of_int 9)) };
              right          = ones_unknown;
              discarded_type = None;
            };
        });

    test_statement "let n = 8 in match p { (n, m) => sail_ones(n) }: the pattern variable n is unknown"
      (let_in "n" (Expression (int 8))
         (Match (MatchProduct { matched = id "p"; type_fst = Int None; type_snd = Int None; id_fst = id "n"; id_snd = id "m"; body = ones })))
      (Let {
          binder = id "n";
          typ    = Int;
          bound  = Expression (Int (Z.of_int 8));
          body   = MatchProduct { matched = Expression (Variable (id "p")); first = id "n"; second = id "m"; body = ones_unknown };
        });

    test_statement "let n = 8 in let n = sail_ones(n) in ...: the bound statement sees the outer n"
      (let_in "n" (Expression (int 8)) (let_in "n" ones (Expression (int 0))))
      (Let {
          binder = id "n";
          typ    = Int;
          bound  = Expression (Int (Z.of_int 8));
          body   = Let { binder = id "n"; typ = Int; bound = ones_known 8; body = Expression (Int Z.zero) };
        });
  ]


let test_calls =
  let v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
  in
  "calls" >::: [
    test_statement "f(x) is a call" (call "f" [ x ]) (stm_call "f" [ Variable (id "x") ]);

    test_statement "read(4) passes its size by name: read (kid__n := 4)"
      (call "read" [ int 4 ])
      (Call { callee = { name = id "read"; named_size_arguments = [ { parameter = id "kid__n"; size = Size (Constant (Z.of_int 4)); divided_by = None } ] }; arguments = [ Int (Z.of_int 4) ] });

    test_statement "gcd_int(x, y) is a foreign call: an extern bound to no operation"
      (call "gcd_int" [ x; y ])
      (ForeignCall { foreign_function = id "gcd_int"; arguments = [ Variable (id "x"); Variable (id "y") ] });

    test_statement "access(v, 2) is a slice: an extern bound to an operation, with a known index"
      (call "access" [ v; int 2 ])
      (Expression (UnaryOperation { operator = VectorSubrange { low = Z.of_int 2; length = Z.one }; operand = Variable (id "v") }));

    test_statement "access(v, n) is a foreign call: the index is not known"
      (call "access" [ v; n ])
      (ForeignCall { foreign_function = id "access"; arguments = [ Variable (id "v"); Variable (id "n") ] });

    test_statement "sail_zeros() has the wrong number of arguments: the translation fails"
      (call "sail_zeros" [])
      (Failure "expected sail_zeros to receive exactly one argument; instead got 0");
  ]


(* Sail's builtins: muSail operators, or an assertion *)
let test_builtins =
  let v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
  and w : Expression.t = Variable (id "w", Bitvector (Constant (Z.of_int 2)))
  and p : Expression.t = Variable (id "p", Bool)
  in
  let expression (expression : Exp.t) : Stm.t = Expression expression
  and unary (operator : Exp.unary_operator) (operand : Exp.t) : Stm.t = Expression (UnaryOperation { operator; operand })
  and binary (operator : Exp.binary_operator) (left : Exp.t) (right : Exp.t) : Stm.t = Expression (BinaryOperation { operator; left; right })
  in
  "builtins" >::: [
    test_statement "not_bool(p) is uop.not" (call "not_bool" [ p ]) (unary Not (Variable (id "p")));

    test_statement "add_bits(v, v) is bop.bvadd" (call "add_bits" [ v; v ]) (binary BitvectorAddition (Variable (id "v")) (Variable (id "v")));

    test_statement "not_bool(p, p) has the wrong number of arguments: a call that says it expected one"
      (call "not_bool" [ p; p ])
      (CallWithWrongArgumentCount { callee = { name = id "not_bool"; named_size_arguments = [] }; arguments = [ Variable (id "p"); Variable (id "p") ]; expected = 1 });

    test_statement "bitvector_concat(v, w) is bop.bvapp applied to w, the least significant bits, and v"
      (call "bitvector_concat" [ v; w ])
      (binary (BitvectorAppend { low_width = Constant (Z.of_int 2); high_width = Constant (Z.of_int 4) }) (Variable (id "w")) (Variable (id "v")));

    test_statement "sail_zero_extend(v, 8) is uop.zext to 8"
      (call "sail_zero_extend" [ v; int 8 ])
      (unary (Extend { signed = false; width = Constant (Z.of_int 8) }) (Variable (id "v")));

    test_statement "add_bits_int(v, 3) adds 3 as a bitvector of v's width"
      (call "add_bits_int" [ v; int 3 ])
      (binary BitvectorAddition (Variable (id "v")) (BitvectorLiteral { size = 4; value = Z.of_int 3 }));

    test_statement "add_bits_int(v, x) converts x to a bitvector with uop.get_slice_int"
      (call "add_bits_int" [ v; x ])
      (binary BitvectorAddition (Variable (id "v")) (UnaryOperation { operator = GetSliceInt None; operand = Variable (id "x") }));

    test_statement "eq_unit(u, u) is true" (call "eq_unit" [ Value Unit; Value Unit ]) (expression (Bool true));

    test_statement "sail_zeros(4) is four zeros" (call "sail_zeros" [ int 4 ]) (expression (Zeros (Z.of_int 4)));

    test_statement "sail_assert(p, \"message\") is an assertion"
      (call "sail_assert" [ p; Value (String "message") ])
      (Assert { condition = Variable (id "p"); message = "message" });
  ]


(*
   A branch that Sail's flow typing specialises on 'n == 8, with v : bits('n) rebound and a result of type
   bits('n): the translation decides it (see Nanosail.NanosailToMicrosail.Specialization) with the size variables that the function
   binds, from the context, and builds the decisions, lets and casts.
*)
let test_specialize =
  let module Ty = Microsail.Ast.Ty
  in
  let kid_n = id "kid__n"
  in
  let bits_n : Ast.Type.t = Bitvector (Var kid_n)
  in
  let branch ?(facts : Ast.Numeric.Constraint.t list = []) ?(rebinds : (Identifier.t * Ast.Type.t) list = [ (id "v", bits_n) ]) () : Statement.t =
    Specialize { equalities = [ (kid_n, Z.of_int 8) ]; facts; rebinds; result_type = bits_n; body = call "f" [] }
  in
  let test (description : string) ~(bound : Identifier.t list option) (branch : Statement.t) (expected : Stm.t) =
    description >:: fun _ -> begin
        let context = { context with bound_type_level_identifiers = Option.map bound ~f:Identifier.Set.of_list }
        in
        assert_equal ~printer:Stm.to_string ~cmp:Stm.equal expected (Translation.of_statement ~context ~scope:Identifier.Map.empty branch)
      end
  in
  let ty_bits_n : Ty.t = Bitvector (Size (Var kid_n))
  and ty_bits_8 : Ty.t = Bitvector (Size (Constant (Z.of_int 8)))
  in
  (* sail_cast (fun kid__n => ty.bvec kid__n) Heq_kid__n (exp_var variable), or back with eq_sym *)
  let cast ~(backwards : bool) (variable : string) : Exp.t =
    Cast { steps = [ { variable = kid_n; family = ty_bits_n } ]; backwards; operand = Variable (id variable) }
  in
  let fails (message : string) : Stm.t = Fail { typ = ty_bits_n; message }
  in
  "specialized branches" >::: [
    test "'n is a parameter of the function: 'n == 8 is decided, v is cast to bits(8), the result back to bits('n)"
      ~bound:(Some [ kid_n ]) (branch ())
      (DecideEquality {
          variable   = kid_n;
          value      = Z.of_int 8;
          when_equal = Let {
              binder = id "v";
              typ    = ty_bits_8;
              bound  = Expression (cast ~backwards:false "v");
              body   = Let { binder = id "ж_specialized"; typ = ty_bits_8; bound = stm_call "f" []; body = Expression (cast ~backwards:true "ж_specialized") };
            };
          otherwise  = fails "unreachable: Sail's typing fixes kid__n = 8 here";
        });

    test "a fact over 'n, 'n > 4, is decided inside the equality"
      ~bound:(Some [ kid_n ]) (branch ~facts:[ GreaterThan (Var kid_n, Constant (Z.of_int 4)) ] ~rebinds:[] ())
      (DecideEquality {
          variable   = kid_n;
          value      = Z.of_int 8;
          when_equal = DecideFacts {
              facts     = [ GreaterThan (Var kid_n, Constant (Z.of_int 4)) ];
              when_true = Let { binder = id "ж_specialized"; typ = ty_bits_8; bound = stm_call "f" []; body = Expression (cast ~backwards:true "ж_specialized") };
              otherwise = fails "unreachable: Sail's typing fixes kid__n = 8 here";
            };
          otherwise  = fails "unreachable: Sail's typing fixes kid__n = 8 here";
        });

    test "'n is not bound by the function: nothing is decided or cast" ~bound:(Some []) (branch ()) (stm_call "f" []);

    test "outside a function: nothing is decided or cast" ~bound:None (branch ()) (stm_call "f" []);
  ]


let test_statements =
  "statements" >::: [
    test_statement "let e = g() in match e { A => f(), B => h() } matches on g(): the let is left out"
      (let_in ~typ:(Enum (id "E")) "e" (call "g" []) (enum_match "e" [ ("A", call "f" []); ("B", call "h" []) ]))
      (MatchEnum { matched = stm_call "g" []; enum_identifier = id "E"; cases = [ (id "A", stm_call "f" []); (id "B", stm_call "h" []) ] });

    test_statement "let e = g() in match e { A => e, B => h() } keeps the let: a case uses e"
      (let_in ~typ:(Enum (id "E")) "e" (call "g" []) (enum_match "e" [ ("A", Expression (Variable (id "e", Enum (id "E")))); ("B", call "h" []) ]))
      (Let {
          binder = id "e";
          typ    = Enum (id "E");
          bound  = stm_call "g" [];
          body   = MatchEnum { matched = Expression (Variable (id "e")); enum_identifier = id "E"; cases = [ (id "A", Expression (Variable (id "e"))); (id "B", stm_call "h" []) ] };
        });

    test_statement "match u { () => f() } on unit is f()"
      (Match (MatchEnum { matched = id "u"; matched_type = id "unit"; cases = Identifier.Map.of_alist_exn [ (id "unit", call "f" []) ] }))
      (stm_call "f" []);

    test_statement "match x { C(a) => f() } of the family U has U's parameter in its tag"
      (Match (MatchVariant { matched = id "x"; matched_type = id "U"; cases = Identifier.Map.of_alist_exn [ (id "C", ([ id "a" ], call "f" [])) ] }))
      (MatchUnion { matched = Expression (Variable (id "x")); tag = { type_identifier = id "U"; parameters = [ id "kid__n" ] }; cases = [ (id "C", [ id "a" ], stm_call "f" []) ] });

    test_statement "match x { C(a) => f() } of W, defined twice: the translation fails"
      (Match (MatchVariant { matched = id "x"; matched_type = id "W"; cases = Identifier.Map.of_alist_exn [ (id "C", ([ id "a" ], call "f" [])) ] }))
      (Failure "expected exactly one matching definition");

    test_statement "let { a = x } = g() in f() of the family R has R's parameter in its tag"
      (DestructureRecord { record_type_identifier = id "R"; field_identifiers = [ id "a" ]; binders = [ id "x" ]; destructured_record = call "g" []; body = call "f" [] })
      (MatchRecord { record = stm_call "g" []; tag = { type_identifier = id "R"; parameters = [ id "kid__n" ] }; bindings = [ (id "a", id "x") ]; body = stm_call "f" [] });

    test_statement "internal_error(\"...\"); f() gives the discarded value the type unit"
      (Seq (call "internal_error" [ Value (String "...") ], call "f" []))
      (Sequence { left = stm_call "internal_error" [ String "..." ]; right = stm_call "f" []; discarded_type = Some Unit });

    test_statement "g(); f() leaves the discarded type to Rocq"
      (Seq (call "g" [], call "f" []))
      (Sequence { left = stm_call "g" []; right = stm_call "f" []; discarded_type = None });

    test_statement "a cast is left out" (Cast (call "f" [], Int None)) (stm_call "f" []);

    test_statement "a throw left after SailToNanosail.Exceptions: the translation fails"
      (Throw { value = int 1; typ = Unit; exception_type = Int None; channel = SailException })
      (Failure "throw left in a translated function");
  ]


(*
   The foreign functions that translated bodies call (Translation.foreign_functions), in the order of the
   externs (gcd_int, then access). access(v, i) is a slice if i is known where it is called, a foreign call
   otherwise: each call is translated with the local variables in scope where it is.
*)
let test_foreign_functions =
  let test (description : string) (bodies : Statement.t list) (expected : string list) =
    description >:: fun _ -> begin
        let actual =
          List.map ~f:(Translation.of_statement ~context ~scope:Identifier.Map.empty) bodies
          |> Translation.foreign_functions ~context
          |> List.map ~f:(fun (foreign : Microsail.Ast.Foreign.t) -> Identifier.to_string foreign.identifier)
        in
        assert_equal ~printer:(String.concat ~sep:", ") ~cmp:(List.equal String.equal) expected actual
      end
  and v : Expression.t = Variable (id "v", Bitvector (Constant (Z.of_int 4)))
  and i : Expression.t = Variable (id "i", Int None)
  in
  let access : Statement.t = call "access" [ v; i ]
  in
  "foreign functions" >::: [
    test "gcd_int(n, 2) is a foreign call" [ call "gcd_int" [ n; int 2 ] ] [ "gcd_int" ];

    test "access(v, 2) is a slice, no foreign call" [ call "access" [ v; int 2 ] ] [];

    test "let i = 2 in access(v, i) is a slice: i is known where access is called" [ let_in "i" (Expression (int 2)) access ] [];

    test "access(v, n) is a foreign call: n is not known" [ call "access" [ v; n ] ] [ "access" ];

    test "access(v, i) after let i = 2 in another body is a foreign call: i is not in scope"
      [ let_in "i" (Expression (int 2)) (call "g" []); access ]
      [ "access" ];

    test "let i = 1 in let i = i + 1 in access(v, i) is a slice: the inner i is 2"
      [ let_in "i" (Expression (int 1)) (let_in "i" (Expression (BinaryOperation (Plus, i, int 1))) access) ]
      [];

    test "a call to a function that is no extern is no foreign call" [ call "g" [ n ] ] [];

    test "the externs come in the order of their declarations, not of their calls"
      [ Seq (call "access" [ v; n ], call "gcd_int" [ n; n ]) ] [ "gcd_int"; "access" ];

    test "an extern called in one branch of a match is used"
      [ Match (MatchBool { condition = id "c"; when_true = call "g" []; when_false = call "gcd_int" [ n; n ] }) ] [ "gcd_int" ];

    test "let i = 2 in access(v, i) is a slice; access(v, i) after i = 3 is a foreign call"
      [ let_in "i" (Expression (int 2))
          (Seq (access, Seq (AssignVariable { variable_identifier = id "i"; assigned_value = Expression (int 3) }, access))) ]
      [ "access" ];

    test "access(v, i) with i a pattern variable, in a let left out for its match, is a foreign call"
      [ let_in "i" (Expression (int 2))
          (let_in ~typ:(Enum (id "E")) "e" (call "gcd_int" [ n; n ])
             (enum_match "e" [ ("A", Match (MatchProduct { matched = id "p"; type_fst = Int None; type_snd = Int None; id_fst = id "i"; id_snd = id "j"; body = access }));
                               ("B", call "access" [ v; int 2 ]) ])) ]
      [ "gcd_int"; "access" ];

    test "a record destructuring makes its variables unknown: access(v, i) is a foreign call"
      [ let_in "i" (Expression (int 2))
          (DestructureRecord { record_type_identifier = id "R"; field_identifiers = [ id "f" ]; binders = [ id "i" ]; destructured_record = call "g" []; body = access }) ]
      [ "access" ];
  ]


(*
   The module layer: value definitions, registers, type definitions, foreign functions and function
   declarations, all outside any function body.
*)
let test_module_layer =
  let module Ty      = Microsail.Ast.Ty in
  let module Val     = Microsail.Ast.Val in
  let module Reg     = Microsail.Ast.Reg in
  let module TypeDef = Microsail.Ast.TypeDef in
  let module Foreign = Microsail.Ast.Foreign in
  let module Fun     = Microsail.Ast.Fun in
  let kid_n = id "kid__n"
  in
  let constant (value : int) : Ast.Numeric.Expression.t = Constant (Z.of_int value)
  and size_constant (value : int) : Microsail.Ast.Numeric.Expression.t = Constant (Z.of_int value)
  in
  (* bits(8 * 'n / 8): simplified to bits('n) in a type *)
  let eight_n_over_eight : Ast.Numeric.Expression.t =
    BinaryOperation (Div, BinaryOperation (Mul, constant 8, Var kid_n), constant 8)
  in
  let quantifier_n : Ast.TypeQuantifier.t = TypeQuantifier [ (kid_n, Int) ]
  and ir_quantifier_n : Microsail.Ast.TypeQuantifier.t = TypeQuantifier [ (kid_n, Int) ]
  in
  let test_value_definition (description : string) (definition : Ast.Definition.Value.t) (expected : (Val.definition, string) Result.t) =
    description >:: fun _ -> begin
        let printer (result : (Val.definition, string) Result.t) : string =
          match result with
          | Ok definition -> Val.definition_to_string definition
          | Error message -> "Error " ^ message
        and cmp (result : (Val.definition, string) Result.t) (result' : (Val.definition, string) Result.t) : bool =
          Result.equal Val.equal_definition String.equal result result'
        in
        assert_equal ~printer ~cmp expected (Translation.of_value_definition ~context definition)
      end
  in
  let test_register (description : string) (register : Ast.Definition.Register.t) (expected : Reg.t) =
    description >:: fun _ -> begin
        assert_equal ~printer:Reg.to_string ~cmp:Reg.equal expected (Translation.of_register ~context register)
      end
  in
  let test_type_definition (description : string) (definition : Ast.Definition.Type.t) (expected : TypeDef.t) =
    description >:: fun _ -> begin
        assert_equal ~cmp:TypeDef.equal expected (Translation.of_type_definition ~context definition)
      end
  in
  "module layer" >::: [
    test_value_definition "let limit = 0b1011 is a bitvector of size 4 and value 11"
      { identifier = id "limit"; value = Bitvector [ true; false; true; true ] }
      (Ok { identifier = id "limit"; typ = Bitvector (Size (size_constant 4)); value = Bitvector { size = 4; value = Z.of_int 11 } });

    test_value_definition "let width = 64 is renamed, as the type width exists"
      { identifier = id "width"; value = Int (Z.of_int 64) }
      (Ok { identifier = id "width_value"; typ = Int; value = Int (Z.of_int 64) });

    test_value_definition "let size = 1 cannot be named: there are two types size"
      { identifier = id "size"; value = Int Z.one }
      (Error "expected exactly one matching definition");

    test_register "register r : bits(8 * 'n / 8) = 0b1: the type is simplified, the value translated"
      { identifier = id "r"; typ = Bitvector eight_n_over_eight; initial_value = Specified (Bitvector [ true ]) }
      { identifier = id "r"; typ = Bitvector (Size (Var kid_n)); initial_value = Specified (Bitvector { size = 1; value = Z.one }) };

    test_register "register flag : bool, without an initial value"
      { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified }
      { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified };

    test_type_definition "struct R('n) = { f : bits(8 * 'n / 8) }: the field's type is simplified"
      (Record { identifier = id "R"; type_quantifier = quantifier_n; fields = [ (id "f", Bitvector eight_n_over_eight) ] })
      (Record { identifier = id "R"; type_quantifier = ir_quantifier_n; family_parameters = [ kid_n ]; fields = [ (id "f", Bitvector (Size (Var kid_n))) ] });

    test_type_definition "union U('n) = { A : bits('n), B : (int, bool) }"
      (Variant { identifier = id "U"; type_quantifier = quantifier_n; constructors = [ (id "A", [ Bitvector (Var kid_n) ]); (id "B", [ Int None; Bool ]) ] })
      (Variant { identifier = id "U"; type_quantifier = ir_quantifier_n; family_parameters = [ kid_n ]; constructors = [ (id "A", [ Bitvector (Size (Var kid_n)) ]); (id "B", [ Int; Bool ]) ] });

    test_type_definition "type double : Int = 8 * 4 is not simplified: Rocq defines it as written"
      (Abbreviation { identifier = id "double"; abbreviation = NumericExpression (TypeQuantifier [], BinaryOperation (Mul, constant 8, constant 4)) })
      (Abbreviation { identifier = id "double"; abbreviation = NumericExpression (TypeQuantifier [], Size (BinaryOperation (Mul, size_constant 8, size_constant 4))) });

    test_type_definition "type word = bits(8 * 4 / 1) is an alias of ty.bvec 32"
      (Abbreviation { identifier = id "word"; abbreviation = Alias (TypeQuantifier [], Bitvector (BinaryOperation (Div, BinaryOperation (Mul, constant 8, constant 4), constant 1))) })
      (Abbreviation { identifier = id "word"; abbreviation = Alias (TypeQuantifier [], Bitvector (Size (size_constant 32))) });

    "the extern access becomes a foreign function with muSail types" >:: (fun _ -> begin
        let extern = Identifier.Map.find_exn context.externs.by_name (id "access")
        in
        let foreign : Foreign.t = Translation.of_extern ~context extern
        in
        assert_equal ~printer:Fn.id "access" (Identifier.to_string foreign.identifier);
        assert_equal ~printer:(fun types -> String.concat ~sep:", " @@ List.map ~f:Ty.to_string types) ~cmp:(List.equal Ty.equal) [ Bitvector (Size (size_constant 4)); Int ] foreign.parameter_types;
        assert_equal ~printer:Ty.to_string ~cmp:Ty.equal (Bitvector (Size (size_constant 1))) foreign.result_type;
        assert_bool "pure" foreign.pure
      end);

    "val f : forall 'n. bits(8 * 'n / 8) -> bool declares f with kid__n and simplified types" >:: (fun _ -> begin
        let f : Ast.Definition.Function.t =
          {
            function_name    = id "f";
            function_type    = { parameters = [ (id "x", Bitvector eight_n_over_eight) ]; return_type = Bool };
            function_body    = Expression (Value (Bool true));
            polymorphic      = false;
            monomorphs       = [];
            type_constraints = [];
          }
        in
        let context = { context with signatures = Translation.Signatures.of_functions [ f ] }
        in
        let declaration = Translation.of_function_declaration ~context f
        and expected : Fun.declaration =
          {
            identifier  = id "f";
            signature   = Translation.Vocabulary.signature @@ Translation.Signatures.find context.signatures f;
            parameters  = [ (id "x", Bitvector (Size (Var kid_n))) ];
            result_type = Bool;
          }
        in
        assert_equal ~printer:Fun.declaration_to_string ~cmp:Fun.equal_declaration expected declaration;
        assert_equal ~printer:(fun ids -> String.concat ~sep:", " @@ List.map ~f:Identifier.to_string ids) ~cmp:(List.equal Identifier.equal)
          [ kid_n ] (List.map ~f:fst declaration.signature.parameters)
      end);
  ]

(*
   of_program on a program with a register and a top-level value, whose Sail definitions come from
   type checking  register flag : bool  and  let limit : int = 3
*)
let test_program =
  "of_program" >:: fun _ ->
    Libsail.Parmap.toplevel_handler @@ fun () ->
      let ast, _ = RewriteTesting.type_check [ {| register flag : bool |}; {| let limit : int = 3 |} ]
      in
      let register_sail, value_sail =
        match ast.defs with
        | [ register_sail; value_sail ] -> (register_sail, value_sail)
        | definitions                   -> assert_failure (Printf.sprintf "expected two definitions, got %d" (List.length definitions))
      in
      let program : Ast.Program.t =
        {
          definitions = [
            (register_sail, RegisterDefinition { identifier = Identifier.mk "flag"; typ = Bool; initial_value = NoneSpecified });
            (value_sail,    ValueDefinition { identifier = Identifier.mk "limit"; value = Int (Z.of_int 3) });
          ];
          polymorphic_argtypes = Identifier.Map.empty;
        }
      in
      let microsail = Translation.of_program ~inline_abbreviations:false program
      in
      let identifiers (identifiers : Identifier.t list) : string = String.concat ~sep:", " @@ List.map ~f:Identifier.to_string identifiers
      in
      (* each register and value comes with its own Sail definition, the one the nanosail program pairs it with *)
      begin
        match microsail.registers with
        | [ (sail_definition, register) ] -> begin
            assert_equal ~printer:identifiers ~cmp:(List.equal Identifier.equal) [ Identifier.mk "flag" ] [ register.identifier ];
            assert_bool "the register's Sail definition" (phys_equal sail_definition register_sail)
          end
        | registers -> assert_failure (Printf.sprintf "expected one register, got %d" (List.length registers))
      end;
      begin
        match microsail.value_definitions with
        | [ (sail_definition, Ok definition) ] -> begin
            assert_equal ~printer:identifiers ~cmp:(List.equal Identifier.equal) [ Identifier.mk "limit" ] [ definition.identifier ];
            assert_bool "the value's Sail definition" (phys_equal sail_definition value_sail)
          end
        | [ (_, Error message) ] -> assert_failure ("the value is not translated: " ^ message)
        | definitions -> assert_failure (Printf.sprintf "expected one value, got %d" (List.length definitions))
      end


let test_suite =
  "NanosailToMicrosail" >::: [
    test_values;
    test_variables;
    test_operations;
    test_constructors;
    test_bitvectors;
    test_scopes;
    test_calls;
    test_types;
    test_builtins;
    test_sizes;
    test_specialize;
    test_statements;
    test_foreign_functions;
    test_module_layer;
    test_program;
  ]

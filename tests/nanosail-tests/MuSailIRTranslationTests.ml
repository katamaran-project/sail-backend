open Base
open OUnit2

module Exp         = Nanosail.MuSailIR.Exp
module Stm         = Nanosail.MuSailIR.Stm
module Translation = Nanosail.MuSailIR.Translation
module Ast         = Nanosail.Ast
module Expression  = Nanosail.Ast.Expression
module Identifier  = Nanosail.Ast.Identifier
module ValueNames  = Nanosail.Ast.ValueNames
module Statement   = Nanosail.Ast.Statement
module CompileTimeIntegers = Nanosail.Ast.CompileTimeIntegers


(*
   MuSailIR.Translation: what nanosail expressions and statements become in the muSail IR. In these tests,
   the program has

     type width : Int = 32      and   let width = 64     so the value width is named width_value in Rocq
     type size and type size                              two types named size: the value size cannot be named
     union U('n) = { ... }                                a width family, with the parameter kid__n
     union V = { ... }                                    a union without parameters
     union W twice                                        a union defined twice
     struct R('n) = { ... }                               a record family, with the parameter kid__n
     val internal_error : forall 'a. string -> 'a         a result type that nothing determines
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
      (Value { typ = Enum (id "E"); value = Enum { type_identifier = id "E"; constructor_identifier = id "A" } });

    test "a bitvector value cannot be translated: a hole" (Value (Bitvector [ true ])) (Hole { message = None });
  ]


let test_variables =
  "variables" >::: [
    test "a local variable" x (Variable (id "x"));

    test "a top-level value keeps its name if no type has it"
      (TopLevelValue (id "limit", Int None)) (TopLevelValue { typ = Int None; rocq_name = id "limit" });

    test "a top-level value named like a type is renamed: width_value"
      (TopLevelValue (id "width", Int None)) (TopLevelValue { typ = Int None; rocq_name = id "width_value" });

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
      (Record { type_identifier = id "S"; indices = [ Constant (Z.of_int 8) ]; fields = [ id "a" ] });

    test "inl(x) of int + bool has the type of the other side, bool"
      (Injection { side = Left; left_type = Int None; right_type = Bool; value = x })
      (Injection { side = Left; other_type = Bool; value = Variable (id "x") });

    test "inr(x) of bool + int has the type of the other side, bool"
      (Injection { side = Right; left_type = Bool; right_type = Int None; value = x })
      (Injection { side = Right; other_type = Bool; value = Variable (id "x") });
  ]


let test_bitvectors =
  let append (low_width : int) (high_width : int) (low : Exp.t) (high : Exp.t) : Exp.t =
    BinaryOperation { operator = BitvectorAppend { low_width; high_width }; left = low; right = high }
  in
  "bitvectors" >::: [
    test "[0b1, 0b0] is the literal 0b10" (Bitvector [ bit true; bit false ]) (BitvectorLiteral [ true; false ]);

    test "[b, 0b1, 0b0, c] is (b @ 0b10) @ c, appended from c, the least significant"
      (Bitvector [ b; bit true; bit false; c ])
      (append 3 1 (append 1 2 (Variable (id "c")) (BitvectorLiteral [ true; false ])) (Variable (id "b")));
  ]


(* Statements *)

let test_statement (description : string) (statement : Statement.t) (expected : Stm.t) =
  description >:: fun _ -> begin
      assert_equal ~printer:Stm.to_string ~cmp:Stm.equal expected (Translation.of_statement ~context ~scope:Identifier.Map.empty statement)
    end

let call (name : string) (arguments : Expression.t list) : Statement.t = Call (id name, arguments)

let let_in ?(typ : Ast.Type.t = Int None) (binder : string) (binding_statement : Statement.t) (body_statement : Statement.t) : Statement.t =
  Let { binder = id binder; binding_statement_type = typ; binding_statement; body_statement }

(* The scope of a call: n = 8 is (n, Some 8), an unknown n is (n, None) *)
let known (bindings : (string * int option) list) : CompileTimeIntegers.scope =
  Identifier.Map.of_alist_exn @@ List.map bindings ~f:(fun (name, value) -> (id name, Option.map value ~f:Z.of_int))

let stm_call ?(known_integers : CompileTimeIntegers.scope = Identifier.Map.empty) (name : string) (arguments : Expression.t list) : Stm.t =
  Call { function_identifier = id name; arguments; known_integers }

let enum_match (matched : string) (cases : (string * Statement.t) list) : Statement.t =
  Match (MatchEnum { matched = id matched; matched_type = id "E"; cases = Identifier.Map.of_alist_exn @@ List.map cases ~f:(fun (constructor, clause) -> (id constructor, clause)) })


let test_scopes =
  "compile-time integers at calls" >::: [
    test_statement "let n = 8 in f(n): n is 8 at the call"
      (let_in "n" (Expression (int 8)) (call "f" [ Variable (id "n", Int None) ]))
      (Let { binder = id "n"; typ = Int None; bound = Expression (Int (Z.of_int 8)); body = stm_call ~known_integers:(known [ ("n", Some 8) ]) "f" [ Variable (id "n", Int None) ] });

    test_statement "let n = limit + 1 in f(n): n is 17, from the top-level limit"
      (let_in "n" (Expression (BinaryOperation (Plus, TopLevelValue (id "limit", Int None), int 1))) (call "f" []))
      (Let {
          binder = id "n";
          typ    = Int None;
          bound  = Expression (BinaryOperation { operator = Plus; left = TopLevelValue { typ = Int None; rocq_name = id "limit" }; right = Int Z.one });
          body   = stm_call ~known_integers:(known [ ("n", Some 17) ]) "f" [];
        });

    test_statement "let n = 8 in { n = 9; f() }: n is unknown, since it is assigned"
      (let_in "n" (Expression (int 8)) (Seq (AssignVariable { variable_identifier = id "n"; assigned_value = Expression (int 9) }, call "f" [])))
      (Let {
          binder = id "n";
          typ    = Int None;
          bound  = Expression (Int (Z.of_int 8));
          body   = Sequence {
              left           = Assign { variable_identifier = id "n"; assigned_value = Expression (Int (Z.of_int 9)) };
              right          = stm_call ~known_integers:(known [ ("n", None) ]) "f" [];
              discarded_type = None;
            };
        });

    test_statement "let n = 8 in match p { (n, m) => f() }: the pattern variables n and m are unknown"
      (let_in "n" (Expression (int 8))
         (Match (MatchProduct { matched = id "p"; type_fst = Int None; type_snd = Int None; id_fst = id "n"; id_snd = id "m"; body = call "f" [] })))
      (Let {
          binder = id "n";
          typ    = Int None;
          bound  = Expression (Int (Z.of_int 8));
          body   = MatchProduct { scrutinee = Variable (id "p"); first = id "n"; second = id "m"; body = stm_call ~known_integers:(known [ ("n", None); ("m", None) ]) "f" [] };
        });

    test_statement "let n = g() in f(): the bound statement does not see n"
      (let_in "n" (call "g" []) (call "f" []))
      (Let { binder = id "n"; typ = Int None; bound = stm_call "g" []; body = stm_call ~known_integers:(known [ ("n", None) ]) "f" [] });
  ]


let test_statements =
  "statements" >::: [
    test_statement "let e = g() in match e { A => f(), B => h() } matches on g(): the let is left out"
      (let_in ~typ:(Enum (id "E")) "e" (call "g" []) (enum_match "e" [ ("A", call "f" []); ("B", call "h" []) ]))
      (MatchEnum { scrutinee = Statement (stm_call "g" []); enum_identifier = id "E"; cases = [ (id "A", stm_call "f" []); (id "B", stm_call "h" []) ] });

    test_statement "let e = g() in match e { A => e, B => h() } keeps the let: a case uses e"
      (let_in ~typ:(Enum (id "E")) "e" (call "g" []) (enum_match "e" [ ("A", Expression (Variable (id "e", Enum (id "E")))); ("B", call "h" []) ]))
      (Let {
          binder = id "e";
          typ    = Enum (id "E");
          bound  = stm_call "g" [];
          body   = MatchEnum {
              scrutinee       = Variable (id "e");
              enum_identifier = id "E";
              cases           = [ (id "A", Expression (Variable (id "e"))); (id "B", stm_call ~known_integers:(known [ ("e", None) ]) "h" []) ];
            };
        });

    test_statement "match u { () => f() } on unit is f()"
      (Match (MatchEnum { matched = id "u"; matched_type = id "unit"; cases = Identifier.Map.of_alist_exn [ (id "unit", call "f" []) ] }))
      (stm_call "f" []);

    test_statement "match x { C(a) => f() } of the family U has U's parameter in its tag"
      (Match (MatchVariant { matched = id "x"; matched_type = id "U"; cases = Identifier.Map.of_alist_exn [ (id "C", ([ id "a" ], call "f" [])) ] }))
      (MatchUnion {
          scrutinee = Variable (id "x");
          tag       = { type_identifier = id "U"; parameters = [ id "kid__n" ] };
          cases     = [ (id "C", [ id "a" ], stm_call ~known_integers:(known [ ("a", None) ]) "f" []) ];
        });

    test_statement "match x { C(a) => f() } of W, defined twice: the translation fails"
      (Match (MatchVariant { matched = id "x"; matched_type = id "W"; cases = Identifier.Map.of_alist_exn [ (id "C", ([ id "a" ], call "f" [])) ] }))
      (Failure "expected exactly one matching definition");

    test_statement "let { a = x } = g() in f() of the family R has R's parameter in its tag, and x unknown in f()"
      (DestructureRecord { record_type_identifier = id "R"; field_identifiers = [ id "a" ]; binders = [ id "x" ]; destructured_record = call "g" []; body = call "f" [] })
      (MatchRecord {
          record   = stm_call "g" [];
          tag      = { type_identifier = id "R"; parameters = [ id "kid__n" ] };
          bindings = [ (id "a", id "x") ];
          body     = stm_call ~known_integers:(known [ ("x", None) ]) "f" [];
        });

    test_statement "internal_error(\"...\"); f() gives the discarded value the type unit"
      (Seq (call "internal_error" [ Value (String "...") ], call "f" []))
      (Sequence { left = stm_call "internal_error" [ Value (String "...") ]; right = stm_call "f" []; discarded_type = Some Unit });

    test_statement "g(); f() leaves the discarded type to Rocq"
      (Seq (call "g" [], call "f" []))
      (Sequence { left = stm_call "g" []; right = stm_call "f" []; discarded_type = None });

    test_statement "a cast is left out" (Cast (call "f" [], Int None)) (stm_call "f" []);

    test_statement "a throw left after SailToNanosail.Exceptions: the translation fails"
      (Throw { value = int 1; typ = Unit; exception_type = Int None; channel = SailException })
      (Failure "throw left in a translated function");
  ]


(*
   The scope each call gets is the one Ast.CompileTimeIntegers.calls_of_body gives it: Ast.ForeignCalls
   relies on calls_of_body, the printer on the translation.
*)
let test_scopes_agree_with_calls_of_body =
  let rec calls (statement : Stm.t) : (string * CompileTimeIntegers.scope) list =
    let of_scrutinee (scrutinee : Stm.scrutinee) : (string * CompileTimeIntegers.scope) list =
      match scrutinee with
      | Variable _          -> []
      | Statement statement -> calls statement
    in
    match statement with
    | Call { function_identifier; known_integers; _ }         -> [ (Identifier.to_string function_identifier, known_integers) ]
    | Let { bound; body; _ }                                  -> calls bound @ calls body
    | Sequence { left; right; _ }                             -> calls left @ calls right
    | Assign { assigned_value; _ }                            -> calls assigned_value
    | MatchList { scrutinee; when_nil; when_cons; _ }         -> of_scrutinee scrutinee @ calls when_nil @ calls when_cons
    | MatchProduct { scrutinee; body; _ }                     -> of_scrutinee scrutinee @ calls body
    | MatchTuple { scrutinee; body; _ }                       -> of_scrutinee scrutinee @ calls body
    | If { condition; when_true; when_false }                 -> of_scrutinee condition @ calls when_true @ calls when_false
    | MatchEnum { scrutinee; cases; _ }                       -> of_scrutinee scrutinee @ List.concat_map cases ~f:(fun (_, clause) -> calls clause)
    | MatchUnion { scrutinee; cases; _ }                      -> of_scrutinee scrutinee @ List.concat_map cases ~f:(fun (_, _, clause) -> calls clause)
    | MatchSum { scrutinee; when_left; when_right; _ }        -> of_scrutinee scrutinee @ calls when_left @ calls when_right
    | MatchRecord { record; body; _ }                         -> calls record @ calls body
    | Specialize { body; _ }                                  -> calls body
    | Located { statement; _ }                                -> calls statement
    | Expression _ | ReadRegister _ | WriteRegister _ | Fail _ | Unconstrained _ | Failure _ -> []
  in
  let test (description : string) (body : Statement.t) =
    description >:: fun _ -> begin
        let expected =
          List.map (CompileTimeIntegers.calls_of_body body ~top_level:context.top_level_integers) ~f:(fun (call : CompileTimeIntegers.call) ->
              (Identifier.to_string call.identifier, call.scope)
            )
        and actual =
          calls @@ Translation.of_statement ~context ~scope:Identifier.Map.empty body
        in
        let to_string (calls : (string * CompileTimeIntegers.scope) list) : string =
          String.concat ~sep:"; " @@ List.map calls ~f:(fun (name, scope) ->
              Stm.to_string (Call { function_identifier = id name; arguments = []; known_integers = scope })
            )
        in
        assert_equal
          ~printer:to_string
          ~cmp:(List.equal (fun (name, scope) (name', scope') -> String.equal name name' && Identifier.Map.equal (Option.equal Z.equal) scope scope'))
          expected actual
      end
  in
  "scopes agree with calls_of_body" >::: [
    test "lets, an assignment and a match"
      (let_in "n" (Expression (int 8))
         (let_in "m" (call "g" [])
            (Seq (AssignVariable { variable_identifier = id "m"; assigned_value = call "h" [] },
                  Match (MatchSum {
                      matched    = id "s";
                      left_type  = Int None;
                      right_type = Int None;
                      when_left  = (id "n", call "f" []);
                      when_right = (id "k", call "f" []);
                    })))));

    test "a let left out for its match, with a call in its bound statement"
      (let_in ~typ:(Enum (id "E")) "e" (let_in "n" (Expression (int 4)) (call "g" [])) (enum_match "e" [ ("A", call "f" []); ("B", call "h" []) ]));

    test "a record destructuring inside a list match"
      (Match (MatchList {
           matched      = id "xs";
           element_type = Int None;
           when_nil     = call "f" [];
           when_cons    = (id "x", id "rest",
                           DestructureRecord { record_type_identifier = id "R"; field_identifiers = [ id "a" ]; binders = [ id "y" ]; destructured_record = call "g" []; body = call "h" [] });
         }));
  ]


let test_suite =
  "MuSailIR.Translation" >::: [
    test_values;
    test_variables;
    test_operations;
    test_constructors;
    test_bitvectors;
    test_scopes;
    test_statements;
    test_scopes_agree_with_calls_of_body;
  ]

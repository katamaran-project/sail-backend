open Base
open OUnit2
open Nanosail


let mkid  = Ast.Identifier.mk
let mkgid = Fn.compose Ast.Identifier.mk_generated Int.to_string


let test_is_generated =
  let test_is_generated identifier =
    let test_label =
      FExpr.to_string @@ Ast.Identifier.to_fexpr identifier
    and message =
      "should be recognized as generated"
    in
    test_label >:: fun _ -> assert_bool message (Ast.Identifier.is_generated identifier)
  and test_is_not_generated identifier =
    let test_label =
      FExpr.to_string @@ Ast.Identifier.to_fexpr identifier
    and message =
      "should be recognized as not generated"
    in
    test_label >:: fun _ -> assert_bool message (not @@ Ast.Identifier.is_generated identifier)
  in
  "is normalized" >::: List.concat [
    List.map ~f:(Fn.compose test_is_generated mkgid) @@ List.range 0 100;
    List.map ~f:(Fn.compose test_is_not_generated mkid) @@ [ "x"; "y"; "xyz" ];
  ]


let test_normalize_expressions =
  let test (expression, expected) =
    let label =
      Printf.sprintf "normalizing %s" (FExpr.to_string @@ Ast.Expression.to_fexpr expression)
    in
    label >:: fun _ -> begin
        let actual = Normalize.normalize_expression expression
        in
        assert_equal
          ~cmp:Ast.Expression.equal
          ~printer:(Fn.compose FExpr.to_string Ast.Expression.to_fexpr)
          expected
          actual
      end
  in
  let open Ast.Expression
  in
  let mkgenvar ?(t = Ast.Type.Int None) n =
    Variable (mkgid n, t)
  in
  "expressions" >::: List.map ~f:test [
    (
      Variable (mkid "x", Ast.Type.Int None),
      Variable (mkid "x", Ast.Type.Int None)
    );
    (
      mkgenvar 0,
      mkgenvar 0
    );
    (
      mkgenvar 1,
      mkgenvar 0
    );
    (
      mkgenvar 500,
      mkgenvar 0
    );
    (
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 0, mkgenvar ~t:Ast.Type.Bool 1),
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 0, mkgenvar ~t:Ast.Type.Bool 1)
    );
    (
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 1, mkgenvar ~t:Ast.Type.Bool 2),
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 0, mkgenvar ~t:Ast.Type.Bool 1)
    );
    (
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 5, mkgenvar ~t:Ast.Type.Bool 3),
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 0, mkgenvar ~t:Ast.Type.Bool 1)
    );
    (
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 5, mkgenvar ~t:Ast.Type.Bool 5),
      BinaryOperation (Ast.BinaryOperator.And, mkgenvar ~t:Ast.Type.Bool 0, mkgenvar ~t:Ast.Type.Bool 0)
    );
    (
      Tuple [ mkgenvar 0 ],
      Tuple [ mkgenvar 0 ]
    );
    (
      Tuple [ mkgenvar 1 ],
      Tuple [ mkgenvar 0 ]
    );
    (
      Tuple [ mkgenvar 1; mkgenvar 0 ],
      Tuple [ mkgenvar 0; mkgenvar 1 ]
    );
    (
      Tuple [ mkgenvar 1; mkgenvar 1 ],
      Tuple [ mkgenvar 0; mkgenvar 0 ]
    );
    (
      Tuple [ mkgenvar 5; mkgenvar 5 ],
      Tuple [ mkgenvar 0; mkgenvar 0 ]
    );
    (
      Tuple [ mkgenvar 1; mkgenvar 2; mkgenvar 3; mkgenvar 4 ],
      Tuple [ mkgenvar 0; mkgenvar 1; mkgenvar 2; mkgenvar 3 ]
    );
    (
      Tuple [ mkgenvar 1; mkgenvar 1; mkgenvar 3; mkgenvar 4 ],
      Tuple [ mkgenvar 0; mkgenvar 0; mkgenvar 1; mkgenvar 2 ]
    );
    (
      Tuple [ mkgenvar 1; mkgenvar 1; mkgenvar 3; mkgenvar 1 ],
      Tuple [ mkgenvar 0; mkgenvar 0; mkgenvar 1; mkgenvar 0 ]
    );
    (
      List [ mkgenvar 3; mkgenvar 1 ],
      List [ mkgenvar 0; mkgenvar 1 ]
    );
    (
      Bitvector [ Value (Ast.Value.Bit true) ],
      Bitvector [ Value (Ast.Value.Bit true) ]
    );
    (
      Bitvector [ mkgenvar ~t:Ast.Type.Bit 3; Value (Ast.Value.Bit false); mkgenvar ~t:Ast.Type.Bit 1 ],
      Bitvector [ mkgenvar ~t:Ast.Type.Bit 0; Value (Ast.Value.Bit false); mkgenvar ~t:Ast.Type.Bit 1 ]
    );
  ]


(*
   Pairs (statement, expected) where expected is the statement after normalization.
   Generated identifiers are numbered in the order normalize_statement first encounters them.
*)
let statement_cases : (Ast.Statement.t * Ast.Statement.t) list =
  let open Ast.Statement
  in
  let int  : Ast.Type.t = Int None
  in
  let gvar ?(t = int) n : Ast.Expression.t = Variable (mkgid n, t)
  and var  ?(t = int) id : Ast.Expression.t = Variable (mkid id, t)
  in
  let sgvar ?(t = int) n : t = Expression (gvar ~t n)
  and svar  ?(t = int) id : t = Expression (var ~t id)
  in
  [
    (* Let: the binder is numbered first, then the binding statement, then the body *)
    (
      Let { binder = mkgid 5; binding_statement_type = int; binding_statement = sgvar 9; body_statement = sgvar 5 },
      Let { binder = mkgid 0; binding_statement_type = int; binding_statement = sgvar 1; body_statement = sgvar 0 }
    );

    (* Sail-named identifiers are left alone *)
    (
      Let { binder = mkid "x"; binding_statement_type = int; binding_statement = sgvar 3; body_statement = svar "x" },
      Let { binder = mkid "x"; binding_statement_type = int; binding_statement = sgvar 0; body_statement = svar "x" }
    );

    (* MatchProduct: matched, id_fst, id_snd, body *)
    (
      Match (MatchProduct { matched = mkgid 3; type_fst = int; type_snd = int; id_fst = mkgid 7; id_snd = mkgid 7; body = sgvar 7 }),
      Match (MatchProduct { matched = mkgid 0; type_fst = int; type_snd = int; id_fst = mkgid 1; id_snd = mkgid 1; body = sgvar 1 })
    );

    (* MatchTuple *)
    (
      Match (MatchTuple { matched = mkgid 8; binders = [ (mkgid 6, int); (mkid "y", int); (mkgid 4, int) ]; body = sgvar 4 }),
      Match (MatchTuple { matched = mkgid 0; binders = [ (mkgid 1, int); (mkid "y", int); (mkgid 2, int) ]; body = sgvar 2 })
    );

    (* MatchList: matched, head, tail, when_cons, when_nil *)
    (
      Match (MatchList { matched = mkgid 9; element_type = int; when_cons = (mkgid 5, mkgid 6, sgvar 6); when_nil = sgvar 9 }),
      Match (MatchList { matched = mkgid 0; element_type = int; when_cons = (mkgid 1, mkgid 2, sgvar 2); when_nil = sgvar 0 })
    );

    (* MatchSum: matched, then each side's binder and clause *)
    (
      Match (MatchSum { matched = mkgid 4; left_type = int; right_type = int; when_left = (mkgid 8, sgvar 8); when_right = (mkgid 2, sgvar 4) }),
      Match (MatchSum { matched = mkgid 0; left_type = int; right_type = int; when_left = (mkgid 1, sgvar 1); when_right = (mkgid 2, sgvar 0) })
    );

    (* MatchBool *)
    (
      Match (MatchBool { condition = mkgid 3; when_true = sgvar 5; when_false = sgvar 3 }),
      Match (MatchBool { condition = mkgid 0; when_true = sgvar 1; when_false = sgvar 0 })
    );

    (* MatchEnum: cases are visited in key order, whatever the order of the association list *)
    (
      Match (MatchEnum { matched = mkgid 7; matched_type = mkid "E"; cases = Ast.Identifier.Map.of_alist_exn [ (mkid "B", sgvar 2); (mkid "A", sgvar 5) ] }),
      Match (MatchEnum { matched = mkgid 0; matched_type = mkid "E"; cases = Ast.Identifier.Map.of_alist_exn [ (mkid "B", sgvar 2); (mkid "A", sgvar 1) ] })
    );

    (* MatchVariant: a generated binder shared by two cases gets the same number in both *)
    (
      Match (MatchVariant {
          matched      = mkgid 7;
          matched_type = mkid "U";
          cases        = Ast.Identifier.Map.of_alist_exn [
              (mkid "B", ([ mkgid 4 ], sgvar 4));
              (mkid "A", ([ mkgid 4; mkgid 9 ], sgvar 9));
            ]
        }),
      Match (MatchVariant {
          matched      = mkgid 0;
          matched_type = mkid "U";
          cases        = Ast.Identifier.Map.of_alist_exn [
              (mkid "B", ([ mkgid 1 ], sgvar 1));
              (mkid "A", ([ mkgid 1; mkgid 2 ], sgvar 2));
            ]
        })
    );

    (* DestructureRecord: binders, destructured record, body; field identifiers are left alone *)
    (
      DestructureRecord {
        record_type_identifier = mkid "R";
        field_identifiers      = [ mkid "a"; mkid "b" ];
        binders                = [ mkgid 6; mkid "b" ];
        destructured_record    = sgvar 3;
        body                   = sgvar 6;
      },
      DestructureRecord {
        record_type_identifier = mkid "R";
        field_identifiers      = [ mkid "a"; mkid "b" ];
        binders                = [ mkgid 0; mkid "b" ];
        destructured_record    = sgvar 1;
        body                   = sgvar 0;
      }
    );

    (* Seq *)
    (
      Seq (sgvar 4, sgvar 2),
      Seq (sgvar 0, sgvar 1)
    );

    (* WriteRegister: the written value is renamed, the register is not *)
    (
      WriteRegister { register_identifier = mkid "r"; written_value = mkgid 5 },
      WriteRegister { register_identifier = mkid "r"; written_value = mkgid 0 }
    );

    (* AssignVariable *)
    (
      AssignVariable { variable_identifier = mkgid 5; assigned_value = sgvar 8 },
      AssignVariable { variable_identifier = mkgid 0; assigned_value = sgvar 1 }
    );

    (* Call: arguments are renamed, a Sail-named function is not *)
    (
      Call (mkid "f", [ gvar 3; var "x"; gvar 1 ]),
      Call (mkid "f", [ gvar 0; var "x"; gvar 1 ])
    );

    (* Cast and Located keep their wrapper *)
    (
      Cast (sgvar 3, int),
      Cast (sgvar 0, int)
    );
    (
      Located (Shared.dummy_location, sgvar 3),
      Located (Shared.dummy_location, sgvar 0)
    );

    (* Specialize: rebinds and body are renamed; equalities and facts are left alone *)
    (
      Specialize {
        equalities  = [ (mkid "kid__n", Z.of_int 4) ];
        facts       = [];
        rebinds     = [ (mkgid 4, int) ];
        result_type = int;
        body        = sgvar 4;
      },
      Specialize {
        equalities  = [ (mkid "kid__n", Z.of_int 4) ];
        facts       = [];
        rebinds     = [ (mkgid 0, int) ];
        result_type = int;
        body        = sgvar 0;
      }
    );

    (* Nested: numbering continues across the whole statement *)
    (
      Let {
        binder                 = mkgid 10;
        binding_statement_type = int;
        binding_statement      = sgvar 20;
        body_statement         = Seq (sgvar 30, Let { binder = mkgid 20; binding_statement_type = int; binding_statement = sgvar 10; body_statement = sgvar 40 });
      },
      Let {
        binder                 = mkgid 0;
        binding_statement_type = int;
        binding_statement      = sgvar 1;
        body_statement         = Seq (sgvar 2, Let { binder = mkgid 1; binding_statement_type = int; binding_statement = sgvar 0; body_statement = sgvar 3 });
      }
    );
  ]


let label_of_statement (statement : Ast.Statement.t) : string =
  Printf.sprintf "normalizing %s" (FExpr.to_string @@ Ast.Statement.to_fexpr statement)


let assert_equal_statements (expected : Ast.Statement.t) (actual : Ast.Statement.t) : unit =
  assert_equal
    ~cmp:Ast.Statement.equal
    ~printer:(Fn.compose FExpr.to_string Ast.Statement.to_fexpr)
    expected
    actual


let test_normalize_statements =
  let test (statement, expected) =
    label_of_statement statement >:: fun _ -> begin
        assert_equal_statements expected (Normalize.normalize_statement statement)
      end
  in
  "statements" >::: List.map ~f:test statement_cases


let test_normalization_is_idempotent =
  let test (statement, _expected) =
    label_of_statement statement >:: fun _ -> begin
        let once  = Normalize.normalize_statement statement
        in
        let twice = Normalize.normalize_statement once
        in
        assert_equal_statements once twice
      end
  in
  "idempotence" >::: List.map ~f:test statement_cases


let test_suite =
  "normalization" >::: [
    test_normalize_expressions;
    test_normalize_statements;
    test_normalization_is_idempotent;
  ]

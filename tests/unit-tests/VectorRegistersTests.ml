open Base
open OUnit2

module VectorRegisters = Sail_katamaran_rewrites.VectorRegisters


(*
   Each test runs Sail definitions through Sail's type checker, VectorRegisters.rewrite and Sail's
   recheck_defs, and compares the definitions with the expected ones (see RewriteTesting).

   A register whose type is a vector, vector(3, bits(8)), becomes one register per element,
   cfgs__0 to cfgs__2. A read or write with an index known at compile time goes to the element's
   register; one with an index known only at run time calls cfgs__read or cfgs__write, which compare
   the index with each element's.
*)

let prelude : string list = [
  {| default Order dec |};
  {| type bits('n) = bitvector('n) |};
  {| val plain_vector_access : forall 'n 'm ('a : Type), 0 <= 'm < 'n. (vector('n, 'a), int('m)) -> 'a |};
  {| val plain_vector_update : forall 'n 'm ('a : Type), 0 <= 'm < 'n. (vector('n, 'a), int('m), 'a) -> vector('n, 'a) |};
  {| val vector_init : forall 'n ('a : Type), 'n >= 0. (int('n), 'a) -> vector('n, 'a) |};
  {| val undefined_vector : forall 'n ('a : Type), 'n >= 0. (int('n), 'a) -> vector('n, 'a) |};
  {| val undefined_bitvector : forall 'n. int('n) -> bits('n) |};
  {| val or_vec : forall 'n. (bits('n), bits('n)) -> bits('n) |};
  {| val eq_int : (int, int) -> bool |};
  {| val internal_pick : forall ('a : Type). list('a) -> 'a |};
  {| overload operator == = { eq_int } |};
]

(* The rewrite with (split-vector-registers) on, as the tests of the split need *)
let split_enabled
    (context     : Libsail.Initial_check.ctx       )
    (effect_info : Libsail.Effects.side_effect_info)
    (env         : Libsail.Type_check.Env.t        )
    (ast         : Libsail.Type_check.typed_ast    ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  let saved = Configuration.(get split_vector_registers)
  in
  Configuration.(set split_vector_registers) true;
  Exn.protect ~finally:(fun () -> Configuration.(set split_vector_registers) saved) ~f:(fun () ->
      VectorRegisters.rewrite context effect_info env ast)

let rewrites = [ ("split_vector_registers", split_enabled) ]

(* The definitions that replace register cfgs : vector(3, bits(8)) *)
let split_cfgs : string list = [
  {| register cfgs__0 : bits(8) |};
  {| register cfgs__1 : bits(8) |};
  {| register cfgs__2 : bits(8) |};
  {| val cfgs__read : range(0, 2) -> bits(8) |};
  {| function cfgs__read(i) = if i == 0 then cfgs__0 else if i == 1 then cfgs__1 else cfgs__2 |};
  {| val cfgs__write : (range(0, 2), bits(8)) -> unit |};
  {| function cfgs__write(i, v) = if i == 0 then cfgs__0 = v else if i == 1 then cfgs__1 = v else cfgs__2 = v |};
]

let cfgs : string = {| register cfgs : vector(3, bits(8)) |}

(* The register cfgs and the function f become split_cfgs and the expected f *)
let test (name : string) ~(signature : string) ~(source : string) ~(expected : string) : test =
  name >:: fun _ ->
    RewriteTesting.assert_definitions_rewritten rewrites ~prelude
      ~source:  [ cfgs; signature; source ]
      ~expected:(split_cfgs @ [ signature; expected ])

(* The rewrite leaves the definitions as they are *)
let test_unchanged (name : string) (source : string list) : test =
  name >:: fun _ -> RewriteTesting.assert_definitions_rewritten rewrites ~prelude ~source ~expected:source


(*
   The definitions that replace a register are parsed from strings, so Sail gives them locations in none
   of the model's files. The rewrite makes them generated from the register's declaration instead,
   which the source map can link: the definitions, and every expression of their bodies.
*)
let test_locations : test =
  "locations generated from the register's declaration" >:: fun _ ->
    Libsail.Parmap.toplevel_handler @@ fun () ->
      let prelude_length = List.length (fst (RewriteTesting.type_check prelude)).defs
      in
      let ast, env, context = RewriteTesting.type_check_with_context (prelude @ [ cfgs ])
      in
      let register_location : Libsail.Parse_ast.l =
        match List.drop ast.defs prelude_length with
        | [ Libsail.Ast.DEF_aux (_, annotation) ] -> annotation.loc
        | definitions -> assert_failure (Printf.sprintf "expected the register only, got %d definitions" (List.length definitions))
      in
      let ast, _ =
        RewriteTesting.run_rewrites ~context
          (Libsail.Rewrites.instantiate_rewrites [ ("attach_effects", []) ] @ rewrites @ Libsail.Rewrites.instantiate_rewrites [ ("recheck_defs", []) ])
          ast env
      in
      let expected : string = StringOf.Sail.location_full (Libsail.Parse_ast.Generated register_location)
      in
      let split_definitions = List.drop ast.defs prelude_length
      in
      assert_equal ~printer:Int.to_string (List.length split_cfgs) (List.length split_definitions);
      List.iter split_definitions ~f:(fun (Libsail.Ast.DEF_aux (_, annotation)) ->
          assert_equal ~printer:Fn.id ~msg:"location of a definition" expected (StringOf.Sail.location_full annotation.loc));
      let expression_locations : Libsail.Parse_ast.l list ref = ref []
      in
      let _ : Libsail.Type_check.tannot Libsail.Ast.exp =
        Libsail.Rewriter.fold_exp
          {
            Libsail.Rewriter.id_exp_alg with
            e_aux = (fun (expression, ((location, _) as annotation)) -> expression_locations := location :: !expression_locations; Libsail.Ast.E_aux (expression, annotation))
          }
          (RewriteTesting.body_of "cfgs__read" ast)
      in
      assert_bool "the body has expressions" (not (List.is_empty !expression_locations));
      List.iter !expression_locations ~f:(fun location ->
          assert_equal ~printer:Fn.id ~msg:"location of an expression" expected (StringOf.Sail.location_full location))


let test_suite =
  "vector registers" >::: [
    "split" >::: [
      test "a read with a literal index"
        ~signature:{| val f : unit -> bits(8) |}
        ~source:   {| function f() = plain_vector_access(cfgs, 1) |}
        ~expected: {| function f() = cfgs__1 |};

      test "a read with an index that the type checker knows"
        ~signature:{| val f : unit -> bits(8) |}
        ~source:   {| function f() = { let j : int(2) = 2; plain_vector_access(cfgs, j) } |}
        ~expected: {| function f() = { let j : int(2) = 2; cfgs__2 } |};

      test "a read with an index known at run time"
        ~signature:{| val f : range(0, 2) -> bits(8) |}
        ~source:   {| function f(i) = plain_vector_access(cfgs, i) |}
        ~expected: {| function f(i) = cfgs__read(i) |};

      test "a write with a literal index"
        ~signature:{| val f : bits(8) -> unit |}
        ~source:   {| function f(v) = cfgs = plain_vector_update(cfgs, 0, v) |}
        ~expected: {| function f(v) = cfgs__0 = v |};

      test "a write with an index known at run time"
        ~signature:{| val f : (range(0, 2), bits(8)) -> unit |}
        ~source:   {| function f(i, v) = cfgs = plain_vector_update(cfgs, i, v) |}
        ~expected: {| function f(i, v) = cfgs__write(i, v) |};

      test "a write of a value that reads the register"
        ~signature:{| val f : (range(0, 2), bits(8)) -> unit |}
        ~source:   {| function f(i, v) = cfgs = plain_vector_update(cfgs, i, or_vec(plain_vector_access(cfgs, i), v)) |}
        ~expected: {| function f(i, v) = cfgs__write(i, or_vec(cfgs__read(i), v)) |};

      (* as in Sail's generated initialize_registers; the element's value is computed once, as undefined_vector computes it once *)
      test "an assignment of an undefined vector"
        ~signature:{| val f : unit -> unit |}
        ~source:   {| function f() = cfgs = undefined_vector(3, undefined_bitvector(8)) |}
        ~expected: {| function f() = let element = undefined_bitvector(8) in { cfgs__0 = element; cfgs__1 = element; cfgs__2 = element } |};

      (* the element's value is computed once, as vector_init computes it once *)
      test "an assignment of an initialised vector"
        ~signature:{| val f : bits(8) -> unit |}
        ~source:   {| function f(v) = cfgs = vector_init(3, or_vec(v, 0x01)) |}
        ~expected: {| function f(v) = let element = or_vec(v, 0x01) in { cfgs__0 = element; cfgs__1 = element; cfgs__2 = element } |};

      (* a let binding of the name element would match the enum's constructor instead of binding the value *)
      "an assignment of an initialised vector, with element taken" >:: (fun _ ->
          let kind = {| enum Kind = { element, group } |}
          and signature = {| val f : bits(8) -> unit |}
          in
          RewriteTesting.assert_definitions_rewritten rewrites ~prelude
            ~source:  [ kind; cfgs; signature; {| function f(v) = cfgs = vector_init(3, v) |} ]
            ~expected:(kind :: split_cfgs @ [ signature; {| function f(v) = let element_1 = v in { cfgs__0 = element_1; cfgs__1 = element_1; cfgs__2 = element_1 } |} ]));

      "an initial value" >:: (fun _ ->
          RewriteTesting.assert_definitions_rewritten rewrites ~prelude
            ~source:  [ {| register cfgs : vector(2, bits(8)) = vector_init(2, 0xFF) |} ]
            ~expected:[
              {| register cfgs__0 : bits(8) = 0xFF |};
              {| register cfgs__1 : bits(8) = 0xFF |};
              {| val cfgs__read : range(0, 1) -> bits(8) |};
              {| function cfgs__read(i) = if i == 0 then cfgs__0 else cfgs__1 |};
              {| val cfgs__write : (range(0, 1), bits(8)) -> unit |};
              {| function cfgs__write(i, v) = if i == 0 then cfgs__0 = v else cfgs__1 = v |};
            ]);

      (* the element type is the one the synonym stands for, which Sail stores with its own synonyms expanded *)
      "a register whose type is a synonym" >:: (fun _ ->
          RewriteTesting.assert_definitions_rewritten rewrites ~prelude
            ~source:  [ {| type entries = vector(2, bits(8)) |}; {| register cfgs : entries |} ]
            ~expected:[
              {| type entries = vector(2, bits(8)) |};
              {| register cfgs__0 : bitvector(8) |};
              {| register cfgs__1 : bitvector(8) |};
              {| val cfgs__read : range(0, 1) -> bits(8) |};
              {| function cfgs__read(i) = if i == 0 then cfgs__0 else cfgs__1 |};
              {| val cfgs__write : (range(0, 1), bits(8)) -> unit |};
              {| function cfgs__write(i, v) = if i == 0 then cfgs__0 = v else cfgs__1 = v |};
            ]);

      (* a register of one element: the index can only be 0 *)
      "a register of one element" >:: (fun _ ->
          RewriteTesting.assert_definitions_rewritten rewrites ~prelude
            ~source:  [ {| register one : vector(1, bits(8)) |} ]
            ~expected:[
              {| register one__0 : bits(8) |};
              {| val one__read : range(0, 0) -> bits(8) |};
              {| function one__read(i) = one__0 |};
              {| val one__write : (range(0, 0), bits(8)) -> unit |};
              {| function one__write(i, v) = one__0 = v |};
            ]);
    ];

    "left as they are" >::: [
      (* the split is opt-in: without (split-vector-registers), a vector register stays whole *)
      "without the setting" >:: (fun _ ->
          let source = [ cfgs; {| val f : unit -> bits(8) |}; {| function f() = plain_vector_access(cfgs, 1) |} ]
          in
          RewriteTesting.with_setting Configuration.split_vector_registers false (fun () ->
              RewriteTesting.assert_definitions_rewritten [ ("split_vector_registers", VectorRegisters.rewrite) ] ~prelude ~source ~expected:source));

      (* the vector itself is a value, which muSail cannot represent as element registers *)
      test_unchanged "a register used as a whole" [
        cfgs;
        {| val f : unit -> vector(3, bits(8)) |};
        {| function f() = cfgs |};
      ];

      (* another use of the register as a whole leaves all its uses as they are *)
      test_unchanged "a register used as a whole and indexed" [
        cfgs;
        {| val f : unit -> vector(3, bits(8)) |};
        {| function f() = cfgs |};
        {| val g : unit -> bits(8) |};
        {| function g() = plain_vector_access(cfgs, 1) |};
      ];

      test_unchanged "an initial value that is not one value for every element" [
        {| val make : unit -> vector(3, bits(8)) |};
        {| register cfgs : vector(3, bits(8)) = make() |};
      ];

      test_unchanged "an element's name is taken" [
        cfgs;
        {| register cfgs__1 : bits(8) |};
      ];

      test_unchanged "a bitvector register" [
        {| register r : bits(8) |};
        {| val f : unit -> bits(8) |};
        {| function f() = r |};
      ];

      (* the translation leaves out an excluded register; its reads and writes are not translated either *)
      "an excluded register" >:: (fun _ ->
          let source = [ cfgs; {| val f : unit -> bits(8) |}; {| function f() = plain_vector_access(cfgs, 1) |} ]
          in
          RewriteTesting.with_setting Configuration.excluded_registers (Set.of_list (module String) [ "cfgs" ]) (fun () ->
              RewriteTesting.assert_definitions_rewritten rewrites ~prelude ~source ~expected:source));
    ];

    test_locations;
  ]

open Base
open OUnit2


module Stm = Microsail.Ast.Stm
module Counts = Microsail.SourceMap.LocationCoverage.Counts


let leaf (message : string) : Stm.t =
  Stm.Hole { message }


let sequence (left : Stm.t) (right : Stm.t) : Stm.t =
  Stm.Sequence { left; right; discarded_type = None }


let located (location : Libsail.Parse_ast.l) (statement : Stm.t) : Stm.t =
  Stm.Located { location; statement }


let check
    (fixture   : SourceLocationTests.fixture)
    (expected  : Counts.t                   )
    (statement : Stm.t                      ) : unit
  =
  assert_equal
    ~printer:Counts.to_string
    ~cmp:Counts.equal
    expected
    (Microsail.SourceMap.LocationCoverage.of_statement fixture.paths statement)


let test_of_statement =
  let test (description : string) (body : SourceLocationTests.fixture -> unit) : test =
    description >:: fun _ -> SourceLocationTests.with_fixture body
  in
  "of_statement" >::: [
    test "no Located" begin fun fixture ->
      check fixture { Counts.zero with statements = 3; none = 3 } (sequence (leaf "a") (leaf "b"))
    end;

    test "Located itself is not counted" begin fun fixture ->
      check fixture { Counts.zero with statements = 1; own = 1; range = 1 } (located (SourceLocationTests.sample_range fixture.model_file) (leaf "a"))
    end;

    test "statements inside inherit the location" begin fun fixture ->
      let statement = located (SourceLocationTests.sample_range fixture.model_file) (sequence (leaf "a") (leaf "b"))
      in
      check fixture { Counts.zero with statements = 3; own = 1; range = 3 } statement
    end;

    test "the innermost known location counts" begin fun fixture ->
      let range = SourceLocationTests.sample_range fixture.model_file
      in
      let statement =
        located range @@ sequence
          (located (Libsail.Parse_ast.Generated range) (leaf "generated"))
          (located Libsail.Parse_ast.Unknown (sequence (leaf "unknown 1") (leaf "unknown 2")))
      in
      check fixture { Counts.zero with statements = 5; own = 3; range = 4; generated = 1 } statement
    end;

    test "an unknown location inherits the known one around it" begin fun fixture ->
      let statement = located (Libsail.Parse_ast.Generated (SourceLocationTests.sample_range fixture.model_file)) (located Libsail.Parse_ast.Unknown (leaf "a"))
      in
      check fixture { Counts.zero with statements = 1; own = 1; generated = 1 } statement
    end;

    test "unknown with no known location around it" begin fun fixture ->
      let statement = located Libsail.Parse_ast.Unknown (sequence (leaf "a") (located Libsail.Parse_ast.Unknown (leaf "b")))
      in
      check fixture { Counts.zero with statements = 3; own = 2; unknown = 3 } statement
    end;

    test "a statement outside any Located next to one inside" begin fun fixture ->
      let statement = sequence (leaf "none") (located (SourceLocationTests.sample_range fixture.model_file) (leaf "range"))
      in
      check fixture { Counts.zero with statements = 3; own = 1; range = 1; none = 2 } statement
    end;
  ]


let test_suite =
  "location coverage" >::: [
    test_of_statement;
  ]

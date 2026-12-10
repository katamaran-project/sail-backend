open Base
open OUnit2


(*
   A model with one file, model/model.sail, and a library file lib/vector.sail, in a fresh
   temporary directory. Sail's file handles need real files.
*)
type fixture = {
  paths        : SourcePaths.t;
  model_file   : Libsail.Sail_file.handle;
  other_file   : Libsail.Sail_file.handle;
  library_file : Libsail.Sail_file.handle;
}


let with_fixture (f : fixture -> unit) : unit =
  let directory = Stdlib.Filename.temp_dir "source-location" ""
  in
  let in_directory (relative : string) : string =
    Stdlib.Filename.concat directory relative
  in
  let make_file (relative : string) : string =
    let path = in_directory relative
    in
    Stdio.Out_channel.write_all path ~data:"default Order dec\n";
    path
  in
  let mkdir (relative : string) : unit =
    Stdlib.Sys.mkdir (in_directory relative) 0o755
  in
  mkdir "model";
  mkdir "lib";
  let model_path   = make_file "model/model.sail"
  and other_path   = make_file "model/other.sail"
  and library_path = make_file "lib/vector.sail"
  in
  let open_file (path : string) : Libsail.Sail_file.handle =
    Libsail.Sail_file.open_file (Libsail.Sail_file.Path.actual path)
  in
  let paths =
    SourcePaths.make
      ~current_directory:directory
      ~library_directories:[ in_directory "lib" ]
      [ model_path; other_path; library_path ]
  in
  Exn.protect
    ~f:(fun () -> f {
        paths;
        model_file   = open_file model_path;
        other_file   = open_file other_path;
        library_file = open_file library_path;
      })
    ~finally:(fun () -> ignore (Stdlib.Sys.command (Printf.sprintf "rm -rf %s" (Stdlib.Filename.quote directory)) : int))


(* A position on a line that starts at byte line_start of the file *)
let position
    (handle     : Libsail.Sail_file.handle)
    ~(line       : int                     )
    ~(line_start : int                     )
    ~(column     : int                     ) : Libsail.Sail_file.position
  =
  { pos_fname = handle; pos_lnum = line; pos_bol = line_start; pos_cnum = line_start + column }


let sail_range
    (start : Libsail.Sail_file.position)
    (stop  : Libsail.Sail_file.position) : Libsail.Parse_ast.l
  =
  Libsail.Parse_ast.Range (start, stop)


(* A range in a file from line 3, column 4 to line 5, column 1 *)
let sample_range (handle : Libsail.Sail_file.handle) : Libsail.Parse_ast.l =
  sail_range
    (position handle ~line:3 ~line_start:40 ~column:4)
    (position handle ~line:5 ~line_start:80 ~column:1)


let expected_range
    ?(library : bool = false)
    (file     : string      ) : SourceLocation.Range.t
  =
  {
    file;
    library;
    start = { line = 3; column = 4 };
    stop  = { line = 5; column = 1 };
  }


let check
    (fixture  : fixture             )
    (expected : SourceLocation.t    )
    (location : Libsail.Parse_ast.l) : unit
  =
  assert_equal
    ~printer:SourceLocation.to_string
    ~cmp:SourceLocation.equal
    expected
    (SourceLocation.of_sail fixture.paths location)


let test_of_sail =
  let test (description : string) (body : fixture -> unit) : test =
    description >:: fun _ -> with_fixture body
  in
  "of_sail" >::: [
    test "unknown" begin fun fixture ->
      check fixture Unknown Libsail.Parse_ast.Unknown
    end;

    test "range in a model file" begin fun fixture ->
      check fixture (Range (expected_range "model.sail")) (sample_range fixture.model_file)
    end;

    test "range on one line" begin fun fixture ->
      let location =
        sail_range
          (position fixture.model_file ~line:7 ~line_start:100 ~column:0)
          (position fixture.model_file ~line:7 ~line_start:100 ~column:12)
      and expected : SourceLocation.Range.t =
        { file = "model.sail"; library = false; start = { line = 7; column = 0 }; stop = { line = 7; column = 12 } }
      in
      check fixture (Range expected) location
    end;

    test "range in a library file" begin fun fixture ->
      check fixture (Range (expected_range ~library:true "<vector.sail>")) (sample_range fixture.library_file)
    end;

    test "range in Sail's virtual file EMPTY" begin fun fixture ->
      check fixture Unknown (sample_range Libsail.Sail_file.dummy)
    end;

    test "range whose ends are in different files" begin fun fixture ->
      let location =
        sail_range
          (position fixture.model_file ~line:3 ~line_start:40 ~column:4)
          (position fixture.other_file ~line:5 ~line_start:80 ~column:1)
      in
      check fixture Unknown location
    end;

    test "range whose end is before its start" begin fun fixture ->
      let location =
        sail_range
          (position fixture.model_file ~line:5 ~line_start:80 ~column:1)
          (position fixture.model_file ~line:3 ~line_start:40 ~column:4)
      in
      check fixture Unknown location
    end;

    test "empty range" begin fun fixture ->
      let location =
        sail_range
          (position fixture.model_file ~line:3 ~line_start:40 ~column:4)
          (position fixture.model_file ~line:3 ~line_start:40 ~column:4)
      and expected : SourceLocation.Range.t =
        { file = "model.sail"; library = false; start = { line = 3; column = 4 }; stop = { line = 3; column = 4 } }
      in
      check fixture (Range expected) location
    end;

    test "unique" begin fun fixture ->
      check fixture (Range (expected_range "model.sail")) (Libsail.Parse_ast.Unique (7, sample_range fixture.model_file))
    end;

    test "hint: the location is the second one" begin fun fixture ->
      let hint = sail_range
          (position fixture.other_file ~line:1 ~line_start:0 ~column:0)
          (position fixture.other_file ~line:1 ~line_start:0 ~column:3)
      in
      check fixture (Range (expected_range "model.sail")) (Libsail.Parse_ast.Hint ("derived from here", hint, sample_range fixture.model_file))
    end;

    test "generated" begin fun fixture ->
      check fixture (Generated (expected_range "model.sail")) (Libsail.Parse_ast.Generated (sample_range fixture.model_file))
    end;

    test "generated inside generated" begin fun fixture ->
      check fixture (Generated (expected_range "model.sail")) (Libsail.Parse_ast.Generated (Libsail.Parse_ast.Generated (sample_range fixture.model_file)))
    end;

    test "generated inside unique" begin fun fixture ->
      check fixture (Generated (expected_range "model.sail")) (Libsail.Parse_ast.Unique (1, Libsail.Parse_ast.Generated (sample_range fixture.model_file)))
    end;

    test "unique inside generated" begin fun fixture ->
      check fixture (Generated (expected_range "model.sail")) (Libsail.Parse_ast.Generated (Libsail.Parse_ast.Unique (1, sample_range fixture.model_file)))
    end;

    test "generated from unknown" begin fun fixture ->
      check fixture Unknown (Libsail.Parse_ast.Generated Libsail.Parse_ast.Unknown)
    end;

    test "generated from Sail's virtual file EMPTY" begin fun fixture ->
      check fixture Unknown (Libsail.Parse_ast.Generated (sample_range Libsail.Sail_file.dummy))
    end;
  ]


(*
   The conventions against Sail's own parser: the text of a file between the converted start and stop
   is exactly the definition, also on a line with a multi-byte character before it (columns in bytes)
*)
let test_of_parsed_definition =
  "of_sail on a parsed definition" >:: fun _ -> begin
      let directory = Stdlib.Filename.temp_dir "source-location" ""
      in
      let path = Stdlib.Filename.concat directory "model.sail"
      and definition_text = "type byte = int"
      in
      let contents = Printf.sprintf "default Order dec\n\n/* é, ü */ %s\n" definition_text
      in
      Stdio.Out_channel.write_all path ~data:contents;
      let sail_path = Libsail.Sail_file.Path.actual path
      in
      let _comments, parsed_definitions = Libsail.Initial_check.parse_file sail_path
      in
      let ast, _context =
        Libsail.Initial_check.process_ast Libsail.Initial_check.initial_ctx (Libsail.Parse_ast.Defs [ (Some sail_path, parsed_definitions) ])
      in
      let paths = SourcePaths.make ~current_directory:directory ~library_directories:[] [ path ]
      in
      (* the location of the type definition; Sail adds other definitions of its own *)
      let type_definition_locations : Libsail.Parse_ast.l list =
        List.filter_map ast.defs ~f:(fun (Libsail.Ast.DEF_aux (definition, annotation)) ->
            match definition with
            | DEF_type _               -> Some annotation.loc
            | DEF_let _                -> None
            | DEF_fundef _             -> None
            | DEF_constraint _         -> None
            | DEF_val _                -> None
            | DEF_register _           -> None
            | DEF_internal_mutrec _    -> None
            | DEF_impl _               -> None
            | DEF_mapdef _             -> None
            | DEF_outcome (_, _)       -> None
            | DEF_scattered _          -> None
            | DEF_measure (_, _, _)    -> None
            | DEF_loop_measures (_, _) -> None
            | DEF_instantiation (_, _) -> None
            | DEF_overload (_, _)      -> None
            | DEF_fixity (_, _, _)     -> None
            | DEF_default _            -> None
            | DEF_pragma (_, _)        -> None
          )
      in
      let location =
        match type_definition_locations with
        | [ location ] -> location
        | locations    -> assert_failure (Printf.sprintf "expected one type definition, got %d" (List.length locations))
      in
      match SourceLocation.of_sail paths location with
      | Range range -> begin
          let lines = Array.of_list @@ String.split contents ~on:'\n'
          in
          let line_text = lines.(range.start.line - 1)
          in
          assert_equal ~printer:Fn.id "model.sail" range.file;
          assert_equal ~printer:Int.to_string range.start.line range.stop.line;
          assert_equal
            ~printer:Fn.id
            definition_text
            (String.sub line_text ~pos:range.start.column ~len:(range.stop.column - range.start.column))
        end
      | Generated _ -> assert_failure "expected a range, got a generated location"
      | Unknown     -> assert_failure "expected a range, got an unknown location"
    end


let test_equal =
  let range : SourceLocation.Range.t = expected_range "model.sail"
  in
  let other_range : SourceLocation.Range.t = { range with stop = { line = 5; column = 2 } }
  in
  let locations : SourceLocation.t list = [ Range range; Range other_range; Generated range; Unknown ]
  in
  "equal" >:: fun _ -> begin
      List.iteri locations ~f:(fun index_1 location_1 ->
          List.iteri locations ~f:(fun index_2 location_2 ->
              assert_equal
                ~msg:(Printf.sprintf "%s and %s" (SourceLocation.to_string location_1) (SourceLocation.to_string location_2))
                (Int.equal index_1 index_2)
                (SourceLocation.equal location_1 location_2)
            )
        )
    end


let test_position_compare =
  let compare (line_1, column_1) (line_2, column_2) : int =
    SourceLocation.Position.compare { line = line_1; column = column_1 } { line = line_2; column = column_2 }
  in
  "Position.compare" >:: fun _ -> begin
      assert_equal ~printer:Int.to_string 0 (compare (2, 3) (2, 3));
      assert_bool "earlier line, later column" (compare (1, 9) (2, 0) < 0);
      assert_bool "same line, later column" (compare (2, 4) (2, 3) > 0);
    end


let test_suite =
  "source location" >::: [
    test_of_sail;
    test_of_parsed_definition;
    test_equal;
    test_position_compare;
  ]

open Base
open OUnit2
open Microsail


module SpannedText     = Document.SpannedText
module Span            = Document.Span
module AdditionalFiles = Templates.AdditionalFiles
module Writer          = SourceMap.Writer


(*
   The source map, from the spans of a rendered document to the JSON file: texts with spans put
   together (Document.SpannedText), the files of templates and of preserve-file-structure, and
   the writer. The end-to-end test checks the map against the real text of the files it names.
*)

let span (origin : 'origin) (start : int * int) (stop : int * int) : 'origin Span.t =
  { origin; start = { line = fst start; column = snd start }; stop = { line = fst stop; column = snd stop } }

let spans_to_string (spans : int Span.t list) : string =
  String.concat ~sep:"; " @@ List.map spans ~f:(Span.to_string Int.to_string)


let test_spanned_text =
  let text (text : string) (spans : int Span.t list) : int SpannedText.t = { text; spans }
  in
  let check (expected : int SpannedText.t) (actual : int SpannedText.t) : unit =
    assert_equal ~printer:Fn.id ~msg:"text" expected.text actual.text;
    assert_equal ~printer:spans_to_string ~cmp:(List.equal (Span.equal Int.equal)) ~msg:"spans" expected.spans actual.spans
  in
  "SpannedText" >::: [
    "end_position: line breaks and the bytes of the last line" >:: (fun _ ->
        let to_string (position : Span.Position.t) = Span.Position.to_string position
        in
        assert_equal ~printer:to_string { line = 0; column = 0 } (SpannedText.end_position "");
        assert_equal ~printer:to_string { line = 0; column = 3 } (SpannedText.end_position "abc");
        assert_equal ~printer:to_string { line = 2; column = 0 } (SpannedText.end_position "a\nb\n");
        assert_equal ~printer:to_string { line = 1; column = 3 } (SpannedText.end_position "a\né!"));

    "a text after a line break: its spans move down" >:: (fun _ ->
        check
          (text "line\nf x" [ span 1 (1, 0) (1, 3) ])
          (SpannedText.concat [ SpannedText.of_string "line\n"; text "f x" [ span 1 (0, 0) (0, 3) ] ]));

    "a text in the middle of a line: its first line moves right, its other lines keep their columns" >:: (fun _ ->
        check
          (text "let y := f\n  x in" [ span 1 (0, 9) (1, 3); span 2 (1, 2) (1, 3) ])
          (SpannedText.concat [
              SpannedText.of_string "let y := ";
              text "f\n  x" [ span 1 (0, 0) (1, 3); span 2 (1, 2) (1, 3) ];
              SpannedText.of_string " in";
            ]));

    "several texts with spans, and empty ones" >:: (fun _ ->
        check
          (text "ab\ncd" [ span 1 (0, 0) (0, 2); span 2 (1, 0) (1, 2) ])
          (SpannedText.concat [
              SpannedText.of_string "";
              text "ab" [ span 1 (0, 0) (0, 2) ];
              SpannedText.of_string "\n";
              SpannedText.of_string "";
              text "cd" [ span 2 (0, 0) (0, 2) ];
            ]));
  ]


(* The text of each span in the file, with Shared.text_of_span *)
let texts_of_spans (output : SourceMap.OutputFile.t) : string list =
  let text = Stdio.In_channel.read_all output.path
  in
  List.map output.spans ~f:(Shared.text_of_span text)


let test_additional_files =
  "preserve-file-structure: the spans of the files written, below their Require lines" >:: fun _ -> begin
      let directory = Stdlib.Filename.temp_dir "source-map-additional-files" ""
      in
      let origin : SourceOrigin.t = Statement Libsail.Parse_ast.Unknown
      in
      let with_span (text : string) (start : int * int) (stop : int * int) : SourceOrigin.t SpannedText.t =
        { text; spans = [ span origin start stop ] }
      in
      AdditionalFiles.reset ();
      AdditionalFiles.current_output_file := Some (Stdlib.Filename.concat directory "base.v");
      AdditionalFiles.record_base_translation ();
      AdditionalFiles.current_output_file := None;
      Exn.protect ~finally:AdditionalFiles.reset ~f:(fun () ->
          AdditionalFiles.pending := [
            {
              directory;
              declarations_library = "machine_decl";
              program_requires     = "(* requires *)";
              declarations         = with_span "(* declarations *)\nInductive Fun := f." (1, 0) (1, 19);
              sail_files_directory = "Machine";
              sail_files           = [ ([ "a" ], with_span "Definition fun_f :=\n  stm_val ty.unit tt." (0, 0) (1, 21)) ];
            }
          ];
          let outputs = AdditionalFiles.write_all ()
          in
          assert_equal ~printer:(String.concat ~sep:", ")
            [ Stdlib.Filename.concat directory "machine_decl.v"; Stdlib.Filename.concat directory "Machine/a.v" ]
            (List.map outputs ~f:(fun (output : SourceMap.OutputFile.t) -> output.path));
          assert_equal ~printer:(String.concat ~sep:" | ")
            [ "Inductive Fun := f."; "Definition fun_f :=\n  stm_val ty.unit tt." ]
            (List.concat_map outputs ~f:texts_of_spans))
    end


(*
   The end-to-end test: a Sail file, translated by hand into a program with a register and a function,
   printed by two templates, and the map of the outputs
*)

let sail_file_contents =
  String.concat ~sep:"\n" [
    "default Order dec";
    "";
    "register flag : bool";
    "";
    "val f : unit -> bool";
    "function f() = flag";
    "";
  ]


(* The definitions of the Sail file, type checked, with the directory it is in *)
let parse_sail_file () : string * Sail.sail_definition list =
  let directory = Stdlib.Filename.temp_dir "source-map" ""
  in
  let path = Stdlib.Filename.concat directory "model.sail"
  in
  Stdio.Out_channel.write_all path ~data:sail_file_contents;
  let sail_path = Libsail.Sail_file.Path.actual path
  in
  let _comments, parsed_definitions = Libsail.Initial_check.parse_file sail_path
  in
  let ast, _ =
    Libsail.Initial_check.process_ast Libsail.Initial_check.initial_ctx (Libsail.Parse_ast.Defs [ (Some sail_path, parsed_definitions) ])
  in
  let definitions, _ = Libsail.Type_check.check_defs Libsail.Type_check.initial_env ast.defs
  in
  (directory, definitions)


let location_of (definition : Sail.sail_definition) : Libsail.Parse_ast.l =
  let Libsail.Ast.DEF_aux (_, annotation) = definition
  in
  annotation.loc


(* The definitions written in the file, without those Sail adds *)
let written_definitions (definitions : Sail.sail_definition list) : Sail.sail_definition list =
  let rec is_written (location : Libsail.Parse_ast.l) : bool =
    match location with
    | Range _               -> true
    | Unique (_, location)  -> is_written location
    | Hint (_, _, location) -> is_written location
    | Generated _           -> false
    | Unknown               -> false
  in
  List.filter definitions ~f:(fun definition -> is_written (location_of definition))


(* Runs f with a source map asked for, and restores the configuration *)
let with_source_map ~(statements : bool) (f : unit -> unit) : unit =
  let original_file       = Configuration.(get source_map)
  and original_statements = Configuration.(get source_map_statements)
  in
  Configuration.(set source_map) (Some "unused.map.json");
  Configuration.(set source_map_statements) statements;
  Exn.protect ~f ~finally:(fun () ->
      Configuration.(set source_map) original_file;
      Configuration.(set source_map_statements) original_statements)


let id = Identifier.mk


(* The map of the program, and the outputs of its templates: base.v and machine.v *)
let translate ~(statements : bool) : Yojson.Safe.t * SourceMap.OutputFile.t list * string =
  let directory, definitions = parse_sail_file ()
  in
  let default_sail, register_sail, val_sail, function_sail =
    match written_definitions definitions with
    | [ default_sail; register_sail; val_sail; function_sail ] -> (default_sail, register_sail, val_sail, function_sail)
    | definitions -> assert_failure (Printf.sprintf "expected four definitions, got %d" (List.length definitions))
  in
  let declaration : Ast.Fun.declaration =
    {
      identifier  = id "f";
      signature   = { parameters = []; hypotheses = []; argument_bounds = [] };
      parameters  = [];
      result_type = Bool;
    }
  in
  (* the body's statements: the function's location, one generated from it, and an unknown one *)
  let body : Ast.Stm.t =
    Located {
      location  = location_of function_sail;
      statement = Sequence {
          left           = Located { location = Generated (location_of function_sail); statement = ReadRegister (id "flag") };
          right          = Located { location = Unknown; statement = ReadRegister (id "flag") };
          discarded_type = None;
        }
    }
  in
  let program : Ast.Program.t =
    {
      type_definitions           = [];
      registers                  = [ (register_sail, { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified }) ];
      value_definitions          = [];
      functions                  = [ (function_sail, { identifier = id "f"; original = function_sail; instances = [ { declaration; body; originals = [ val_sail; function_sail ]; ast_dump = lazy [] } ] }) ];
      declarations               = [ declaration ];
      foreign_functions          = [];
      needs_hypothesis_support   = false;
      specialised_functions      = [];
      polymorphic_argument_types = [];
      (* twice: the map lists a definition once *)
      ignored_definitions        = [ default_sail; default_sail ];
      untranslated_definitions   = [];
    }
  in
  let template (name : string) (contents : string) : string * string =
    let input_file = Stdlib.Filename.concat directory (name ^ ".template.v")
    in
    Stdio.Out_channel.write_all input_file ~data:contents;
    (input_file, Stdlib.Filename.concat directory (name ^ ".v"))
  in
  let base_template    = template "base" "(* the base *)\n(*<\nbase-translation\n>*)\n"
  and machine_template = template "machine" "(*<\nprogram-requires\n>*)\nRequire Import base.\n\n(*<\nprogram-translation\n>*)\n(* end *)\n"
  in
  let translation = new Rocq.Katamaran.katamaran program
  in
  let outputs = ref []
  in
  with_source_map ~statements (fun () ->
      AdditionalFiles.reset ();
      outputs := List.map [ base_template; machine_template ] ~f:(fun (input_file, output_file) -> Templates.process_template translation input_file output_file));
  let paths = SourcePaths.make ~current_directory:directory ~library_directories:[] [ Stdlib.Filename.concat directory "model.sail" ]
  in
  (Writer.to_json ~paths ~statements program !outputs, !outputs, directory)


module J = Yojson.Safe.Util


(* The text of a file between two positions of the map: lines from 1, columns from 0 in bytes, the end exclusive *)
let text_between (contents : string) (start : Yojson.Safe.t) (stop : Yojson.Safe.t) : string =
  let position (json : Yojson.Safe.t) : Span.Position.t =
    { line = J.to_int (J.member "line" json) - 1; column = J.to_int (J.member "column" json) }
  in
  Shared.text_of_span contents { origin = (); start = position start; stop = position stop }


let test_end_to_end =
  "a model through templates to its map" >:: fun _ -> begin
      let map, outputs, directory = translate ~statements:true
      in
      let output_contents =
        List.map outputs ~f:(fun (output : SourceMap.OutputFile.t) -> Stdio.In_channel.read_all output.path)
      in
      let definitions = J.to_list @@ J.member "definitions" map
      in
      (* the definitions: in Sail order, each with its Sail text *)
      let describe (definition : Yojson.Safe.t) : string =
        let name = Option.value ~default:"" @@ J.to_string_option @@ J.member "name" definition
        and kind = J.to_string @@ J.member "kind" definition
        and texts =
          List.map (J.to_list @@ J.member "sail" definition) ~f:(fun (range : Yojson.Safe.t) ->
              assert_equal ~printer:Int.to_string 0 (J.to_int @@ J.member "source" range);
              Printf.sprintf "(%s) %s" (J.to_string @@ J.member "kind" range) (text_between sail_file_contents (J.member "start" range) (J.member "end" range)))
        in
        Printf.sprintf "%s %s: %s" kind name (String.concat ~sep:" + " texts)
      in
      assert_equal ~printer:(String.concat ~sep:"\n")
        [
          "default : (default) default Order dec";
          "register flag: (register) register flag : bool";
          "function f: (val) val f : unit -> bool + (function) function f() = flag";
        ]
        (List.map definitions ~f:describe);
      assert_equal ~printer:Yojson.Safe.to_string (`List [ `Assoc [ ("path", `String "model.sail") ] ]) (J.member "sources" map);
      assert_equal ~printer:Yojson.Safe.to_string (`List [ `Int 0 ]) (J.member "ignored" map);
      assert_equal ~printer:Yojson.Safe.to_string
        (`List (List.map outputs ~f:(fun (output : SourceMap.OutputFile.t) -> `String output.path)))
        (J.member "outputs" map);
      assert_equal ~printer:Yojson.Safe.to_string ~msg:"the model's root" (`String directory) (J.member "root" map);
      (* the spans: each with its text in its output *)
      let describe_span (span : Yojson.Safe.t) : string =
        let output = J.to_int @@ J.member "output" span
        in
        let text = text_between (List.nth_exn output_contents output) (J.member "start" span) (J.member "end" span)
        and role = J.to_string @@ J.member "role" span
        and definition = Option.value_map ~default:"-" ~f:Int.to_string @@ J.to_int_option @@ J.member "definition" span
        and sail =
          match J.member "sail" span with
          | `Null -> ""
          | range -> begin
              let generated = Option.value ~default:false @@ J.to_bool_option @@ J.member "generated" range
              in
              Printf.sprintf " <- %s%s" (if generated then "generated from " else "")
                (text_between sail_file_contents (J.member "start" range) (J.member "end" range))
            end
        in
        Printf.sprintf "%d %s %s: %s%s" output role definition text sail
      in
      assert_equal ~printer:(String.concat ~sep:"\n")
        [
          "0 register 1: | flag : Reg (ty.bool)";
          "1 reference 2: f";
          "1 body 2: Definition fun_f : Stm []\n                       (ty.bool) :=\n  stm_seq (stm_read_register flag)\n          (stm_read_register flag).";
          "1 statement 2: stm_seq (stm_read_register flag)\n        (stm_read_register flag) <- function f() = flag";
          "1 statement 2: stm_read_register flag <- generated from function f() = flag";
          "1 reference 1: flag";
          "1 reference 1: flag";
          "1 reference 2: f";
          "1 reference 2: fun_f";
        ]
        (List.map (J.to_list @@ J.member "spans" map) ~f:describe_span)
    end


let test_without_statements =
  "source-map-statements false: no statement spans, but references" >:: fun _ -> begin
      let map, _, _ = translate ~statements:false
      in
      assert_equal ~printer:(String.concat ~sep:", ")
        [ "register"; "reference"; "body"; "reference"; "reference"; "reference"; "reference" ]
        (List.map (J.to_list @@ J.member "spans" map) ~f:(fun span -> J.to_string @@ J.member "role" span))
    end


(*
   A reference finds the Sail definitions of the instance it names (a monomorph f_8 its own), or those of
   the register, the type or the type of the constructor; a name that the program does not define, or a
   name of another target, finds nothing. The Sail definitions only need to be distinct: the register
   stands for the enum's as well.
*)
let test_reference_targets =
  "references find the definitions of the instance or register they name" >:: fun _ -> begin
      let _, definitions = parse_sail_file ()
      in
      let register_sail, val_sail, function_sail =
        match written_definitions definitions with
        | [ _; register_sail; val_sail; function_sail ] -> (register_sail, val_sail, function_sail)
        | definitions -> assert_failure (Printf.sprintf "expected four definitions, got %d" (List.length definitions))
      in
      let instance (name : string) (originals : Sail.sail_definition list) : Ast.Fun.definition =
        let declaration : Ast.Fun.declaration =
          {
            identifier  = id name;
            signature   = { parameters = []; hypotheses = []; argument_bounds = [] };
            parameters  = [];
            result_type = Bool;
          }
        in
        { declaration; body = Ast.Stm.Expression (Value { typ = Bool; value = Bool true }); originals; ast_dump = lazy [] }
      in
      let instances = [ instance "f_8" [ val_sail ]; instance "f_16" [ function_sail ] ]
      in
      let program : Ast.Program.t =
        {
          type_definitions           = [ (register_sail, Enum { identifier = id "E"; cases = [ id "A"; id "B" ] }) ];
          registers                  = [ (register_sail, { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified }) ];
          value_definitions          = [];
          functions                  = [ (function_sail, { identifier = id "f"; original = function_sail; instances }) ];
          declarations               = List.map instances ~f:(fun (instance : Ast.Fun.definition) -> instance.declaration);
          foreign_functions          = [];
          needs_hypothesis_support   = false;
          specialised_functions      = [];
          polymorphic_argument_types = [];
          ignored_definitions        = [];
          untranslated_definitions   = [];
        }
      in
      let find = Writer.reference_targets program
      in
      let assert_finds (expected : Sail.sail_definition list option) (target : SourceOrigin.Target.t) (name : string) : unit =
        assert_bool name (Option.equal (List.equal SourceOrigin.equal_sail_definition) expected (find target name))
      in
      assert_finds (Some [ val_sail ])      Function "f_8";
      assert_finds (Some [ function_sail ]) Function "f_16";
      assert_finds None                     Function "f";
      assert_finds (Some [ register_sail ]) Register "flag";
      assert_finds None                     Function "flag";
      assert_finds None                     Register "f_8";
      assert_finds (Some [ register_sail ]) Type "E";
      assert_finds (Some [ register_sail ]) Constructor "B";
      assert_finds None                     Type "A";
      assert_finds None                     Constructor "E"
    end


let test_names =
  "names as the Sail code spells them" >:: fun _ -> begin
      let id (id : Libsail.Ast.id_aux) : Libsail.Ast.id = Libsail.Ast.Id_aux (id, Libsail.Parse_ast.Unknown)
      in
      assert_equal ~printer:Fn.id "flag" (SourceMap.Writer.string_of_id @@ id (Id "flag"));
      assert_equal ~printer:Fn.id "operator >_u" (SourceMap.Writer.string_of_id @@ id (Operator ">_u"));
      assert_equal ~printer:Fn.id "and_bool" (SourceMap.Writer.string_of_id @@ id And_bool);
      assert_equal ~printer:Fn.id "or_bool" (SourceMap.Writer.string_of_id @@ id Or_bool)
    end


let test_remove_old_map =
  "the map of an earlier run is removed before the outputs are written" >:: fun _ -> begin
      let file = Stdlib.Filename.temp_file "old" ".map.json"
      and original_file = Configuration.(get source_map)
      in
      Exn.protect ~finally:(fun () -> Configuration.(set source_map) original_file) ~f:(fun () ->
          Configuration.(set source_map) None;
          SourceMap.Writer.remove_if_configured ();
          assert_bool "kept without source-map" (Stdlib.Sys.file_exists file);
          Configuration.(set source_map) (Some file);
          SourceMap.Writer.remove_if_configured ();
          assert_bool "removed" (not @@ Stdlib.Sys.file_exists file);
          (* no map yet: nothing to remove *)
          SourceMap.Writer.remove_if_configured ())
    end


let test_suite =
  "source map" >::: [
    test_remove_old_map;
    test_spanned_text;
    test_additional_files;
    test_end_to_end;
    test_without_statements;
    test_reference_targets;
    test_names;
  ]

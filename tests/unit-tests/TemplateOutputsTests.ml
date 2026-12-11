open Base
open OUnit2
open Microsail

module Outputs = Templates.Outputs


(* A translation of a program without definitions *)
let empty_program () : Ast.Program.t =
  {
    type_definitions           = [];
    registers                  = [];
    value_definitions          = [];
    functions                  = [];
    declarations               = [];
    foreign_functions          = [];
    needs_hypothesis_support   = false;
    specialised_functions      = [];
    polymorphic_argument_types = [];
    ignored_definitions        = [];
    untranslated_definitions   = [];
  }


let empty_translation () : Rocq.Katamaran.katamaran =
  new Rocq.Katamaran.katamaran (empty_program ())


(* The text of a template block, as the first block of a fresh template *)
let render (contents : string) : string =
  Outputs.start_template ();
  (Outputs.render (empty_translation ()) ~file:"machine.template.v" contents).text


(*
   program-requires: the libraries of the program, which a template puts above its Require of base,
   so that they cannot hide the generated names of base; program-translation does not repeat them
*)
let test_program_requires =
  "program-requires" >::: [
    "requires the libraries of the program" >:: (fun _ ->
        let text = render "program-requires"
        in
        assert_bool text (String.is_substring text ~substring:"From stdpp Require Import finite.");
        assert_bool text (String.is_substring text ~substring:"From Katamaran Require Import Semantics.Registers"));

    "program-html-requires: the same libraries, as HTML" >:: (fun _ ->
        let text = render "program-html-requires"
        in
        assert_bool text (String.is_substring text ~substring:"stdpp");
        assert_bool text (String.is_substring text ~substring:"finite"));

    "program-translation requires no libraries" >:: (fun _ ->
        Outputs.start_template ();
        let translation = empty_translation ()
        in
        let _ : Outputs.text = Outputs.render translation ~file:"machine.template.v" "program-requires"
        in
        let text = (Outputs.render translation ~file:"machine.template.v" "program-translation").text
        in
        assert_bool text (not @@ String.is_substring text ~substring:"Require"));

    "program-translation without program-requires before it is an error" >:: (fun _ ->
        match render "program-translation" with
        | exception Failure message ->
          assert_bool message (String.is_substring message ~substring:"program-requires")
        | text -> assert_failure @@ "expected a failure, got " ^ text);

    "program-requires after base-translation in the same template is an error" >:: (fun _ ->
        Outputs.start_template ();
        let translation = empty_translation ()
        in
        let _ : Outputs.text = Outputs.render translation ~file:"all.template.v" "base-translation"
        in
        match Outputs.render translation ~file:"all.template.v" "program-requires" with
        | exception Failure message ->
          assert_bool message (String.is_substring message ~substring:"base-translation")
        | text -> assert_failure @@ "expected a failure, got " ^ text.text);

    "program-requires of an earlier template does not count" >:: (fun _ ->
        let _ : string = render "program-requires"
        in
        match render "program-translation" with
        | exception Failure message ->
          assert_bool message (String.is_substring message ~substring:"program-requires")
        | text -> assert_failure @@ "expected a failure, got " ^ text);
  ]


(* The text of a whole template: lines outside blocks are copied, each block is replaced by its text and a newline *)
let process_template (template : string) : string =
  let directory = Stdlib.Filename.temp_dir "templates" ""
  in
  let input_file  = Stdlib.Filename.concat directory "machine.template.v"
  and output_file = Stdlib.Filename.concat directory "machine.v"
  in
  Stdio.Out_channel.write_all input_file ~data:template;
  ignore (Templates.process_template (empty_translation ()) input_file output_file : SourceMap.OutputFile.t);
  Stdio.In_channel.read_all output_file


let test_templates =
  "templates" >::: [
    "text before, between and after blocks" >:: (fun _ ->
        assert_equal ~printer:Fn.id
          "before\nfirst\nbetween\nsecond\nafter\n"
          (process_template "before\n(*<\n\"first\"\n>*)\nbetween\n(*<\n\"second\"\n>*)\nafter\n"));

    "a block's strings are concatenated, and may hold line breaks" >:: (fun _ ->
        assert_equal ~printer:Fn.id
          "ab\nc\n"
          (process_template "(*<\n\"a\" \"b\\nc\"\n>*)\n"));

    "when: its contents only if the condition holds" >:: (fun _ ->
        assert_equal ~printer:Fn.id
          "\nend\n"
          (process_template "(*<\n(when untranslated-definitions \"none\")\n>*)\nend\n"));

    "a template without a final line break gets one" >:: (fun _ ->
        assert_equal ~printer:Fn.id
          "only\n"
          (process_template "only"));

    "a template that fails: what was generated, then a command Rocq rejects; the failure is raised" >:: (fun _ ->
        let directory = Stdlib.Filename.temp_dir "templates" ""
        in
        let input_file  = Stdlib.Filename.concat directory "machine.template.v"
        and output_file = Stdlib.Filename.concat directory "machine.v"
        in
        Stdio.Out_channel.write_all input_file ~data:"before\n(*<\n\"first\"\n>*)\n(*<\nno-such-output\n>*)\nafter\n";
        begin
          match Templates.process_template (empty_translation ()) input_file output_file with
          | exception Failure message -> assert_bool message (String.is_substring message ~substring:"no-such-output")
          | (_ : SourceMap.OutputFile.t) -> assert_failure "expected the template to fail"
        end;
        let output = Stdio.In_channel.read_all output_file
        in
        assert_bool output (String.is_prefix output ~prefix:"before\nfirst\n");
        assert_bool output (String.is_substring output ~substring:"no-such-output");
        assert_bool output (String.is_suffix output ~suffix:"\nCheck translation_failed.\n"));
  ]


(* When the translation fails: what the outputs end with, and the outputs of an earlier run *)
let test_failures =
  let in_temporary_directory (f : string -> unit) : unit =
    f @@ Stdlib.Filename.temp_dir "templates" ""
  in
  "failures" >::: [
    "the message cannot end the Rocq comment early, or open a string in it" >:: (fun _ ->
        assert_equal ~printer:Fn.id
          "\n(* The translation failed while generating this file:\n   (Failure 'a ( * b * ) \\'c') *)\nCheck translation_failed.\n"
          (Templates.failure_lines ~rocq:true ~what:"while generating this file" (Failure "a (* b *) \"c")));

    "an HTML output gets an HTML comment" >:: (fun _ ->
        let lines = Templates.failure_lines ~rocq:false ~what:"while generating this file" (Failure "a -- b")
        in
        assert_bool lines (String.is_prefix lines ~prefix:"\n<!-- The translation failed while generating this file:");
        assert_bool lines (String.is_suffix lines ~suffix:" -->\n");
        assert_equal ~printer:Int.to_string 2 (List.length @@ String.substr_index_all lines ~may_overlap:false ~pattern:"--"));

    "the outputs after a failing template fail too" >:: (fun _ ->
        in_temporary_directory @@ fun directory ->
        let path (name : string) : string = Stdlib.Filename.concat directory name
        in
        Stdio.Out_channel.write_all (path "base.template.v") ~data:"(*<\nno-such-output\n>*)\n";
        Stdio.Out_channel.write_all (path "machine.template.v") ~data:"machine\n";
        Stdio.Out_channel.write_all (path "machine.v") ~data:"Definition from_an_earlier_run := 0.\n";
        let templates : Configuration.template_translation list =
          [
            { template_filename = path "base.template.v"; output_filename = path "base.v" };
            { template_filename = path "machine.template.v"; output_filename = path "machine.v" };
          ]
        in
        RewriteTesting.with_setting Configuration.template_translations templates @@ fun () ->
        begin
          match Templates.process (empty_program ()) with
          | exception Failure message -> assert_bool message (String.is_substring message ~substring:"no-such-output")
          | (_ : SourceMap.OutputFile.t list) -> assert_failure "expected the templates to fail"
        end;
        let machine = Stdio.In_channel.read_all (path "machine.v")
        in
        assert_bool machine (not @@ String.is_substring machine ~substring:"from_an_earlier_run");
        assert_bool machine (String.is_substring machine ~substring:"before generating this file");
        assert_bool machine (String.is_suffix machine ~suffix:"\nCheck translation_failed.\n"));

    "with preserve-file-structure, the files of an earlier run fail too" >:: (fun _ ->
        in_temporary_directory @@ fun directory ->
        let path (name : string) : string = Stdlib.Filename.concat directory name
        in
        Stdlib.Sys.mkdir (path "Machine") 0o755;
        Stdlib.Sys.mkdir (path "Machine/src") 0o755;
        List.iter [ "machine_decl.v"; "Machine/a.v"; "Machine/src/b.v" ] ~f:(fun name ->
            Stdio.Out_channel.write_all (path name) ~data:"Definition from_an_earlier_run := 0.\n");
        let templates : Configuration.template_translation list =
          [ { template_filename = path "machine.template.v"; output_filename = path "machine.v" } ]
        in
        RewriteTesting.with_setting Configuration.preserve_file_structure true @@ fun () ->
        RewriteTesting.with_setting Configuration.template_translations templates @@ fun () ->
        Templates.AdditionalFiles.replace_earlier_files ~failure:"failed\n";
        List.iter [ "machine_decl.v"; "Machine/a.v"; "Machine/src/b.v" ] ~f:(fun name ->
            assert_equal ~printer:Fn.id ~msg:name "failed\n" (Stdio.In_channel.read_all (path name))));
  ]


let test_suite =
  "template outputs" >::: [
    test_program_requires;
    test_templates;
    test_failures;
  ]

open Base
open OUnit2
open Microsail

module Outputs = Templates.Outputs


(* A translation of a program without definitions *)
let empty_translation () : Rocq.Katamaran.katamaran =
  new Rocq.Katamaran.katamaran {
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


(* The text of a template block, as the first block of a fresh template *)
let render (contents : string) : string =
  Outputs.start_template ();
  Outputs.render (empty_translation ()) ~file:"machine.template.v" contents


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
        let _ : string = Outputs.render translation ~file:"machine.template.v" "program-requires"
        in
        let text = Outputs.render translation ~file:"machine.template.v" "program-translation"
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
        let _ : string = Outputs.render translation ~file:"all.template.v" "base-translation"
        in
        match Outputs.render translation ~file:"all.template.v" "program-requires" with
        | exception Failure message ->
          assert_bool message (String.is_substring message ~substring:"base-translation")
        | text -> assert_failure @@ "expected a failure, got " ^ text);

    "program-requires of an earlier template does not count" >:: (fun _ ->
        let _ : string = render "program-requires"
        in
        match render "program-translation" with
        | exception Failure message ->
          assert_bool message (String.is_substring message ~substring:"program-requires")
        | text -> assert_failure @@ "expected a failure, got " ^ text);
  ]


let test_suite =
  "template outputs" >::: [
    test_program_requires;
  ]

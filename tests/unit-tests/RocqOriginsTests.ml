open Base
open ExtBase
open OUnit2


module Ast  = Microsail.Ast
module Rocq = Microsail.Rocq
module GC   = Microsail.Rocq.GenerationContext


(*
   Microsail.Rocq annotates what it prints with origins, for the source map (see SourceOrigin): a
   function's body, a type, a register and a value with their Sail definitions, and a statement with
   its Sail location. Each test prints a small microsail program and checks every span: its origin and
   its text in the output.
*)

let id = Identifier.mk


let location_of (definition : Sail.sail_definition) : Libsail.Parse_ast.l =
  let Libsail.Ast.DEF_aux (_, annotation) = definition
  in
  annotation.loc


(*
   The Sail definitions written in the sources, type checked, without those that Sail generates (such as
   undefined_E for an enum E). Each source starts on its own line, so that each definition has its own location.
*)
let sail_definitions (sources : string list) : Sail.sail_definition list =
  let rec is_written (location : Libsail.Parse_ast.l) : bool =
    match location with
    | Range _                    -> true
    | Unique (_, location)       -> is_written location
    | Hint (_, _, location)      -> is_written location
    | Generated _                -> false
    | Unknown                    -> false
  in
  let sources =
    List.mapi sources ~f:(fun (index : int) (source : string) -> String.make index '\n' ^ source)
  in
  let original_fast_undefined = !Libsail.Initial_check.opt_fast_undefined
  in
  Libsail.Initial_check.opt_fast_undefined := true;
  Exn.protect ~finally:(fun () -> Libsail.Initial_check.opt_fast_undefined := original_fast_undefined) ~f:begin fun () ->
    Libsail.Parmap.toplevel_handler @@ fun () ->
      let ast, _ = RewriteTesting.type_check sources
      in
      let definitions =
        List.filter ast.defs ~f:(fun (definition : Sail.sail_definition) -> is_written (location_of definition))
      in
      let rec distinct (definitions : Sail.sail_definition list) : bool =
        match definitions with
        | []                   -> true
        | definition :: others -> begin
            not (List.exists others ~f:(fun other -> SourceOrigin.equal_location (location_of definition) (location_of other)))
            && distinct others
          end
      in
      assert_bool "each definition has its own location" (distinct definitions);
      definitions
  end


let definition_origin (kind : SourceOrigin.Kind.t) (originals : Sail.sail_definition list) : SourceOrigin.t =
  Definition { kind; originals }


let reference_origin (target : SourceOrigin.Target.t) (name : string) : SourceOrigin.t =
  Reference { target; name }


(*
   Checks the spans of the output, as the plugin writes it (undecorated): their origins and texts, in
   order; and that the text is the one the plugin writes
*)
let assert_spans
    (expected : (SourceOrigin.t * string) list)
    (document : PP.t GC.t                    ) : unit
  =
  let document = PP.undecorate @@ GC.generate document
  in
  let text, spans = PP.to_string_with_origins document
  in
  let actual =
    List.map spans ~f:(fun (span : SourceOrigin.t Document.Span.t) -> (span.origin, Shared.text_of_span text span))
  in
  let printer (pairs : (SourceOrigin.t * string) list) : string =
    String.concat ~sep:"\n" @@ List.map pairs ~f:(fun ((origin, text) : SourceOrigin.t * string) ->
        Printf.sprintf "%s: %s" (SourceOrigin.role origin) text)
  and cmp (pairs : (SourceOrigin.t * string) list) (pairs' : (SourceOrigin.t * string) list) : bool =
    List.equal (fun ((origin, text) : SourceOrigin.t * string) ((origin', text') : SourceOrigin.t * string) ->
        SourceOrigin.equal origin origin' && String.equal text text') pairs pairs'
  in
  assert_equal ~printer ~cmp expected actual;
  assert_equal ~printer:Fn.id ~msg:"the text of to_string" (PP.to_string document) text


let lines (strings : string list) : string =
  String.concat ~sep:"\n" strings


(* A program with only the given parts *)
let program
    ?(type_definitions : (Sail.sail_definition * Ast.TypeDef.t) list = [])
    ?(registers        : (Sail.sail_definition * Ast.Reg.t) list     = [])
    ?(functions        : (Sail.sail_definition * Ast.Fun.t) list     = [])
    ()                                                                       : Ast.Program.t
  =
  {
    type_definitions;
    registers;
    value_definitions          = [];
    functions;
    declarations               = List.concat_map functions ~f:(fun ((_, function_) : Sail.sail_definition * Ast.Fun.t) ->
                                     List.map function_.instances ~f:(fun (instance : Ast.Fun.definition) -> instance.declaration));
    foreign_functions          = [];
    needs_hypothesis_support   = false;
    specialised_functions      = [];
    polymorphic_argument_types = [];
    ignored_definitions        = [];
    untranslated_definitions   = [];
  }


let test_types_and_register =
  let enum_sail, word_sail, register_sail =
    match sail_definitions [ "enum E = {A, B}"; "type word = bitvector(32)"; "register flag : bool" ] with
    | [ enum_sail; word_sail; register_sail ] -> (enum_sail, word_sail, register_sail)
    | definitions                             -> assert_failure (Printf.sprintf "expected three definitions, got %d" (List.length definitions))
  in
  let type_definitions : (Sail.sail_definition * Ast.TypeDef.t) list = [
    (enum_sail, Enum { identifier = id "E"; cases = [ id "A"; id "B" ] });
    (word_sail, Abbreviation { identifier = id "word"; abbreviation = Alias (TypeQuantifier [], Bitvector (Size (Constant (Z.of_int 32)))) });
  ]
  and registers : (Sail.sail_definition * Ast.Reg.t) list = [
    (register_sail, { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified });
  ]
  in
  "types and a register" >::: [
    "the type definitions" >:: (fun _ ->
        let katamaran = new Rocq.Katamaran.katamaran (program ~type_definitions ())
        in
        assert_spans
          [
            (definition_origin Type [ enum_sail ], lines [ "Inductive E : Set :="; "  | A"; "  | B." ]);
            (definition_origin Type [ word_sail ], lines [ "Definition word :="; "  bv 32." ]);
          ]
          katamaran#pp_translated_type_definitions);

    "the notation of an abbreviation and a register, in the base module" >:: (fun _ ->
        assert_spans
          [
            (definition_origin Type [ word_sail ], {|Notation "'ty.word'" := (ty.bvec (32)).|});
            (definition_origin Register [ register_sail ], "| flag : Reg (ty.bool)");
          ]
          (Rocq.BaseModule.pp_base_module ~registers type_definitions));
  ]


let test_value =
  "a top-level value" >:: fun _ ->
    let value_sail =
      match sail_definitions [ "let limit : int = 3" ] with
      | [ value_sail ] -> value_sail
      | definitions    -> assert_failure (Printf.sprintf "expected one definition, got %d" (List.length definitions))
    in
    assert_spans
      [ (definition_origin Value [ value_sail ], lines [ "Definition limit : Z :="; "  (3)%Z." ]) ]
      (Rocq.ValueDefinitions.generate [ (value_sail, Ok { identifier = id "limit"; typ = Int; value = Int (Z.of_int 3) }) ])


let test_function =
  "a function's body, its statements and its references" >:: fun _ ->
    let register_sail, val_sail, function_sail =
      match sail_definitions [ "register flag : bool"; "val f : unit -> bool"; "function f() = flag" ] with
      | [ register_sail; val_sail; function_sail ] -> (register_sail, val_sail, function_sail)
      | definitions                                -> assert_failure (Printf.sprintf "expected three definitions, got %d" (List.length definitions))
    in
    (* the statements' locations: any distinct locations will do *)
    let outer = location_of function_sail
    and first = Libsail.Parse_ast.Generated (location_of function_sail)
    and second = location_of val_sail
    in
    let declaration : Ast.Fun.declaration =
      {
        identifier  = id "f";
        signature   = { parameters = []; hypotheses = []; argument_bounds = [] };
        parameters  = [];
        result_type = Bool;
      }
    in
    let body : Ast.Stm.t =
      Located {
        location  = outer;
        statement = Sequence {
            left           = Located { location = first; statement = ReadRegister (id "flag") };
            right          = Located { location = second; statement = ReadRegister (id "flag") };
            discarded_type = None;
          }
      }
    in
    let function_ : Ast.Fun.t =
      {
        identifier = id "f";
        original   = function_sail;
        instances  = [ { declaration; body; originals = [ val_sail; function_sail ]; ast_dump = lazy [] } ];
      }
    in
    let program = program ~registers:[ (register_sail, { identifier = id "flag"; typ = Bool; initial_value = NoneSpecified }) ] ~functions:[ (function_sail, function_) ] ()
    in
    assert_spans
      [
        (reference_origin Function "f", "f");
        (definition_origin Body [ val_sail; function_sail ], lines [
            "Definition fun_f : Stm []";
            "                       (ty.bool) :=";
            "  stm_seq (stm_read_register flag)";
            "          (stm_read_register flag).";
          ]);
        (Statement outer, lines [
            "stm_seq (stm_read_register flag)";
            "        (stm_read_register flag)";
          ]);
        (Statement first, "stm_read_register flag");
        (reference_origin Register "flag", "flag");
        (Statement second, "stm_read_register flag");
        (reference_origin Register "flag", "flag");
        (* FunDef: the case f => fun_f *)
        (reference_origin Function "f", "f");
        (reference_origin Function "f", "fun_f");
      ]
      (Rocq.ProgramModule.pp_program_module program)


(*
   Types and constructors are references: the reified name of an enum, union or record type, the
   notation of an abbreviation, and the constructor of an enum or union value
*)
let test_type_and_constructor_references =
  "references to types and constructors" >::: [
    "the reified names of types, and an abbreviation" >:: (fun _ ->
        assert_spans
          [
            (reference_origin Type "E", "EE");
            (reference_origin Type "U", "UU");
            (reference_origin Type "R", "RR");
            (reference_origin Type "word", "ty.word");
          ]
          (Rocq.Typ.pp_ty @@ Tuple [ Enum (id "E"); Union { identifier = id "U"; index = None }; Record { identifier = id "R"; index = None }; Alias (id "word") ]));

    "an enum value: its type and its constructor" >:: (fun _ ->
        assert_spans
          [
            (reference_origin Type "E", "EE");
            (reference_origin Constructor "A", "A");
          ]
          (Rocq.Expressions.pp_exp @@ Enum { type_identifier = id "E"; constructor_identifier = id "A" }));

    "a union value: its tag and its constructor" >:: (fun _ ->
        assert_spans
          [
            (reference_origin Type "U", "UU");
            (reference_origin Constructor "C", "KC");
          ]
          (Rocq.Expressions.pp_exp @@ Union { tag = { type_identifier = id "U"; parameters = [] }; constructor_identifier = id "C"; field = Unit }));
  ]


(* The HTML output shows the OCaml locations of a part as a tooltip, and nothing for its origins *)
let test_html =
  "an origin adds no tooltip to the HTML output" >:: fun _ ->
    let origin : SourceOrigin.t = Statement Libsail.Parse_ast.Unknown
    in
    let html = Html.to_string @@ PP.to_html @@ PP.annotate_origin origin @@ PP.string "stm_read_register flag"
    in
    assert_bool html (not @@ String.is_substring html ~substring:"tooltip");
    let html = Html.to_string @@ PP.to_html @@ PP.annotate [%here] @@ PP.annotate_origin origin @@ PP.string "stm_read_register flag"
    in
    assert_bool html (String.is_substring html ~substring:"tooltip")


(* Origins compare their Sail definitions by location and names: without a location, the names tell them apart *)
let test_equal_without_locations =
  "origins of different definitions without a location differ" >:: fun _ -> begin
      let register (name : string) : Sail.sail_definition =
        let declaration =
          Libsail.Ast.DEC_aux (DEC_reg (Libsail.Ast_util.bool_typ, Libsail.Ast_util.mk_id name, None), (Libsail.Parse_ast.Unknown, Libsail.Type_check.empty_tannot))
        in
        Libsail.Ast_util.mk_def (DEF_register declaration) Libsail.Type_check.Env.empty
      in
      let origin (name : string) : SourceOrigin.t =
        Definition { kind = Register; originals = [ register name ] }
      in
      assert_bool "the same" (SourceOrigin.equal (origin "a") (origin "a"));
      assert_bool "different names" (not @@ SourceOrigin.equal (origin "a") (origin "b"))
    end


let test_suite =
  "Rocq origins" >::: [
    test_equal_without_locations;
    test_types_and_register;
    test_value;
    test_function;
    test_type_and_constructor_references;
    test_html;
  ]

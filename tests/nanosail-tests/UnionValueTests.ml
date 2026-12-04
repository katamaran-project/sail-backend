open Base
open OUnit2

module S = Libsail.Ast
module U = Libsail.Ast_util
module TC = Nanosail.SailToNanosail.TranslationContext
module GC = Nanosail.NanosailToMicrosail.GenerationContext
module ValueDefinition = Nanosail.SailToNanosail.Translate.ValueDefinition
module Variant = Nanosail.SailToNanosail.Translate.Variant
module Value = Nanosail.Ast.Value
module Identifier = Nanosail.Ast.Identifier
open Monads.Notations.Star(TC)


(*
   Union values computed by Sail's interpreter (V_ctor), converted by ValueDefinition.value_of_sail_value.
   The unions are defined in a small Sail model; configuration is global, so their names are chosen
   not to occur in other tests.
*)
let model : string list = [
  {| union uv_result = {
       UvSuccess : unit,
       UvCode    : bitvector(8),
       UvBoth    : (bitvector(4), bool),
     } |};
  {| union uv_option('a : Type) = {
       UvSome : 'a,
       UvNone : unit,
     } |};
  {| union uv_box('a : Type) = {
       UvBox : 'a,
     } |};
]

(*
   The type checked model: its definitions, its environment,
   and the context in which to parse types that mention its unions
*)
let model_environment : (Nanosail.Sail.sail_definition list * Libsail.Type_check.Env.t * Libsail.Initial_check.ctx) Lazy.t =
  lazy begin
    let definitions, context =
      List.fold model ~init:([], Libsail.Initial_check.initial_ctx) ~f:(fun (definitions, context) source ->
          let definitions', context' = Libsail.Initial_check.defs_of_string Stdlib.__POS__ context source
          in
          (definitions @ definitions', context'))
    in
    let typed_definitions, environment = Libsail.Type_check.check_defs Libsail.Type_check.initial_env definitions
    in
    (typed_definitions, environment, context)
  end

(* As in a real translation, the unions' translated definitions are stored first: translating a sum's type looks them up *)
let store_unions : unit TC.t =
  let typed_definitions, _, _ = Lazy.force model_environment
  in
  TC.iter typed_definitions ~f:(fun (S.DEF_aux (definition, definition_annotation)) ->
      match definition with
      | S.DEF_type (S.TD_aux (S.TD_variant (identifier, type_quantifier, constructors, flag), type_annotation)) -> begin
          let* translated = Variant.translate_variant definition_annotation type_annotation identifier type_quantifier constructors flag
          in
          TC.store_definition @@ Nanosail.Ast.Definition.TypeDefinition translated
        end
      | _ -> TC.return ())

let load_configuration (contents : string) : unit =
  let path = Stdlib.Filename.temp_file "union-values" ".sexp"
  in
  Stdio.Out_channel.write_all path ~data:contents;
  Nanosail.Configuration.load_configuration path;
  Stdlib.Sys.remove path

let typ (source : string) : S.typ =
  let _, _, context = Lazy.force model_environment
  in
  Libsail.Initial_check.typ_of_string context source

let bits (digits : string) : S.value =
  S.V_bitvector (List.map (String.to_list digits) ~f:(fun digit -> if Char.equal digit '1' then Libsail.Extraction.Bit.B1 else Libsail.Extraction.Bit.B0))

let constructor (name : string) (arguments : S.value list) : S.value =
  S.V_ctor (U.mk_id name, arguments)


(* Converts the value with the given Sail type; Error says why the conversion failed *)
let convert (type_source : string) (value : S.value) : (Value.t, string) Result.t =
  let _, environment, _ = Lazy.force model_environment
  in
  let conversion =
    let* () = store_unions
    in
    ValueDefinition.value_of_sail_value environment Libsail.Parse_ast.Unknown (typ type_source) value
  in
  match TC.run conversion with
  | TC.Success (converted, _)                       -> Ok converted
  | TC.Failure (NotYetImplemented (_, _, message)) -> Error (Printf.sprintf "not yet implemented: %s" (Option.value message ~default:""))
  | TC.Failure (Failure (_, message))              -> Error (Printf.sprintf "failure: %s" message)

let describe (converted : (Value.t, string) Result.t) : string =
  match converted with
  | Ok value      -> Nanosail.FExpr.to_string @@ Value.to_fexpr value
  | Error message -> message

(* The Rocq term that ValueDefinitions prints for the converted value *)
let test_rocq (name : string) (type_source : string) (value : S.value) (expected : string) =
  name >:: fun _ ->
    match convert type_source value with
    | Ok converted  -> assert_equal ~printer:Fn.id expected (Nanosail.PP.to_string @@ GC.generate (Nanosail.NanosailToMicrosail.ValueDefinitions.pp_value @@ Nanosail.MuSailIR.Translation.val_of_value converted))
    | Error message -> assert_failure message

let test_value (name : string) (type_source : string) (value : S.value) (expected : Value.t) =
  name >:: fun _ ->
    let converted = convert type_source value
    in
    assert_bool (Printf.sprintf "expected %s, got %s" (describe (Ok expected)) (describe converted)) begin
      match converted with
      | Ok converted -> Value.equal expected converted
      | Error _      -> false
    end

let test_failure (name : string) (type_source : string) (value : S.value) (expected : string) =
  name >:: fun _ ->
    assert_equal ~printer:Fn.id expected (describe @@ convert type_source value)

let bitvector (digits : string) : Value.t =
  Value.Bitvector (List.map (String.to_list digits) ~f:(Char.equal '1'))


let test_suite =
  load_configuration {| (union-as-sum (uv_option UvSome UvNone)) |};
  "union values" >::: [
    "Rocq terms" >::: [
      test_rocq "constructor of unit, no arguments"     "uv_result" (constructor "UvSuccess" [ S.V_unit ])                      "UvSuccess";
      test_rocq "constructor of unit, empty argument list" "uv_result" (constructor "UvSuccess" [])                             "UvSuccess";
      test_rocq "one field"                             "uv_result" (constructor "UvCode" [ bits "00101010" ])                  "UvCode (@bv.mk 8 42 I)";
      test_rocq "tuple payload, one argument per field" "uv_result" (constructor "UvBoth" [ bits "0011"; S.V_bool true ])     "UvBoth (@bv.mk 4 3 I) (true)";
      test_rocq "tuple payload as one tuple argument"   "uv_result" (constructor "UvBoth" [ S.V_tuple [ bits "0011"; S.V_bool true ] ]) "UvBoth (@bv.mk 4 3 I) (true)";
      test_rocq "sum, left side"                        "uv_option(bitvector(8))" (constructor "UvSome" [ bits "00101010" ]) "inl (@bv.mk 8 42 I)";
      test_rocq "sum, right side of unit"               "uv_option(bitvector(8))" (constructor "UvNone" [ S.V_unit ])        "inr (tt)";
    ];
    "values" >::: [
      test_value "union, constructor of unit"
        "uv_result" (constructor "UvSuccess" [ S.V_unit ])
        (Value.Union { type_identifier = Identifier.mk "uv_result"; constructor_identifier = Identifier.mk "UvSuccess"; fields = [] });
      test_value "union, tuple payload"
        "uv_result" (constructor "UvBoth" [ bits "0011"; S.V_bool true ])
        (Value.Union { type_identifier = Identifier.mk "uv_result"; constructor_identifier = Identifier.mk "UvBoth"; fields = [ bitvector "0011"; Value.Bool true ] });
      test_value "sum, left side holds the payload"
        "uv_option(bitvector(8))" (constructor "UvSome" [ bits "00000001" ])
        (Value.Sum { side = Left; left_type = Bitvector (Constant (Z.of_int 8)); right_type = Unit; value = bitvector "00000001" });
      test_value "sum, right side holds unit"
        "uv_option(bitvector(8))" (constructor "UvNone" [ S.V_unit ])
        (Value.Sum { side = Right; left_type = Bitvector (Constant (Z.of_int 8)); right_type = Unit; value = Unit });
    ];
    "not supported" >::: [
      test_failure "parameterised union that is no sum"
        "uv_box(bool)" (constructor "UvBox" [ S.V_bool true ])
        "not yet implemented: value of a parameterised union type";
      test_failure "arguments that do not match the constructor"
        "uv_result" (constructor "UvBoth" [ S.V_bool true ])
        "failure: union value whose arguments do not match its constructor";
      test_failure "unknown constructor"
        "uv_result" (constructor "UvMissing" [ S.V_unit ])
        "failure: union value with an unknown constructor";
    ];
  ]

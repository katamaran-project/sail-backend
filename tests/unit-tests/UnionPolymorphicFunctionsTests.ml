open Base
open OUnit2

module S              = Libsail.Ast
module U              = Libsail.Ast_util
module Functions      = Sail_katamaran_rewrites.UnionPolymorphicFunctions
module UnionTypes     = Sail_katamaran_rewrites.UnionTypes
module UnionInstances = Nanosail.SailToNanosail.UnionInstances


(*
   Functions polymorphic in the type parameter of a union, such as sail-riscv's

     function is_load_store forall ('a : Type) . (access : MemoryAccessType('a)) -> bool = ...

   are copied per type they are called at (up to polymorphic-function-max-copies types, 2 by default),
   or their calls are inlined (more types).
   Both type-check the function's parameter pattern and body again, where the type variable 'a is not in scope,
   so its annotations (access : MemoryAccessType('a)) must get the type argument. Without it, the copy and the
   inlined call both failed, the function was skipped, and its callers called a function without definition.
*)

(* Definitions shared by the tests *)
let prelude : string list = [
  {| default Order dec |};
  {| val internal_pick : forall ('a : Type). list('a) -> 'a |};
  {| enum payload = { Data, Other } |};
  {| enum cacheop = { Flush, Prefetch } |};
  {| union Access('a : Type) = { Load : 'a, Store : 'a, Fetch : unit, Cache : cacheop } |};
]

(* Parses the prelude and the definitions, each given as source *)
let parse (sources : string list) : U.untyped_def list =
  fst @@ List.fold (prelude @ sources) ~init:([], Libsail.Initial_check.initial_ctx) ~f:(fun (definitions, context) source ->
      let definitions', context' = Libsail.Initial_check.defs_of_string Stdlib.__POS__ context source
      in
      (definitions @ definitions', context'))

(* Parses and type-checks the definitions, each given as source; the result is the AST and its environment *)
let type_check (sources : string list) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t =
  let definitions = parse sources
  in
  let typed_definitions, env =
    try Libsail.Type_check.check_defs Libsail.Type_check.initial_env definitions with
    | Libsail.Type_error.Type_error (location, error) ->
       assert_failure (Printf.sprintf "%s: %s" (Libsail.Reporting.loc_to_string location) (fst (Libsail.Type_error.string_of_type_error error)))
  in
  ({ Libsail.Ast_defs.defs = typed_definitions; comments = [] }, env)

(* The copies and inlined functions of the definitions, as the rewrite collects them (nothing ignored, no sums) *)
let collect (sources : string list) : Libsail.Type_check.typed_ast * Functions.t =
  let ast, env = type_check sources
  in
  (ast, Functions.collect ast.defs env (fun _ -> false) (fun _ -> false))

(* The parameter pattern and body of the function with the given name, which has a single clause without guard *)
let clause_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.pat * Libsail.Type_check.tannot S.exp =
  let clauses =
    List.filter_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
        match definition with
        | DEF_fundef (FD_aux (FD_function (_, _, clauses), _)) -> begin
            match clauses with
            | [ FCL_aux (FCL_funcl (identifier, Pat_aux (Pat_exp (pattern, body), _)), _) ] when String.equal (U.string_of_id identifier) name -> Some (pattern, body)
            | [ FCL_aux (FCL_funcl (_, Pat_aux (Pat_exp (_, _), _)), _) ]     -> None
            | [ FCL_aux (FCL_funcl (_, Pat_aux (Pat_when (_, _, _), _)), _) ] -> None
            | []                                                              -> None
            | _ :: _ :: _                                                     -> None
          end
        | DEF_type _               -> None
        | DEF_constraint _         -> None
        | DEF_val _                -> None
        | DEF_register _           -> None
        | DEF_internal_mutrec _    -> None
        | DEF_let (_, _)           -> None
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
        | DEF_pragma (_, _)        -> None)
  in
  match clauses with
  | [ clause ] -> clause
  | _          -> assert_failure (Printf.sprintf "no single function %s" name)

let body_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.exp =
  snd (clause_of name ast)

(* The names of the copies of the function, or None if it is not copied *)
let copy_names (functions : Functions.t) (name : string) : string list option =
  Option.map (Identifier.Map.find functions.copies (Identifier.mk name)) ~f:(fun copies ->
      List.map copies ~f:(fun (copy : Functions.Copy.t) -> U.string_of_id copy.identifier))

let assert_copies (functions : Functions.t) (name : string) (expected : string list) : unit =
  let printer (names : string list option) : string =
    match names with
    | None       -> "no copies"
    | Some names -> "[" ^ String.concat ~sep:", " names ^ "]"
  in
  assert_equal ~printer ~cmp:(Option.equal (List.equal String.equal)) (Some expected) (copy_names functions name)

(* Runs f with the setting polymorphic-function-max-copies at maximum, and restores it (settings are global) *)
let with_maximum_copies (maximum : int) (f : unit -> unit) : unit =
  let original = Configuration.(get polymorphic_function_maximum_copies)
  in
  Configuration.(set polymorphic_function_maximum_copies) maximum;
  Exn.protect ~f ~finally:(fun () -> Configuration.(set polymorphic_function_maximum_copies) original)

let is_inlined (functions : Functions.t) (name : string) : bool =
  Option.is_some (Functions.inlined_function functions (U.mk_id name))

let assert_no_copy_error (functions : Functions.t) (name : string) : unit =
  match Functions.copy_error functions (U.mk_id name) with
  | None        -> ()
  | Some reason -> assert_failure (Printf.sprintf "%s could not be copied: %s" name reason)

(* Whether the expression still calls the function *)
let calls (name : string) (expression : 'a S.exp) : bool =
  String.is_substring (U.string_of_exp expression) ~substring:(name ^ "(")

let assert_contains ~(substring : string) (text : string) : unit =
  assert_bool (Printf.sprintf "expected %s in %s" substring text) (String.is_substring text ~substring)

let assert_not_contains ~(substring : string) (text : string) : unit =
  assert_bool (Printf.sprintf "did not expect %s in %s" substring text) (not (String.is_substring text ~substring))


(* The predicate from the issue, with its signature inline, so that its parameter pattern mentions 'a *)
let is_load : string =
  {| function is_load forall ('a : Type) . (access : Access('a)) -> bool =
       match access { Load(_) => true, _ => false } |}

(* Like is_load, but the annotation that mentions 'a is in the body *)
let is_store : string =
  {| function is_store forall ('a : Type) . (access : Access('a)) -> bool = {
       let a : Access('a) = access;
       match a { Store(_) => true, _ => false }
     } |}

(* A nested constructor pattern and a wildcard, as sail-riscv's is_prefetch_access *)
let is_prefetch : string =
  {| function is_prefetch forall ('a : Type) . (access : Access('a)) -> bool =
       match access { Cache(Prefetch) => true, _ => false } |}


let substitution_tests =
  "substitution in annotations" >::: [
    "pattern" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = type_check [ is_load ]
        in
        let pattern, _ = clause_of "is_load" ast
        in
        let substituted =
          UnionTypes.substitute_in_pattern_annotations (U.mk_kid "a") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_pat pattern)
        in
        let text = U.string_of_pat substituted
        in
        assert_contains ~substring:"Access(payload)" text;
        assert_not_contains ~substring:"'a" text);

    "body" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = type_check [ is_store ]
        in
        let substituted =
          UnionTypes.substitute_in_expression_annotations (U.mk_kid "a") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_exp (body_of "is_store" ast))
        in
        let text = U.string_of_exp substituted
        in
        assert_contains ~substring:"Access(payload)" text;
        assert_not_contains ~substring:"'a" text);

    "other type variables stay" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = type_check [ is_load ]
        in
        let pattern, _ = clause_of "is_load" ast
        in
        let substituted =
          UnionTypes.substitute_in_pattern_annotations (U.mk_kid "b") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_pat pattern)
        in
        assert_contains ~substring:"Access('a)" (U.string_of_pat substituted));
  ]


let copy_tests =
  "copies" >::: [
    "used at one type: one copy that keeps the name" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            is_load;
            {| function use(x : Access(payload)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error functions "is_load";
        assert_copies functions "is_load" [ "is_load" ];
        assert_bool "is_load is not inlined" (not (is_inlined functions "is_load")));

    "used at two types: two copies" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error functions "is_load";
        match copy_names functions "is_load" with
        | Some [ _; _ ] -> ()
        | Some names    -> assert_failure (Printf.sprintf "expected two copies, got %s" (String.concat ~sep:", " names))
        | None          -> assert_failure "is_load is not copied");

    "annotation in the body" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            is_store;
            {| function use(x : Access(payload)) -> bool = is_store(x) |};
          ]
        in
        assert_no_copy_error functions "is_store";
        assert_copies functions "is_store" [ "is_store" ]);

    "nested constructor pattern and wildcard" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            is_prefetch;
            {| function use(x : Access(payload)) -> bool = is_prefetch(x) |};
          ]
        in
        assert_no_copy_error functions "is_prefetch";
        assert_copies functions "is_prefetch" [ "is_prefetch" ]);

    (* a function defined before the type it is called at: next to the function, the copy would mention that type before its definition *)
    "type argument defined after the function: the copy comes after the type" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, functions = collect [
            is_load;
            {| enum late = { Early, Late } |};
            {| function use(x : Access(late)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error functions "is_load";
        (* the names of the val specs and functions in the program, after the copies are placed *)
        let names =
          List.filter_map (Functions.place_copies functions ast.defs) ~f:(fun definition ->
              match UnionTypes.type_definition_of definition with
              | Some type_definition -> Some (Sail.identifier_of_type_definition type_definition)
              | None                 -> UnionTypes.definition_name definition)
        in
        (* the single copy keeps the name and replaces the function: its val spec and function come right after late *)
        let after_late =
          match List.findi names ~f:(fun _ name -> String.equal name "late") with
          | Some (index, _) -> List.drop names (index + 1)
          | None            -> assert_failure "enum late not found"
        in
        assert_equal ~printer:(String.concat ~sep:", ") ~cmp:(List.equal String.equal) [ "is_load"; "is_load" ] (List.take after_late 2);
        assert_bool "is_load before late" (not (List.mem (List.take names (List.length names - List.length after_late)) "is_load" ~equal:String.equal)));

    "type argument defined before the function: the copy is in place" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            is_load;
            {| function use(x : Access(payload)) -> bool = is_load(x) |};
          ]
        in
        match Identifier.Map.find functions.copies (Identifier.mk "is_load") with
        | Some [ copy ] -> assert_bool "the copy is moved" (Option.is_none copy.position)
        | Some _ | None -> assert_failure "expected one copy");

    "separate val spec, unannotated parameter" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, functions = collect [
            {| val is_fetch : forall ('a : Type). Access('a) -> bool |};
            {| function is_fetch(access) = match access { Fetch() => true, _ => false } |};
            {| function use(x : Access(payload)) -> bool = is_fetch(x) |};
          ]
        in
        assert_no_copy_error functions "is_fetch";
        assert_copies functions "is_fetch" [ "is_fetch" ]);
  ]


(* Callers of the function at three types, so that its calls are inlined *)
let three_callers (name : string) : string list = [
  Printf.sprintf {| function use_payload(x : Access(payload)) -> bool = %s(x) |} name;
  Printf.sprintf {| function use_bool(x : Access(bool)) -> bool = %s(x) |} name;
  Printf.sprintf {| function use_int(x : Access(int)) -> bool = %s(x) |} name;
]

let inline_test (name : string) (definition : string) : test =
  name >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
      let ast, functions = collect (definition :: three_callers name)
      in
      assert_bool (name ^ " is inlined") (is_inlined functions name);
      List.iter [ "use_payload"; "use_bool"; "use_int" ] ~f:(fun caller ->
          let body, failures = Functions.specialise_calls functions (body_of caller ast)
          in
          assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) [] failures;
          assert_bool (Printf.sprintf "%s still calls %s: %s" caller name (U.string_of_exp body)) (not (calls name body))))

let inline_tests =
  "inlined calls" >::: [
    inline_test "is_load"     is_load;
    inline_test "is_store"    is_store;
    inline_test "is_prefetch" is_prefetch;

    "two copies: calls are renamed" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, functions = collect [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        List.iter [ "use_payload"; "use_bool" ] ~f:(fun caller ->
            let body, failures = Functions.specialise_calls functions (body_of caller ast)
            in
            assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) [] failures;
            assert_bool (Printf.sprintf "%s still calls is_load: %s" caller (U.string_of_exp body)) (not (calls "is_load" body))));

    (* A call that cannot be inlined must be reported, not left as a call to a function without definition *)
    "a call that does not type-check is reported" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, functions = collect (is_load :: {| function pair(x : Access(payload), y : bool) -> bool = y |} :: three_callers "is_load")
        in
        (* is_load's clause replaced by one whose pattern is a pair: is_load(x) with x : Access(payload) does not type-check *)
        let functions =
          { functions with inlined = Identifier.Map.overwrite functions.inlined ~key:(Identifier.mk "is_load") ~data:(clause_of "pair" ast) }
        in
        let body, failures = Functions.specialise_calls functions (body_of "use_payload" ast)
        in
        assert_bool "the call stays" (calls "is_load" body);
        match failures with
        | [ failure ] -> assert_contains ~substring:"is_load" failure
        | _           -> assert_failure (Printf.sprintf "expected one failure, got [%s]" (String.concat ~sep:"; " failures)));
  ]


(* The callers of is_load at count types: use_payload, use_bool, use_int, use_unit *)
let callers (count : int) : (string * string) list =
  List.take [
    ("use_payload", {| function use_payload(x : Access(payload)) -> bool = is_load(x) |});
    ("use_bool"   , {| function use_bool(x : Access(bool)) -> bool = is_load(x) |});
    ("use_int"    , {| function use_int(x : Access(int)) -> bool = is_load(x) |});
    ("use_unit"   , {| function use_unit(x : Access(unit)) -> bool = is_load(x) |});
  ] count

(*
   Each caller's call to is_load is specialised without failure. With a single copy, the copy keeps the name
   is_load, so the call stays; with several copies or inlining, no call to is_load remains.
*)
let assert_specialised
    (ast             : Libsail.Type_check.typed_ast)
    (functions       : Functions.t                 )
    ~(single_copy    : bool                        )
    (caller_names    : string list                 ) : unit
  =
  List.iter caller_names ~f:(fun caller ->
      let body, failures = Functions.specialise_calls functions (body_of caller ast)
      in
      assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) [] failures;
      if single_copy
      then assert_bool (Printf.sprintf "%s no longer calls the single copy is_load: %s" caller (U.string_of_exp body)) (calls "is_load" body)
      else assert_bool (Printf.sprintf "%s still calls is_load: %s" caller (U.string_of_exp body)) (not (calls "is_load" body)))

let maximum_copies_test
    (name       : string)
    ~(maximum   : int  )
    ~(types     : int  )
    ~(copied    : bool ) : test
  =
  name >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
      with_maximum_copies maximum @@ fun () ->
        let callers = callers types
        in
        let ast, functions = collect (is_load :: List.map ~f:snd callers)
        in
        assert_no_copy_error functions "is_load";
        begin
          match copied, copy_names functions "is_load" with
          | true , Some names -> assert_equal ~printer:Int.to_string ~msg:"number of copies" types (List.length names)
          | true , None       -> assert_failure "is_load is not copied"
          | false, Some names -> assert_failure (Printf.sprintf "is_load is copied: %s" (String.concat ~sep:", " names))
          | false, None       -> assert_bool "is_load is not inlined" (is_inlined functions "is_load")
        end;
        assert_specialised ast functions ~single_copy:(copied && types = 1) (List.map ~f:fst callers))

let maximum_copies_tests =
  "polymorphic-function-max-copies" >::: [
    maximum_copies_test "default 2, used at 2 types: copied" ~maximum:2 ~types:2 ~copied:true;
    maximum_copies_test "default 2, used at 3 types: inlined" ~maximum:2 ~types:3 ~copied:false;
    maximum_copies_test "3, used at 3 types: copied" ~maximum:3 ~types:3 ~copied:true;
    maximum_copies_test "3, used at 4 types: inlined" ~maximum:3 ~types:4 ~copied:false;
    maximum_copies_test "1, used at 1 type: copied" ~maximum:1 ~types:1 ~copied:true;
    maximum_copies_test "1, used at 2 types: inlined" ~maximum:1 ~types:2 ~copied:false;
    maximum_copies_test "0, used at 1 type: inlined" ~maximum:0 ~types:1 ~copied:false;
  ]


let error_tests =
  "type errors" >::: [
    "the inner error is part of the description" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        match Libsail.Type_check.check_defs Libsail.Type_check.initial_env (parse [ {| val f : Access('a) -> bool |} ]) with
        | _                    -> assert_failure "expected a type error"
        | exception exception_ -> assert_contains ~substring:"Unbound type variable 'a" (UnionTypes.describe_exception exception_));
  ]


(* The program after the rewrite, as the plugin runs it, followed by recheck_defs as in the plugin *)
let rewritten (sources : string list) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t =
  let ast, env = type_check sources
  in
  RewriteTesting.run_rewrites
    ([ ("specialise_union_polymorphic_functions", Functions.rewrite) ] @ Libsail.Rewrites.instantiate_rewrites [ ("recheck_defs", []) ])
    ast env

(* The names of the type definitions, val specs (prefixed by val) and functions of the program, in order *)
let outline (ast : Libsail.Type_check.typed_ast) : string list =
  List.filter_map ast.defs ~f:(fun definition ->
      match UnionTypes.type_definition_of definition, UnionTypes.definition_name definition with
      | Some type_definition, _ -> Some (Sail.identifier_of_type_definition type_definition)
      | None, Some name         -> Some (if UnionTypes.is_val_spec definition then "val " ^ name else name)
      | None, None              -> None)

(* The outline from the definition of payload on: what comes before is the prelude *)
let outline_after_prelude (ast : Libsail.Type_check.typed_ast) : string list =
  List.drop_while (outline ast) ~f:(fun name -> not (String.equal name "is_load") && not (String.equal name "val is_load"))

let assert_outline (expected : string list) (ast : Libsail.Type_check.typed_ast) : unit =
  assert_equal ~printer:(String.concat ~sep:", ") ~cmp:(List.equal String.equal) expected (outline_after_prelude ast)

let rewrite_tests =
  "rewrite" >::: [
    "one copy: replaces the function, the call stays" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = rewritten [ is_load; {| function use(x : Access(payload)) -> bool = is_load(x) |} ]
        in
        assert_outline [ "val is_load"; "is_load"; "val use"; "use" ] ast;
        assert_bool "use calls is_load" (calls "is_load" (body_of "use" ast));
        assert_not_contains ~substring:"'a" (U.string_of_pat (fst (clause_of "is_load" ast))));

    "two copies: next to the function, which stays, and the calls go to them" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = rewritten [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        assert_outline [ "val is_load"; "val is_load_payload"; "val is_load_bool"; "is_load"; "is_load_payload"; "is_load_bool";
                         "val use_payload"; "use_payload"; "val use_bool"; "use_bool" ] ast;
        assert_bool "use_payload calls is_load_payload" (calls "is_load_payload" (body_of "use_payload" ast));
        assert_bool "use_bool calls is_load_bool" (calls "is_load_bool" (body_of "use_bool" ast)));

    "inlined: the function stays, the calls are gone" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = rewritten (is_load :: three_callers "is_load")
        in
        assert_outline [ "val is_load"; "is_load"; "val use_payload"; "use_payload"; "val use_bool"; "use_bool"; "val use_int"; "use_int" ] ast;
        List.iter [ "use_payload"; "use_bool"; "use_int" ] ~f:(fun caller ->
            assert_bool (caller ^ " still calls is_load") (not (calls "is_load" (body_of caller ast)))));

    (* the inlined body is a match, whose type Sail cannot infer: as an argument, it needs the call's type *)
    "inlined call as an argument" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let callers =
          List.map [ ("use_payload", "payload"); ("use_bool", "bool"); ("use_int", "int") ] ~f:(fun (name, typ) ->
              Printf.sprintf {| function %s(x : Access(%s)) -> bool = is_load(x) | is_store(x) |} name typ)
        in
        let ast, _ = rewritten (is_load :: is_store :: {| val or_bool : (bool, bool) -> bool |} :: {| overload operator | = { or_bool } |} :: callers)
        in
        assert_bool "use_bool still calls is_load" (not (calls "is_load" (body_of "use_bool" ast))));

    "calls in a function that stays polymorphic are left" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = rewritten (is_load
                                :: {| function wrapped forall ('a : Type) . (access : Access('a)) -> bool = is_load(access) |}
                                :: three_callers "wrapped")
        in
        assert_bool "wrapped still calls is_load" (calls "is_load" (body_of "wrapped" ast)));

    "an ignored function is left" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let excluded = Map.of_alist_exn (module String) [ ("use_int", Configuration.FunctionExclusion.NoOp) ]
        in
        RewriteTesting.with_setting Configuration.excluded_functions excluded (fun () ->
            let ast, _ = rewritten (is_load :: three_callers "is_load")
            in
            assert_bool "use_int still calls is_load" (calls "is_load" (body_of "use_int" ast))));
  ]


(* After the rewrite, the translation leaves out the functions that stay polymorphic, and only those *)
let translation_tests =
  "left out by the translation" >::: [
    "several copies: the function is left out, its copies are not" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, env = rewritten [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        let union_instances = UnionInstances.collect ast.defs env (fun _ -> false) (fun _ -> false)
        in
        assert_bool "is_load is left out" (UnionInstances.is_polymorphic_function union_instances (U.mk_id "is_load"));
        assert_bool "is_load_bool is translated" (not (UnionInstances.is_polymorphic_function union_instances (U.mk_id "is_load_bool"))));

    "one copy: the copy is translated" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, env = rewritten [ is_load; {| function use(x : Access(payload)) -> bool = is_load(x) |} ]
        in
        let union_instances = UnionInstances.collect ast.defs env (fun _ -> false) (fun _ -> false)
        in
        assert_bool "is_load is translated" (not (UnionInstances.is_polymorphic_function union_instances (U.mk_id "is_load"))));
  ]


let test_suite =
  "union polymorphic functions" >::: [
    substitution_tests;
    copy_tests;
    inline_tests;
    maximum_copies_tests;
    error_tests;
    rewrite_tests;
    translation_tests;
  ]

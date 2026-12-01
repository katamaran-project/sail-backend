open Base
open OUnit2

module S              = Libsail.Ast
module U              = Libsail.Ast_util
module UnionInstances = Nanosail.SailToNanosail.UnionInstances
module Function       = Nanosail.SailToNanosail.Translate.Function
module Identifier     = Nanosail.Ast.Identifier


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

(* The union instances of the definitions, as the translation collects them (nothing ignored, no sums) *)
let collect (sources : string list) : Libsail.Type_check.typed_ast * UnionInstances.t =
  let ast, env = type_check sources
  in
  (ast, UnionInstances.collect ast.defs env (fun _ -> false) (fun _ -> false))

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
let copy_names (union_instances : UnionInstances.t) (name : string) : string list option =
  Option.map (Identifier.Map.find union_instances.copies (Identifier.mk name)) ~f:(fun copies ->
      List.map copies ~f:(fun (copy : UnionInstances.Copy.t) -> U.string_of_id copy.identifier))

let assert_copies (union_instances : UnionInstances.t) (name : string) (expected : string list) : unit =
  let printer (names : string list option) : string =
    match names with
    | None       -> "no copies"
    | Some names -> "[" ^ String.concat ~sep:", " names ^ "]"
  in
  assert_equal ~printer ~cmp:(Option.equal (List.equal String.equal)) (Some expected) (copy_names union_instances name)

(* Runs f with the setting polymorphic-function-max-copies at maximum, and restores it (settings are global) *)
let with_maximum_copies (maximum : int) (f : unit -> unit) : unit =
  let original = Nanosail.Configuration.(get polymorphic_function_maximum_copies)
  in
  Nanosail.Configuration.(set polymorphic_function_maximum_copies) maximum;
  Exn.protect ~f ~finally:(fun () -> Nanosail.Configuration.(set polymorphic_function_maximum_copies) original)

let is_inlined (union_instances : UnionInstances.t) (name : string) : bool =
  Option.is_some (UnionInstances.inlined_function union_instances (U.mk_id name))

let assert_no_copy_error (union_instances : UnionInstances.t) (name : string) : unit =
  match UnionInstances.copy_error union_instances (U.mk_id name) with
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
          UnionInstances.substitute_in_pattern_annotations (U.mk_kid "a") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_pat pattern)
        in
        let text = U.string_of_pat substituted
        in
        assert_contains ~substring:"Access(payload)" text;
        assert_not_contains ~substring:"'a" text);

    "body" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, _ = type_check [ is_store ]
        in
        let substituted =
          UnionInstances.substitute_in_expression_annotations (U.mk_kid "a") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_exp (body_of "is_store" ast))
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
          UnionInstances.substitute_in_pattern_annotations (U.mk_kid "b") (U.mk_typ_arg (A_typ (U.mk_id_typ (U.mk_id "payload")))) (Libsail.Type_check.strip_pat pattern)
        in
        assert_contains ~substring:"Access('a)" (U.string_of_pat substituted));
  ]


let copy_tests =
  "copies" >::: [
    "used at one type: one copy that keeps the name" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            is_load;
            {| function use(x : Access(payload)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_load";
        assert_copies union_instances "is_load" [ "is_load" ];
        assert_bool "is_load is not inlined" (not (is_inlined union_instances "is_load")));

    "used at two types: two copies" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_load";
        match copy_names union_instances "is_load" with
        | Some [ _; _ ] -> ()
        | Some names    -> assert_failure (Printf.sprintf "expected two copies, got %s" (String.concat ~sep:", " names))
        | None          -> assert_failure "is_load is not copied");

    "annotation in the body" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            is_store;
            {| function use(x : Access(payload)) -> bool = is_store(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_store";
        assert_copies union_instances "is_store" [ "is_store" ]);

    "nested constructor pattern and wildcard" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            is_prefetch;
            {| function use(x : Access(payload)) -> bool = is_prefetch(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_prefetch";
        assert_copies union_instances "is_prefetch" [ "is_prefetch" ]);

    (* sail-riscv defines is_load_store before mem_payload: translated in place, the copy would mention a type not translated yet *)
    "type argument defined after the function: the copy comes after it" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, union_instances = collect [
            is_load;
            {| enum late = { Early, Late } |};
            {| function use(x : Access(late)) -> bool = is_load(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_load";
        let late_index =
          let defines_late (definition : Libsail.Type_check.typed_def) : bool =
            match UnionInstances.type_definition_of definition with
            | Some type_definition -> String.equal (Nanosail.Sail.identifier_of_type_definition type_definition) "late"
            | None                 -> false
          in
          match List.findi ast.defs ~f:(fun _ definition -> defines_late definition) with
          | Some (index, _) -> index
          | None            -> assert_failure "enum late not found"
        in
        let names_after (index : int) : string list =
          List.filter_map (UnionInstances.copies_after union_instances index) ~f:UnionInstances.definition_name
        in
        assert_equal ~printer:(String.concat ~sep:", ") ~cmp:(List.equal String.equal) [ "is_load"; "is_load" ] (names_after late_index);
        (* and not in place of is_load's own val spec and function *)
        List.iter ast.defs ~f:(fun definition ->
            match UnionInstances.copies_of_definition union_instances definition with
            | None | Some [] -> ()
            | Some _         -> assert_failure "a copy is translated in place"));

    "type argument defined before the function: the copy is in place" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            is_load;
            {| function use(x : Access(payload)) -> bool = is_load(x) |};
          ]
        in
        match Identifier.Map.find union_instances.copies (Identifier.mk "is_load") with
        | Some [ copy ] -> assert_bool "the copy is moved" (Option.is_none copy.position)
        | Some _ | None -> assert_failure "expected one copy");

    "separate val spec, unannotated parameter" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let _, union_instances = collect [
            {| val is_fetch : forall ('a : Type). Access('a) -> bool |};
            {| function is_fetch(access) = match access { Fetch() => true, _ => false } |};
            {| function use(x : Access(payload)) -> bool = is_fetch(x) |};
          ]
        in
        assert_no_copy_error union_instances "is_fetch";
        assert_copies union_instances "is_fetch" [ "is_fetch" ]);
  ]


(* Callers of the function at three types, so that its calls are inlined *)
let three_callers (name : string) : string list = [
  Printf.sprintf {| function use_payload(x : Access(payload)) -> bool = %s(x) |} name;
  Printf.sprintf {| function use_bool(x : Access(bool)) -> bool = %s(x) |} name;
  Printf.sprintf {| function use_int(x : Access(int)) -> bool = %s(x) |} name;
]

let inline_test (name : string) (definition : string) : test =
  name >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
      let ast, union_instances = collect (definition :: three_callers name)
      in
      assert_bool (name ^ " is inlined") (is_inlined union_instances name);
      List.iter [ "use_payload"; "use_bool"; "use_int" ] ~f:(fun caller ->
          let body, failures = Function.specialise_polymorphic_calls union_instances (body_of caller ast)
          in
          assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) [] failures;
          assert_bool (Printf.sprintf "%s still calls %s: %s" caller name (U.string_of_exp body)) (not (calls name body))))

let inline_tests =
  "inlined calls" >::: [
    inline_test "is_load"     is_load;
    inline_test "is_store"    is_store;
    inline_test "is_prefetch" is_prefetch;

    "two copies: calls are renamed" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, union_instances = collect [
            is_load;
            {| function use_payload(x : Access(payload)) -> bool = is_load(x) |};
            {| function use_bool(x : Access(bool)) -> bool = is_load(x) |};
          ]
        in
        List.iter [ "use_payload"; "use_bool" ] ~f:(fun caller ->
            let body, failures = Function.specialise_polymorphic_calls union_instances (body_of caller ast)
            in
            assert_equal ~printer:(String.concat ~sep:"; ") ~cmp:(List.equal String.equal) [] failures;
            assert_bool (Printf.sprintf "%s still calls is_load: %s" caller (U.string_of_exp body)) (not (calls "is_load" body))));

    (* A call that cannot be inlined must be reported, not left as a call to a function without definition *)
    "a call that does not type-check is reported" >:: (fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
        let ast, union_instances = collect (is_load :: {| function pair(x : Access(payload), y : bool) -> bool = y |} :: three_callers "is_load")
        in
        (* is_load's clause replaced by one whose pattern is a pair: is_load(x) with x : Access(payload) does not type-check *)
        let union_instances =
          { union_instances with inlined = Identifier.Map.overwrite union_instances.inlined ~key:(Identifier.mk "is_load") ~data:(clause_of "pair" ast) }
        in
        let body, failures = Function.specialise_polymorphic_calls union_instances (body_of "use_payload" ast)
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
    (union_instances : UnionInstances.t            )
    ~(single_copy    : bool                        )
    (caller_names    : string list                 ) : unit
  =
  List.iter caller_names ~f:(fun caller ->
      let body, failures = Function.specialise_polymorphic_calls union_instances (body_of caller ast)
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
        let ast, union_instances = collect (is_load :: List.map ~f:snd callers)
        in
        assert_no_copy_error union_instances "is_load";
        begin
          match copied, copy_names union_instances "is_load" with
          | true , Some names -> assert_equal ~printer:Int.to_string ~msg:"number of copies" types (List.length names)
          | true , None       -> assert_failure "is_load is not copied"
          | false, Some names -> assert_failure (Printf.sprintf "is_load is copied: %s" (String.concat ~sep:", " names))
          | false, None       -> assert_bool "is_load is not inlined" (is_inlined union_instances "is_load")
        end;
        assert_specialised ast union_instances ~single_copy:(copied && types = 1) (List.map ~f:fst callers))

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
        | exception exception_ -> assert_contains ~substring:"Unbound type variable 'a" (UnionInstances.describe_exception exception_));
  ]


let test_suite =
  "union instances" >::: [
    substitution_tests;
    copy_tests;
    inline_tests;
    maximum_copies_tests;
    error_tests;
  ]

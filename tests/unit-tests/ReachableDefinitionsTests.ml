open Base
open OUnit2

module ReachableDefinitions = Sail_katamaran_rewrites.ReachableDefinitions
module FunctionExclusion    = Configuration.FunctionExclusion


(*
   Each test type-checks a small model, computes what the roots do not reach (with the ignored and
   excluded definitions the test sets), and compares the names of the unreachable functions and values.
*)

let model : string list = [
  {| default Order dec |};
  {| val leaf : int -> int |};
  {| function leaf(x) = x |};
  {| val middle : int -> int |};
  {| function middle(x) = leaf(x) |};
  {| val main : int -> int |};
  {| function main(x) = middle(x) |};
  {| val dead : int -> int |};
  {| function dead(x) = leaf(x) |};
  (* a function without a body, called by nobody *)
  {| val dead_extern = "dead_extern" : int -> int |};
  {| let used_value : bool = true |};
  {| let dead_value : bool = false |};
  {| val reads_value : unit -> bool |};
  {| function reads_value() = used_value |};
  (* only a register's initial value calls it *)
  {| val initial : unit -> bool |};
  {| function initial() = true |};
  {| register counter : bool = initial() |};
  (* only an excluded register's initial value calls it *)
  {| val excluded_initial : unit -> bool |};
  {| function excluded_initial() = true |};
  {| register excluded_counter : bool = excluded_initial() |};
]



(*
   The model, type-checked. Sail's type checker can call the SMT solver, which it starts through an
   effect that only Parmap's handler handles; without it, a test passes only if an earlier test in the
   same process left the solver's answer in Sail's cache.
*)
let type_checked_model () : Libsail.Type_check.typed_ast =
  Libsail.Parmap.toplevel_handler @@ fun () -> fst (RewriteTesting.type_check model)

let unreachable
    ?(ignored  : string list                         = [])
    ?(excluded : (string * FunctionExclusion.t) list = [])
    ?(excluded_registers : string list               = [])
    (roots     : string list                              ) : ReachableDefinitions.t
  =
  let ast = type_checked_model ()
  in
  RewriteTesting.with_setting Configuration.ignored_functions (NameFilter.of_patterns ~patterns:ignored ~exceptions:[]) @@ fun () ->
  RewriteTesting.with_setting Configuration.excluded_functions (Map.of_alist_exn (module String) excluded) @@ fun () ->
  RewriteTesting.with_setting Configuration.excluded_registers (Set.of_list (module String) excluded_registers) @@ fun () ->
  ReachableDefinitions.unreachable ~roots ast


let names (set : Set.M(String).t) : string = String.concat ~sep:", " (Set.to_list set)

let check_functions ~(expected : string list) (actual : ReachableDefinitions.t) : unit =
  assert_equal ~printer:Fn.id ~msg:"unreachable functions" (names (Set.of_list (module String) expected)) (names actual.functions)

let check_values ~(expected : string list) (actual : ReachableDefinitions.t) : unit =
  assert_equal ~printer:Fn.id ~msg:"unreachable values" (names (Set.of_list (module String) expected)) (names actual.values)


let check_bool (description : string) (expected : bool) (actual : bool) : unit =
  assert_equal ~printer:Bool.to_string ~msg:description expected actual


(* The message of the Failure that f raises *)
let failure_message (f : unit -> 'a) : string =
  match f () with
  | _                      -> assert_failure "expected a failure"
  | exception Failure text -> text


let test_unreachable =
  "unreachable definitions" >::: [
    "what a root calls, directly or not, is reachable" >:: (fun _ ->
        check_functions (unreachable [ "main" ]) ~expected:[ "dead"; "dead_extern"; "reads_value" ]);

    "several roots" >:: (fun _ ->
        check_functions (unreachable [ "main"; "dead" ]) ~expected:[ "dead_extern"; "reads_value" ]);

    "a value is reachable when a reachable function reads it" >:: (fun _ ->
        check_values (unreachable [ "main" ]) ~expected:[ "dead_value"; "used_value" ];
        check_values (unreachable [ "reads_value" ]) ~expected:[ "dead_value" ]);

    "an ignored function's callees are not reached through it" >:: (fun _ ->
        check_functions (unreachable ~ignored:[ "middle" ] [ "main" ]) ~expected:[ "dead"; "dead_extern"; "leaf"; "middle"; "reads_value" ]);

    "an excluded function's callees are not reached through it" >:: (fun _ ->
        check_functions (unreachable ~excluded:[ ("middle", FunctionExclusion.Failure) ] [ "main" ])
          ~expected:[ "dead"; "dead_extern"; "leaf"; "middle"; "reads_value" ]);

    "a callee reachable another way stays" >:: (fun _ ->
        check_functions (unreachable ~ignored:[ "middle" ] [ "main"; "dead" ]) ~expected:[ "dead_extern"; "middle"; "reads_value" ]);

    "registers are roots: what their initial values call is reachable" >:: (fun _ ->
        let result = unreachable [ "main" ]
        in
        check_bool "initial" false (Set.mem result.functions "initial");
        check_bool "excluded_initial" false (Set.mem result.functions "excluded_initial"));

    "an excluded register is not a root" >:: (fun _ ->
        let result = unreachable ~excluded_registers:[ "excluded_counter" ] [ "main" ]
        in
        check_bool "initial" false (Set.mem result.functions "initial");
        check_bool "excluded_initial" true (Set.mem result.functions "excluded_initial"));
  ]


let test_roots =
  "roots" >::: [
    "a root that the model does not define is an error" >:: (fun _ ->
        let message = failure_message (fun () -> unreachable [ "main"; "no_such_function" ])
        in
        assert_bool message (String.is_substring message ~substring:"no_such_function"));

    "a root without a body is an error" >:: (fun _ ->
        let message = failure_message (fun () -> unreachable [ "dead_extern" ])
        in
        assert_bool message (String.is_substring message ~substring:"dead_extern"));

    "an ignored root is an error" >:: (fun _ ->
        let message = failure_message (fun () -> unreachable ~ignored:[ "main" ] [ "main" ])
        in
        assert_bool message (String.is_substring message ~substring:"main"));
  ]


(* The configuration ignores what the roots do not reach, as if (ignore (functions ...) (values ...)) listed it *)
let test_ignored =
  "unreachable definitions are ignored" >:: (fun _ ->
      let result : ReachableDefinitions.t =
        {
          functions = Set.of_list (module String) [ "rd_dead_function" ];
          values    = Set.of_list (module String) [ "rd_dead_value" ];
        }
      in
      RewriteTesting.with_setting Configuration.unreachable_functions result.functions @@ fun () ->
      RewriteTesting.with_setting Configuration.unreachable_values result.values @@ fun () ->
      check_bool "function definition" true (Configuration.should_ignore_function_definition "rd_dead_function");
      check_bool "type constraint" true (Configuration.should_ignore_top_level_type_constraint "rd_dead_function");
      check_bool "value" true (Configuration.should_ignore_value_definition "rd_dead_value");
      check_bool "another function" false (Configuration.should_ignore_function_definition "rd_live_function");
      check_bool "function as value" false (Configuration.should_ignore_value_definition "rd_dead_function"))


(*
   apply stores what the roots do not reach in the configuration; the test restores the settings it changes.
   An earlier apply's result does not count as configured: a later apply starts afresh.
*)
let test_apply =
  let with_roots (roots : string list option) (test : unit -> unit) : unit =
    RewriteTesting.with_setting Configuration.reachability_roots roots @@ fun () ->
    RewriteTesting.with_setting Configuration.unreachable_functions (Set.empty (module String)) @@ fun () ->
    RewriteTesting.with_setting Configuration.unreachable_values (Set.empty (module String)) test
  in
  let apply () : ReachableDefinitions.t option =
    ReachableDefinitions.apply (type_checked_model ())
  in
  "apply" >::: [
    "without the option, nothing is ignored" >:: (fun _ ->
        with_roots None @@ fun () ->
        Configuration.(set unreachable_functions) (Set.of_list (module String) [ "dead" ]);
        check_bool "result" true (Option.is_none (apply ()));
        check_bool "dead" false (Configuration.should_ignore_function_definition "dead"));

    "with the option, the unreachable definitions are ignored" >:: (fun _ ->
        with_roots (Some [ "main" ]) @@ fun () ->
        match apply () with
        | None        -> assert_failure "expected a result"
        | Some result -> begin
            check_functions result ~expected:[ "dead"; "dead_extern"; "reads_value" ];
            check_bool "dead" true (Configuration.should_ignore_function_definition "dead");
            check_bool "dead's val" true (Configuration.should_ignore_top_level_type_constraint "dead");
            check_bool "main" false (Configuration.should_ignore_function_definition "main");
            check_bool "dead_value" true (Configuration.should_ignore_value_definition "dead_value");
            check_bool "used_value" true (Configuration.should_ignore_value_definition "used_value")
          end);

    "a second apply does not take the first one's result as configured" >:: (fun _ ->
        with_roots (Some [ "main" ]) @@ fun () ->
        ignore (apply () : ReachableDefinitions.t option);
        Configuration.(set reachability_roots) (Some [ "dead" ]);
        ignore (apply () : ReachableDefinitions.t option);
        check_bool "dead, now a root" false (Configuration.should_ignore_function_definition "dead");
        check_bool "main, now unreachable" true (Configuration.should_ignore_function_definition "main"));
  ]


let test_suite =
  "reachable definitions" >::: [
    test_unreachable;
    test_roots;
    test_ignored;
    test_apply;
  ]

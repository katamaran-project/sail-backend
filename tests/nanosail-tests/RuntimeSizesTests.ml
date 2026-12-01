open Base
open OUnit2

module S             = Libsail.Ast
module R             = Libsail.Rewrites
module RuntimeSizes  = Nanosail.SailRewrites.RuntimeSizes
module Configuration = Nanosail.Configuration


(*
   Each test runs a function through Sail's type checker and RuntimeSizes.rewrite (enumerate-runtime-sizes),
   and compares its body with the body of the expected function, type-checked the same way
   (reusing EarlyReturnsTests' helpers: bodies are compared as Sail prints them, without casts).

   The functions have a size known only at run time, as sail-riscv's LOAD instruction has its width,
   a field of type {1, 2, 4, 8}: the statements that depend on it are copied once per value.
*)

let prelude : string list = [
  {| type bits('n) = bitvector('n) |};
  {| type word_width = {1, 2, 4, 8} |};
  {| register x1 : bits(64) |};
  {| register count : int |};
  {| val sail_zeros : forall 'n, 'n >= 0. int('n) -> bits('n) |};
  {| val sail_zero_extend : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m) |};
  {| val eq_int : forall 'n 'm. (int('n), int('m)) -> bool('n == 'm) |};
  {| val add_int : forall 'n 'm. (int('n), int('m)) -> int('n + 'm) |};
  {| val read_mem : forall 'n, 'n in {1, 2, 4, 8}. (bits(64), int('n)) -> bits(8 * 'n) |};
  {| union instruction = { LOAD : word_width, NOP : unit } |};
]

(* Runs the test with the settings, and restores them afterwards *)
let with_settings
    ~(enumeration : Configuration.RuntimeSizeEnumeration.t)
    ?(maximum     : int option)
    (test         : unit -> unit) : unit
  =
  let saved_enumeration = Configuration.(get runtime_size_enumeration)
  and saved_maximum     = Configuration.(get runtime_size_maximum_values)
  in
  Configuration.(set runtime_size_enumeration enumeration);
  Option.iter maximum ~f:(fun maximum -> Configuration.(set runtime_size_maximum_values maximum));
  Exn.protect ~f:test ~finally:(fun () ->
      Configuration.(set runtime_size_enumeration saved_enumeration);
      Configuration.(set runtime_size_maximum_values saved_maximum))

(* The definitions, type-checked, and with RuntimeSizes.rewrite if enumerate is true *)
let rewritten ~(enumerate : bool) (sources : string list) : Libsail.Type_check.typed_ast =
  (* a source is a val followed by its function; Sail parses one definition per string *)
  let split (source : string) : string list =
    match String.substr_index source ~pattern:"function " with
    | Some index -> [ String.prefix source index; String.drop_prefix source index ]
    | None       -> [ source ]
  in
  let ast, env = EarlyReturnsTests.type_check (prelude @ List.concat_map sources ~f:split)
  in
  if
    enumerate
  then
    fst @@ EarlyReturnsTests.run_rewrites (("enumerate_runtime_sizes", RuntimeSizes.rewrite) :: R.instantiate_rewrites [ ("recheck_defs", []) ]) ast env
  else
    ast

let all_functions = Configuration.RuntimeSizeEnumeration.AllFunctions

(* The function f defined by source becomes the function f defined by expected *)
let test
    ?(enumeration : Configuration.RuntimeSizeEnumeration.t = all_functions)
    ?(maximum     : int option)
    (name         : string)
    ~(source      : string)
    ~(expected    : string) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    with_settings ~enumeration ?maximum @@ fun () ->
      let actual   = EarlyReturnsTests.body_of "f" @@ rewritten ~enumerate:true [ source ]
      and expected = EarlyReturnsTests.body_of "f" @@ rewritten ~enumerate:false [ expected ]
      in
      assert_equal ~printer:Fn.id (EarlyReturnsTests.to_string expected) (EarlyReturnsTests.to_string actual)

(* The function f is left as it is; if a reason is given, it is the start of the reason recorded for f *)
let test_unchanged
    ?(enumeration : Configuration.RuntimeSizeEnumeration.t = all_functions)
    ?(maximum     : int option)
    ?(reason      : string option)
    (name         : string)
    ~(source      : string) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    with_settings ~enumeration ?maximum @@ fun () ->
      Base.Hashtbl.remove RuntimeSizes.failures "f";
      let before = EarlyReturnsTests.body_of "f" @@ rewritten ~enumerate:false [ source ]
      and after  = EarlyReturnsTests.body_of "f" @@ rewritten ~enumerate:true [ source ]
      in
      assert_equal ~printer:Fn.id (EarlyReturnsTests.to_string before) (EarlyReturnsTests.to_string after);
      match reason with
      | None        -> ()
      | Some reason -> begin
          match RuntimeSizes.failure_of "f" with
          | Some recorded -> assert_bool (Printf.sprintf "recorded reason: %s" recorded) (String.is_substring recorded ~substring:reason)
          | None          -> assert_failure "no reason recorded for f"
        end


let load = {|
  val f : (bits(64), word_width) -> bool
  function f(addr, width) = {
    let value = read_mem(addr, width);
    x1 = sail_zero_extend(value, 64);
    true
  } |}

let load_enumerated = {|
  val f : (bits(64), word_width) -> bool
  function f(addr, width) =
    if eq_int(width, 1) then { let value = read_mem(addr, 1); x1 = sail_zero_extend(value, 64); true }
    else if eq_int(width, 2) then { let value = read_mem(addr, 2); x1 = sail_zero_extend(value, 64); true }
    else if eq_int(width, 4) then { let value = read_mem(addr, 4); x1 = sail_zero_extend(value, 64); true }
    else if eq_int(width, 8) then { let value = read_mem(addr, 8); x1 = sail_zero_extend(value, 64); true }
    else { assert(false, "unreachable: width has no other value"); exit(()) } |}


let test_suite =
  "enumerate runtime sizes" >::: [
    "enumerated" >::: [
      test "a parameter of type {1, 2, 4, 8} used as a width"
        ~source:load
        ~expected:load_enumerated;

      test "the statements before the first use stay outside the copies"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) = {
            count = 1;
            x1 = sail_zero_extend(read_mem(addr, width), 64)
          } |}
        ~expected:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) = {
            count = 1;
            if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
            else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
            else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
            else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
            else { assert(false, "unreachable: width has no other value"); exit(()) }
          } |};

      test "the statements after the last use stay outside the copies"
        ~source:{|
          val f : (bits(64), word_width) -> int
          function f(addr, width) = {
            x1 = sail_zero_extend(read_mem(addr, width), 64);
            count = 2;
            3
          } |}
        ~expected:{|
          val f : (bits(64), word_width) -> int
          function f(addr, width) = {
            if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
            else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
            else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
            else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
            else { assert(false, "unreachable: width has no other value"); exit(()) };
            count = 2;
            3
          } |};

      test "a size bound by a match arm"
        ~source:{|
          val f : (bits(64), instruction) -> unit
          function f(addr, instr) = match instr {
            LOAD(width) => x1 = sail_zero_extend(read_mem(addr, width), 64),
            NOP()       => ()
          } |}
        ~expected:{|
          val f : (bits(64), instruction) -> unit
          function f(addr, instr) = match instr {
            LOAD(width) =>
              if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
              else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
              else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
              else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
              else { assert(false, "unreachable: width has no other value"); exit(()) },
            NOP() => ()
          } |};

      test "a listed function"
        ~enumeration:(Functions (Base.Set.of_list (module Base.String) [ "f" ]))
        ~source:load
        ~expected:load_enumerated;

      test "as many values as the maximum"
        ~maximum:4
        ~source:load
        ~expected:load_enumerated;
    ];

    "left as it is" >::: [
      test_unchanged "without enumerate-runtime-sizes"
        ~enumeration:Off
        ~source:load;

      test_unchanged "a function that is not listed"
        ~enumeration:(Functions (Base.Set.of_list (module Base.String) [ "g" ]))
        ~source:load;

      test_unchanged "a size used only as an integer"
        ~source:{|
          val f : word_width -> unit
          function f(width) = count = add_int(width, 1) |};

      test_unchanged "more values than the maximum"
        ~maximum:3
        ~reason:"can take 4 values, more than the maximum 3"
        ~source:load;

      test_unchanged "a variable bound again in the statements that use it"
        ~reason:"is bound again or assigned"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) = {
            let value = read_mem(addr, width);
            let width = 8;
            x1 = sail_zero_extend(value, 64);
            count = width
          } |};
    ];
  ]

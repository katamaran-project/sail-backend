open Base
open OUnit2

module S            = Libsail.Ast
module U            = Libsail.Ast_util
module R            = Libsail.Rewrites
module RuntimeSizes = Sail_katamaran_rewrites.RuntimeSizes


(*
   Each test runs a function f through Sail's type checker and RuntimeSizes.rewrite (enumerate-runtime-sizes),
   and compares the bodies of f and of the helpers it is split into with those of the expected functions,
   type-checked the same way (reusing EarlyReturnsTests' helpers: bodies are compared as Sail prints them,
   without casts), and the helpers' signatures with the expected val specs.

   The functions have sizes known only at run time, as sail-riscv's LOAD instruction has its width, a field of
   type {1, 2, 4, 8}, and as vmem_read_addr has the number of bytes before a page boundary.
*)

let prelude : string list = [
  {| type bits('n) = bitvector('n) |};
  {| type word_width = {1, 2, 4, 8} |};
  {| type wide_width = {1, 2, 4, 8, 16, 32, 64, 128, 256} |};
  {| type small_width = {1, 2} |};
  {| register x1 : bits(64) |};
  {| register count : int |};
  {| val sail_zeros : forall 'n, 'n >= 0. int('n) -> bits('n) |};
  {| val sail_zero_extend : forall 'n 'm, 'm >= 'n. (bits('n), int('m)) -> bits('m) |};
  {| val eq_int : forall 'n 'm. (int('n), int('m)) -> bool('n == 'm) |};
  {| val add_int : forall 'n 'm. (int('n), int('m)) -> int('n + 'm) |};
  {| val mult_atom : forall 'n 'm. (int('n), int('m)) -> int('n * 'm) |};
  {| val sub_int : (int, int) -> int |};
  {| val lteq_int : (int, int) -> bool |};
  {| overload operator * = { mult_atom } |};
  {| val read_mem : forall 'n, 'n in {1, 2, 4, 8}. (bits(64), int('n)) -> bits(8 * 'n) |};
  {| val bytes : forall 'n, 0 <= 'n <= 8. int('n) -> bits(8 * 'n) |};
  {| val pick : unit -> word_width |};
  {| val pick_four : unit -> {'n, 'n == 4. int('n)} |};
  {| val pick_any : unit -> {'n, 'n > 0. int('n)} |};
  {| val pick_int : unit -> int |};
  {| val split_four : unit -> {'p 'q, 0 < 'p <= 4 & 'p + 'q == 4. (int('p), int('q))} |};
  {| val split_width : forall 'w, 'w in {1, 2}. int('w) -> {'p, 0 < 'p <= 'w. int('p)} |};
  {| val append : forall 'n 'm. (bits('n), bits('m)) -> bits('n + 'm) |};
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
  (* a source is a val followed by its function (or only one of them); Sail parses one definition per string *)
  let split (source : string) : string list =
    match String.substr_index source ~pattern:"function " with
    | Some index -> List.filter [ String.prefix source index; String.drop_prefix source index ] ~f:(fun part -> not (String.is_empty (String.strip part)))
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

(* The type in the val spec of the function, as Sail prints it *)
let signature_of (name : string) (ast : Libsail.Type_check.typed_ast) : string option =
  List.find_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
      match definition with
      | DEF_val (VS_aux (VS_val_spec (TypSchm_aux (TypSchm_ts (quantifier, typ), _), identifier, _), _))
        when String.equal (U.string_of_id identifier) name ->
         Some (U.string_of_typquant quantifier ^ U.string_of_typ typ)
      | DEF_val _ | DEF_fundef _ | DEF_type _ | DEF_constraint _ | DEF_register _ | DEF_internal_mutrec _ | DEF_let _ | DEF_impl _
      | DEF_mapdef _ | DEF_outcome _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_instantiation _ | DEF_overload _
      | DEF_fixity _ | DEF_default _ | DEF_pragma _ -> None)

(* The names of the functions defined in the AST *)
let function_names (ast : Libsail.Type_check.typed_ast) : string list =
  List.filter_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
      match definition with
      | DEF_fundef fundef -> Some (U.string_of_id (U.id_of_fundef fundef))
      | DEF_val _ | DEF_type _ | DEF_constraint _ | DEF_register _ | DEF_internal_mutrec _ | DEF_let _ | DEF_impl _
      | DEF_mapdef _ | DEF_outcome _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_instantiation _ | DEF_overload _
      | DEF_fixity _ | DEF_default _ | DEF_pragma _ -> None)

let all_functions = Configuration.RuntimeSizeEnumeration.AllFunctions

(*
   The function f defined by source becomes the functions defined by expected: f (with the same signature),
   and the helpers named in expected, in that order, with the bodies and signatures given there (except the
   signatures of the functions in without_signatures)
*)
let test
    ?(enumeration : Configuration.RuntimeSizeEnumeration.t = all_functions)
    ?(maximum     : int option)
    ?(without_signatures : string list = [])
    (name         : string)
    ~(source      : string)
    ~(expected    : string list) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    with_settings ~enumeration ?maximum @@ fun () ->
      let actual   = rewritten ~enumerate:true [ source ]
      and expected = rewritten ~enumerate:false expected
      in
      let names = function_names expected
      in
      assert_equal ~msg:"the functions" ~printer:(String.concat ~sep:", ") names (List.filter (function_names actual) ~f:(List.mem names ~equal:String.equal));
      List.iter names ~f:(fun function_name ->
          assert_equal ~msg:("the body of " ^ function_name) ~printer:Fn.id
            (EarlyReturnsTests.to_string @@ EarlyReturnsTests.body_of function_name expected)
            (EarlyReturnsTests.to_string @@ EarlyReturnsTests.body_of function_name actual);
          if not (List.mem without_signatures function_name ~equal:String.equal) then
            assert_equal ~msg:("the signature of " ^ function_name) ~printer:(Option.value ~default:"none")
              (signature_of function_name expected)
              (signature_of function_name actual))

(* The function f is left as it is; if a reason is given, it is part of the reason recorded for f, otherwise none is recorded *)
let test_unchanged
    ?(enumeration : Configuration.RuntimeSizeEnumeration.t = all_functions)
    ?(maximum     : int option)
    ?(reason      : string option)
    (name         : string)
    ~(source      : string) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    with_settings ~enumeration ?maximum @@ fun () ->
      Base.Hashtbl.remove RuntimeSizes.failures "f";
      let before = rewritten ~enumerate:false [ source ]
      and after  = rewritten ~enumerate:true [ source ]
      in
      assert_equal ~printer:(String.concat ~sep:", ") (function_names before) (function_names after);
      assert_equal ~printer:Fn.id (EarlyReturnsTests.to_string @@ EarlyReturnsTests.body_of "f" before) (EarlyReturnsTests.to_string @@ EarlyReturnsTests.body_of "f" after);
      match reason with
      | None        -> assert_equal ~msg:"the reason recorded for f" ~printer:(Option.value ~default:"none") None (RuntimeSizes.failure_of "f")
      | Some reason -> begin
          match RuntimeSizes.failure_of "f" with
          | Some recorded -> assert_bool (Printf.sprintf "recorded reason: %s" recorded) (String.is_substring recorded ~substring:reason)
          | None          -> assert_failure "no reason recorded for f"
        end


(* LOAD: a parameter whose size is known only at run time, used as a width *)
let load = {|
  val f : (bits(64), word_width) -> bool
  function f(addr, width) = {
    let value = read_mem(addr, width);
    x1 = sail_zero_extend(value, 64);
    true
  } |}

(* f split into one helper per width *)
let load_split = [
  {| val f_width_1 : bits(64) -> bool
     function f_width_1(addr) = { let value = read_mem(addr, 1); x1 = sail_zero_extend(value, 64); true } |};
  {| val f_width_2 : bits(64) -> bool
     function f_width_2(addr) = { let value = read_mem(addr, 2); x1 = sail_zero_extend(value, 64); true } |};
  {| val f_width_4 : bits(64) -> bool
     function f_width_4(addr) = { let value = read_mem(addr, 4); x1 = sail_zero_extend(value, 64); true } |};
  {| val f_width_8 : bits(64) -> bool
     function f_width_8(addr) = { let value = read_mem(addr, 8); x1 = sail_zero_extend(value, 64); true } |};
  {| val f : (bits(64), word_width) -> bool
     function f(addr, width) =
       if eq_int(width, 1) then f_width_1(addr)
       else if eq_int(width, 2) then f_width_2(addr)
       else if eq_int(width, 4) then f_width_4(addr)
       else if eq_int(width, 8) then f_width_8(addr)
       else { assert(false, "unreachable: width has no other value"); exit(()) } |};
]


let test_suite =
  "enumerate runtime sizes" >::: [
    "split into helpers" >::: [
      test "a parameter of type {1, 2, 4, 8} used as a width"
        ~source:load
        ~expected:load_split;

      test "a listed function"
        ~enumeration:(Functions (Base.Set.of_list (module Base.String) [ "f" ]))
        ~source:load
        ~expected:load_split;

      test "as many values as the maximum"
        ~maximum:4
        ~source:load
        ~expected:load_split;

      (* the use of width as a width is where width != 1, but the dispatcher covers the parameter's type: 1 too *)
      test "a parameter first used as a width where a branch rules out a value"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) =
            if eq_int(width, 1) then count = 0
            else x1 = sail_zero_extend(read_mem(addr, width), 64) |}
        ~expected:[
          {| val f_width_1 : bits(64) -> unit
             function f_width_1(addr) = if eq_int(1, 1) then count = 0 else x1 = sail_zero_extend(read_mem(addr, 1), 64) |};
          {| val f_width_2 : bits(64) -> unit
             function f_width_2(addr) = if eq_int(2, 1) then count = 0 else x1 = sail_zero_extend(read_mem(addr, 2), 64) |};
          {| val f_width_4 : bits(64) -> unit
             function f_width_4(addr) = if eq_int(4, 1) then count = 0 else x1 = sail_zero_extend(read_mem(addr, 4), 64) |};
          {| val f_width_8 : bits(64) -> unit
             function f_width_8(addr) = if eq_int(8, 1) then count = 0 else x1 = sail_zero_extend(read_mem(addr, 8), 64) |};
          {| val f : (bits(64), word_width) -> unit
             function f(addr, width) =
               if eq_int(width, 1) then f_width_1(addr)
               else if eq_int(width, 2) then f_width_2(addr)
               else if eq_int(width, 4) then f_width_4(addr)
               else if eq_int(width, 8) then f_width_8(addr)
               else { assert(false, "unreachable: width has no other value"); exit(()) } |};
        ];

      (*
         The helpers call the dispatcher, which calls them. (Their parameter n keeps its type in the form Sail gives it
         in a val spec, int('ex#) with a fresh name: their signatures are not compared.)
      *)
      test "a recursive function"
        ~without_signatures:[ "f_width_1"; "f_width_2"; "f_width_4"; "f_width_8" ]
        ~source:{|
          val f : (int, word_width) -> unit
          function f(n, width) =
            if lteq_int(n, 0) then ()
            else { x1 = sail_zero_extend(read_mem(x1, width), 64); f(sub_int(n, 1), width) } |}
        ~expected:[
          {| val f : (int, word_width) -> unit |};
          {| val f_width_1 : int -> unit
             function f_width_1(n) = if lteq_int(n, 0) then () else { x1 = sail_zero_extend(read_mem(x1, 1), 64); f(sub_int(n, 1), 1) } |};
          {| val f_width_2 : int -> unit
             function f_width_2(n) = if lteq_int(n, 0) then () else { x1 = sail_zero_extend(read_mem(x1, 2), 64); f(sub_int(n, 1), 2) } |};
          {| val f_width_4 : int -> unit
             function f_width_4(n) = if lteq_int(n, 0) then () else { x1 = sail_zero_extend(read_mem(x1, 4), 64); f(sub_int(n, 1), 4) } |};
          {| val f_width_8 : int -> unit
             function f_width_8(n) = if lteq_int(n, 0) then () else { x1 = sail_zero_extend(read_mem(x1, 8), 64); f(sub_int(n, 1), 8) } |};
          {| function f(n, width) =
               if eq_int(width, 1) then f_width_1(n)
               else if eq_int(width, 2) then f_width_2(n)
               else if eq_int(width, 4) then f_width_4(n)
               else if eq_int(width, 8) then f_width_8(n)
               else { assert(false, "unreachable: width has no other value"); exit(()) } |};
        ];

      (*
         The helpers of a are split again on b. (f_a_1 and f_a_2 keep b's type in the form Sail gives it in a val spec,
         with a size variable of a fresh name: their signatures are not compared.)
      *)
      test "two parameters: the helpers are split again"
        ~without_signatures:[ "f_a_1"; "f_a_2" ]
        ~source:{|
          val f : (small_width, small_width) -> unit
          function f(a, b) = x1 = sail_zero_extend(append(read_mem(x1, a), read_mem(x1, b)), 64) |}
        ~expected:[
          {| val f_a_1_b_1 : unit -> unit
             function f_a_1_b_1() = x1 = sail_zero_extend(append(read_mem(x1, 1), read_mem(x1, 1)), 64) |};
          {| val f_a_1_b_2 : unit -> unit
             function f_a_1_b_2() = x1 = sail_zero_extend(append(read_mem(x1, 1), read_mem(x1, 2)), 64) |};
          {| val f_a_1 : small_width -> unit
             function f_a_1(b) =
               if eq_int(b, 1) then f_a_1_b_1()
               else if eq_int(b, 2) then f_a_1_b_2()
               else { assert(false, "unreachable: b has no other value"); exit(()) } |};
          {| val f_a_2_b_1 : unit -> unit
             function f_a_2_b_1() = x1 = sail_zero_extend(append(read_mem(x1, 2), read_mem(x1, 1)), 64) |};
          {| val f_a_2_b_2 : unit -> unit
             function f_a_2_b_2() = x1 = sail_zero_extend(append(read_mem(x1, 2), read_mem(x1, 2)), 64) |};
          {| val f_a_2 : small_width -> unit
             function f_a_2(b) =
               if eq_int(b, 1) then f_a_2_b_1()
               else if eq_int(b, 2) then f_a_2_b_2()
               else { assert(false, "unreachable: b has no other value"); exit(()) } |};
          {| val f : (small_width, small_width) -> unit
             function f(a, b) =
               if eq_int(a, 1) then f_a_1(b)
               else if eq_int(a, 2) then f_a_2(b)
               else { assert(false, "unreachable: a has no other value"); exit(()) } |};
        ];

      test "the only parameter: the helpers take unit"
        ~source:{|
          val f : word_width -> unit
          function f(width) = x1 = sail_zero_extend(read_mem(x1, width), 64) |}
        ~expected:[
          {| val f_width_1 : unit -> unit
             function f_width_1() = x1 = sail_zero_extend(read_mem(x1, 1), 64) |};
          {| val f_width_2 : unit -> unit
             function f_width_2() = x1 = sail_zero_extend(read_mem(x1, 2), 64) |};
          {| val f_width_4 : unit -> unit
             function f_width_4() = x1 = sail_zero_extend(read_mem(x1, 4), 64) |};
          {| val f_width_8 : unit -> unit
             function f_width_8() = x1 = sail_zero_extend(read_mem(x1, 8), 64) |};
          {| val f : word_width -> unit
             function f(width) =
               if eq_int(width, 1) then f_width_1()
               else if eq_int(width, 2) then f_width_2()
               else if eq_int(width, 4) then f_width_4()
               else if eq_int(width, 8) then f_width_8()
               else { assert(false, "unreachable: width has no other value"); exit(()) } |};
        ];

      (*
         The function's own size variable 'w is split on when a size inside depends on it: p can take the values
         1 and 2, but only 1 when 'w is 1. The helpers have 'w, and 8 * 'w, replaced by the value in their signatures.
      *)
      test "a parameter whose size variable a size inside depends on"
        ~source:{|
          val f : forall 'w, 'w in {1, 2}. int('w) -> bits(8 * 'w)
          function f(width) = {
            let p = split_width(width);
            sail_zero_extend(bytes(p), 8 * width)
          } |}
        ~expected:[
          {| val f_width_1 : unit -> bits(8)
             function f_width_1() = {
               let p = split_width(1);
               sail_zero_extend(bytes(1), 8 * 1)
             } |};
          {| val f_width_2 : unit -> bits(16)
             function f_width_2() = {
               let p = split_width(2);
               if eq_int(p, 1) then sail_zero_extend(bytes(1), 8 * 2)
               else if eq_int(p, 2) then sail_zero_extend(bytes(2), 8 * 2)
               else { assert(false, "unreachable: p has no other value"); exit(()) }
             } |};
          {| val f : forall 'w, 'w in {1, 2}. int('w) -> bits(8 * 'w)
             function f(width) =
               if eq_int(width, 1) then f_width_1()
               else if eq_int(width, 2) then f_width_2()
               else { assert(false, "unreachable: width has no other value"); exit(()) } |};
        ];
    ];

    "copied in place" >::: [
      (*
         width is bound again later, so f cannot be split (its helpers would put 1 in place of the inner width too);
         in place, the copies cover only the first statement, where width is the parameter
      *)
      test "a parameter of a function that cannot be split: a split that fails falls back to copies in place"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) = {
            x1 = sail_zero_extend(read_mem(addr, width), 64);
            let width = 8;
            count = width
          } |}
        ~expected:[
          {| val f : (bits(64), word_width) -> unit
             function f(addr, width) = {
               if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
               else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
               else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
               else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
               else { assert(false, "unreachable: width has no other value"); exit(()) };
               let width = 8;
               count = width
             } |};
        ];

      (* Sail gives the parameter the type int(2 * 'fv#ex): no size variable of f is its size, to replace in helpers *)
      test "a parameter whose size is not a size variable of the function"
        ~source:{|
          val f : (bits(64), {'n, 'n in {1, 2}. int(2 * 'n)}) -> unit
          function f(addr, width) = x1 = sail_zero_extend(read_mem(addr, width), 64) |}
        ~expected:[
          {| val f : (bits(64), {'n, 'n in {1, 2}. int(2 * 'n)}) -> unit
             function f(addr, width) =
               if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
               else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
               else { assert(false, "unreachable: width has no other value"); exit(()) } |};
        ];

      (* the dispatcher could not pass the wildcard parameter on to helpers *)
      test "a parameter of a function whose parameters are not all variables"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(_, width) = {
            count = 1;
            x1 = sail_zero_extend(read_mem(x1, width), 64)
          } |}
        ~expected:[
          {| val f : (bits(64), word_width) -> unit
             function f(_, width) = {
               count = 1;
               if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(x1, 1), 64)
               else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(x1, 2), 64)
               else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(x1, 4), 64)
               else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(x1, 8), 64)
               else { assert(false, "unreachable: width has no other value"); exit(()) }
             } |};
        ];

      test "a size bound by a let: the statements before the first use and after the last use stay outside the copies"
        ~source:{|
          val f : bits(64) -> int
          function f(addr) = {
            let width = pick();
            count = 1;
            x1 = sail_zero_extend(read_mem(addr, width), 64);
            count = 2;
            3
          } |}
        ~expected:[
          {| val f : bits(64) -> int
             function f(addr) = {
               let width = pick();
               count = 1;
               if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
               else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
               else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
               else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
               else { assert(false, "unreachable: width has no other value"); exit(()) };
               count = 2;
               3
             } |};
        ];

      test "a size bound by a match arm"
        ~source:{|
          val f : (bits(64), instruction) -> unit
          function f(addr, instr) = match instr {
            LOAD(width) => x1 = sail_zero_extend(read_mem(addr, width), 64),
            NOP()       => ()
          } |}
        ~expected:[
          {| val f : (bits(64), instruction) -> unit
             function f(addr, instr) = match instr {
               LOAD(width) =>
                 if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
                 else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
                 else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
                 else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
                 else { assert(false, "unreachable: width has no other value"); exit(()) },
               NOP() => ()
             } |};
        ];

      (*
         The outer w is an int (no copies); the inner w, bound by the arm, is a word_width used as a width. The outer w's
         size is its own, though the first use of a w in its scope is the inner one.
      *)
      test "a variable with the name of a variable bound inside its scope"
        ~source:{|
          val f : (bits(64), instruction) -> unit
          function f(addr, instr) = {
            let w = pick_int();
            match instr {
              LOAD(w) => x1 = sail_zero_extend(read_mem(addr, w), 64),
              NOP()   => ()
            };
            count = w
          } |}
        ~expected:[
          {| val f : (bits(64), instruction) -> unit
             function f(addr, instr) = {
               let w = pick_int();
               match instr {
                 LOAD(w) =>
                   if eq_int(w, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
                   else if eq_int(w, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
                   else if eq_int(w, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
                   else if eq_int(w, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
                   else { assert(false, "unreachable: w has no other value"); exit(()) },
                 NOP() => ()
               };
               count = w
             } |};
        ];

      test "uses only in the branches of an if: copies in each branch"
        ~source:{|
          val f : (bits(64), bool) -> unit
          function f(addr, low) = {
            let width = pick();
            if low then x1 = sail_zero_extend(read_mem(addr, width), 64)
            else count = 0
          } |}
        ~expected:[
          {| val f : (bits(64), bool) -> unit
             function f(addr, low) = {
               let width = pick();
               if low then {
                 if eq_int(width, 1) then x1 = sail_zero_extend(read_mem(addr, 1), 64)
                 else if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(addr, 2), 64)
                 else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(addr, 4), 64)
                 else if eq_int(width, 8) then x1 = sail_zero_extend(read_mem(addr, 8), 64)
                 else { assert(false, "unreachable: width has no other value"); exit(()) }
               } else count = 0
             } |};
        ];

      test "a size with one value: replaced without copies"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let width = pick_four();
            x1 = sail_zero_extend(read_mem(x1, width), 64)
          } |}
        ~expected:[
          {| val f : unit -> unit
             function f() = {
               let width = pick_four();
               x1 = sail_zero_extend(read_mem(x1, 4), 64)
             } |};
        ];

      test "a size with an if"
        ~source:{|
          val f : forall ('b : Bool). bool('b) -> unit
          function f(wide) = {
            let width = if wide then 4 else 2;
            x1 = sail_zero_extend(read_mem(x1, width), 64)
          } |}
        ~expected:[
          {| val f : forall ('b : Bool). bool('b) -> unit
             function f(wide) = {
               let width = if wide then 4 else 2;
               if eq_int(width, 2) then x1 = sail_zero_extend(read_mem(x1, 2), 64)
               else if eq_int(width, 4) then x1 = sail_zero_extend(read_mem(x1, 4), 64)
               else { assert(false, "unreachable: width has no other value"); exit(()) }
             } |};
        ];

      (* q is enumerated after p, inside each copy of the statement that uses both, where Sail knows it is 4 - p: one value each *)
      test "a size that another determines: enumerated inside the other's copies"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let (p, q) = split_four();
            x1 = sail_zero_extend(append(bytes(p), bytes(q)), 64)
          } |}
        ~expected:[
          {| val f : unit -> unit
             function f() = {
               let (p, q) = split_four();
               if eq_int(p, 1) then x1 = sail_zero_extend(append(bytes(1), bytes(3)), 64)
               else if eq_int(p, 2) then x1 = sail_zero_extend(append(bytes(2), bytes(2)), 64)
               else if eq_int(p, 3) then x1 = sail_zero_extend(append(bytes(3), bytes(1)), 64)
               else if eq_int(p, 4) then x1 = sail_zero_extend(append(bytes(4), bytes(0)), 64)
               else { assert(false, "unreachable: p has no other value"); exit(()) }
             } |};
        ];

      (* a let that names the size variables: 'p is a size of the let, not of the function, so it is known only at run time *)
      test "a size bound by a let that names its size variable"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let ('p, 'q) = split_four();
            x1 = sail_zero_extend(append(bytes(p), bytes(q)), 64)
          } |}
        ~expected:[
          {| val f : unit -> unit
             function f() = {
               let ('p, 'q) = split_four();
               if eq_int(p, 1) then x1 = sail_zero_extend(append(bytes(1), bytes(3)), 64)
               else if eq_int(p, 2) then x1 = sail_zero_extend(append(bytes(2), bytes(2)), 64)
               else if eq_int(p, 3) then x1 = sail_zero_extend(append(bytes(3), bytes(1)), 64)
               else if eq_int(p, 4) then x1 = sail_zero_extend(append(bytes(4), bytes(0)), 64)
               else { assert(false, "unreachable: p has no other value"); exit(()) }
             } |};
        ];

      (* the same, used in a loop: the copies hold the whole loop, with the var that it uses (a var is copied with its body) *)
      test "a size bound by a let that names its size variable, used in a loop"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let ('p, 'q) = split_four();
            var done : bool = false;
            repeat {
              x1 = sail_zero_extend(bytes(p), 64);
              done = true
            } until done
          } |}
        ~expected:[
          {| val f : unit -> unit
             function f() = {
               let ('p, 'q) = split_four();
               if eq_int(p, 1) then { var done : bool = false; repeat { x1 = sail_zero_extend(bytes(1), 64); done = true } until done }
               else if eq_int(p, 2) then { var done : bool = false; repeat { x1 = sail_zero_extend(bytes(2), 64); done = true } until done }
               else if eq_int(p, 3) then { var done : bool = false; repeat { x1 = sail_zero_extend(bytes(3), 64); done = true } until done }
               else if eq_int(p, 4) then { var done : bool = false; repeat { x1 = sail_zero_extend(bytes(4), 64); done = true } until done }
               else { assert(false, "unreachable: p has no other value"); exit(()) }
             } |};
        ];

      (* each copies its own statements: q's copies are not inside p's *)
      test "two sizes used in different statements: copied separately"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let (p, q) = split_four();
            x1 = sail_zero_extend(bytes(p), 64);
            x1 = sail_zero_extend(bytes(q), 64)
          } |}
        ~expected:[
          {| val f : unit -> unit
             function f() = {
               let (p, q) = split_four();
               if eq_int(p, 1) then x1 = sail_zero_extend(bytes(1), 64)
               else if eq_int(p, 2) then x1 = sail_zero_extend(bytes(2), 64)
               else if eq_int(p, 3) then x1 = sail_zero_extend(bytes(3), 64)
               else if eq_int(p, 4) then x1 = sail_zero_extend(bytes(4), 64)
               else { assert(false, "unreachable: p has no other value"); exit(()) };
               if eq_int(q, 0) then x1 = sail_zero_extend(bytes(0), 64)
               else if eq_int(q, 1) then x1 = sail_zero_extend(bytes(1), 64)
               else if eq_int(q, 2) then x1 = sail_zero_extend(bytes(2), 64)
               else if eq_int(q, 3) then x1 = sail_zero_extend(bytes(3), 64)
               else { assert(false, "unreachable: q has no other value"); exit(()) }
             } |};
        ];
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

      (* 'w is an implicit argument in Rocq; nothing inside depends on it *)
      test_unchanged "a parameter whose size is the function's size variable"
        ~source:{|
          val f : forall 'w, 'w in {1, 2, 4, 8}. (bits(64), int('w)) -> bits(8 * 'w)
          function f(addr, width) = read_mem(addr, width) |};

      (*
         offset has a size with an if, int(if 'n == 16 then 4 else 7), but no type other than an integer has that size as a
         part: field's type has another if. (Sail's float library has this shape, in float_compose_after_round.)
      *)
      test_unchanged "a size with an if that no other type has as a part"
        ~source:{|
          val f : forall 'n, 'n in {16, 32}. int('n) -> unit
          function f(n) = {
            let offset = if eq_int(n, 16) then 4 else 7;
            let field = sail_zeros(if eq_int(n, 16) then 5 else 8);
            count = offset
          } |};

      (* splitting fails (9 values), so the parameter is enumerated in place, which fails too: both reasons are given *)
      test_unchanged "a split that fails, and in place too"
        ~reason:"(splitting it into helpers: the size"
        ~source:{|
          val f : (bits(64), wide_width) -> unit
          function f(addr, width) = {
            let wide = sail_zero_extend(sail_zeros(width), 256);
            ()
          } |};

      (* the solver keeps finding values: the search stops after one more than the maximum *)
      test_unchanged "a size without an upper bound"
        ~reason:"can take more than 8 values"
        ~source:{|
          val f : unit -> unit
          function f() = {
            let n = pick_any();
            let v = sail_zeros(n);
            ()
          } |};

      test_unchanged "more values than the maximum"
        ~maximum:3
        ~reason:"can take more than 3 values"
        ~source:load;

      test_unchanged "a parameter bound again in the function"
        ~reason:"is bound again or assigned"
        ~source:{|
          val f : (bits(64), word_width) -> unit
          function f(addr, width) = {
            let value = read_mem(addr, width);
            let width = 8;
            x1 = sail_zero_extend(value, 64);
            count = width
          } |};

      test_unchanged "a variable bound again in the statements that use it"
        ~reason:"is bound again or assigned"
        ~source:{|
          val f : bits(64) -> unit
          function f(addr) = {
            let width = pick();
            let value = read_mem(addr, width);
            let width = 8;
            x1 = sail_zero_extend(value, 64);
            count = width
          } |};
    ];
  ]

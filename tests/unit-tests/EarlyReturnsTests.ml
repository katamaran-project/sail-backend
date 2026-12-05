open Base
open OUnit2

module S           = Libsail.Ast
module U           = Libsail.Ast_util
module R           = Libsail.Rewrites
module Rewriter    = Libsail.Rewriter
module EarlyReturns = Sail_katamaran_rewrites.EarlyReturns


(*
   Each test runs a function with returns through Sail's type checker and Sail's early_return rewrite,
   which leaves calls to early_return, then through EarlyReturns.rewrite and recheck_defs,
   and compares the function's body with the body of the expected function, which has no returns.
   Bodies are compared as Sail prints them, without type casts (Sail's rewrite casts returned values to the
   function's return type) and without blocks of a single expression.
*)

(* Definitions shared by the tests' functions *)
let prelude : string list = [
  {| default Order dec |};
  {| val internal_pick : forall ('a : Type). list('a) -> 'a |};
  {| union option('a : Type) = { Some : 'a, None : unit } |};
  {| val add : (int, int) -> int |};
  {| function add(x, y) = x |};
  {| val use : int -> unit |};
  {| function use(_) = () |};
  {| val check : int -> bool |};
  {| function check(x) = true |};
  {| enum color = { red, green, blue } |};
]

(* Parses and type-checks the definitions, each given as source; the result is the AST and its environment *)
let type_check (sources : string list) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t =
  let definitions, _ =
    List.fold (prelude @ sources) ~init:([], Libsail.Initial_check.initial_ctx) ~f:(fun (definitions, context) source ->
        let definitions', context' = Libsail.Initial_check.defs_of_string Stdlib.__POS__ context source
        in
        (definitions @ definitions', context'))
  in
  let typed_definitions, env =
    try Libsail.Type_check.check_defs Libsail.Type_check.initial_env definitions with
    | Libsail.Type_error.Type_error (location, error) ->
       assert_failure (Printf.sprintf "%s: %s" (Libsail.Reporting.loc_to_string location) (fst (Libsail.Type_error.string_of_type_error error)))
  in
  ({ Libsail.Ast_defs.defs = typed_definitions; comments = [] }, env)

let run_rewrites
    (rewrites : R.rewrite_sequence           )
    (ast      : Libsail.Type_check.typed_ast )
    (env      : Libsail.Type_check.Env.t     ) : Libsail.Type_check.typed_ast * Libsail.Type_check.Env.t
  =
  let effect_info = Libsail.Effects.infer_side_effects true ast
  in
  let _, ast, _, env = R.rewrite Libsail.Initial_check.initial_ctx effect_info env rewrites ast
  in
  (ast, env)

(* The definitions after Sail's early_return rewrite, and optionally EarlyReturns.rewrite *)
let rewritten ~(fold : bool) (sources : string list) : Libsail.Type_check.typed_ast =
  let ast, env = type_check sources
  in
  let ast, env = run_rewrites (R.instantiate_rewrites [ ("early_return", []); ("recheck_defs", []) ]) ast env
  in
  if
    fold
  then
    fst @@ run_rewrites (("fold_early_returns", EarlyReturns.rewrite) :: R.instantiate_rewrites [ ("recheck_defs", []) ]) ast env
  else
    ast

let body_of (name : string) (ast : Libsail.Type_check.typed_ast) : Libsail.Type_check.tannot S.exp =
  let bodies =
    List.filter_map ast.defs ~f:(fun (S.DEF_aux (definition, _)) ->
        match definition with
        | DEF_fundef (FD_aux (FD_function (_, _, clauses), _)) -> begin
            match clauses with
            | [ FCL_aux (FCL_funcl (identifier, Pat_aux (Pat_exp (_, body), _)), _) ] when String.equal (U.string_of_id identifier) name -> Some body
            | [ FCL_aux (FCL_funcl (_, Pat_aux (Pat_exp (_, _), _)), _) ]  -> None
            | [ FCL_aux (FCL_funcl (_, Pat_aux (Pat_when (_, _, _), _)), _) ] -> None
            | []                                                           -> None
            | _ :: _ :: _                                                  -> None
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
  match bodies with
  | [ body ] -> body
  | _        -> assert_failure (Printf.sprintf "no single function %s" name)

(* The body as Sail prints it, without casts *)
let to_string (body : 'a S.exp) : string =
  let without_casts =
    Rewriter.fold_exp
      {
        Rewriter.id_exp_alg with
        e_typ   = (fun (_, S.E_aux (inner, _)) -> inner);
        e_block = (fun statements ->
                     match statements with
                     | [ S.E_aux (single, _) ] -> single
                     | []                      -> S.E_block statements
                     | _ :: _ :: _             -> S.E_block statements);
      }
      body
  in
  String.split_on_chars ~on:[ ' '; '\n'; '\t' ] (U.string_of_exp without_casts)
  |> List.filter ~f:(Fn.non String.is_empty)
  |> String.concat ~sep:" "

let calls_early_return (body : 'a S.exp) : bool =
  String.is_substring (U.string_of_exp body) ~substring:"early_return"

(*
   The function f defined by source, with its returns, becomes the function f defined by expected, without returns.
   other_definitions are added to both.
*)
let test
    ?(other_definitions : string list = [])
    (name               : string          )
    ~(source            : string          )
    ~(expected          : string          ) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    let actual   = body_of "f" @@ rewritten ~fold:true (other_definitions @ [ source ])
    and expected = body_of "f" @@ rewritten ~fold:false (other_definitions @ [ expected ])
    in
    assert_equal ~printer:Fn.id (to_string expected) (to_string actual)

(* Sail's rewrite leaves a call to early_return in the function, and so does EarlyReturns.rewrite *)
let test_unchanged
    ?(other_definitions : string list = [])
    (name               : string          )
    ~(source            : string          ) =
  name >:: fun _ -> Libsail.Parmap.toplevel_handler @@ fun () ->
    let before = body_of "f" @@ rewritten ~fold:false (other_definitions @ [ source ])
    and after  = body_of "f" @@ rewritten ~fold:true (other_definitions @ [ source ])
    in
    assert_bool "Sail's rewrite should leave a call to early_return" (calls_early_return before);
    assert_equal ~printer:Fn.id (to_string before) (to_string after)


let val_f = {| val f : option(int) -> int |}

let test_suite =
  "early returns" >::: [
    "removed" >::: [
      test "return in one arm of a match, followed by more code"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            match x { Some(n) => return n, None() => () };
            use(1);
            2
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => n, None() => { use(1); 2 } } |};

      test "arm that is a block ending in unit"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            match x { Some(n) => return n, None() => { use(0); () } };
            2
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => n, None() => { use(0); (); 2 } } |};

      test "the rest goes into each arm that does not return"
        ~other_definitions:[ {| val f : color -> int |} ]
        ~source:{|
          function f(c) = {
            match c { red => return 0, green => use(1), blue => use(2) };
            3
          } |}
        ~expected:{|
          function f(c) =
            match c { red => 0, green => { use(1); 3 }, blue => { use(2); 3 } } |};

      test "the statements before the match stay"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            use(0);
            match x { Some(n) => return n, None() => () };
            2
          } |}
        ~expected:{|
          function f(x) = {
            use(0);
            match x { Some(n) => n, None() => 2 }
          } |};

      test "two matches with returns in a row"
        ~other_definitions:[ {| val f : (option(int), option(int)) -> int |} ]
        ~source:{|
          function f(x, y) = {
            match x { Some(n) => return n, None() => () };
            match y { Some(m) => return m, None() => () };
            0
          } |}
        ~expected:{|
          function f(x, y) =
            match x { Some(n) => n, None() => match y { Some(m) => m, None() => 0 } } |};

      test "return in an if inside an arm"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            match x { Some(n) => { if check(n) then return n; use(n) }, None() => () };
            0
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => if check(n) then n else { use(n); 0 }, None() => 0 } |};

      test "the rest after a return is dropped"
        ~other_definitions:[ {| val f : int -> int |} ]
        ~source:{|
          function f(x) = {
            return x;
            use(x);
            0
          } |}
        ~expected:{|
          function f(x) = x |};

      test "arm that exits does not take the rest"
        ~other_definitions:[ {| val f : color -> int |} ]
        ~source:{|
          function f(c) = {
            match c { red => return 0, green => (), blue => exit() };
            3
          } |}
        ~expected:{|
          function f(c) =
            match c { red => 0, green => 3, blue => exit() } |};

      test "return in the last statement of the body"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            use(0);
            match x { Some(n) => return n, None() => 0 }
          } |}
        ~expected:{|
          function f(x) = {
            use(0);
            match x { Some(n) => n, None() => 0 }
          } |};
    ];

    "in the value bound by a let" >::: [
      test "the let goes into each arm that does not return"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            let y : int = match x { Some(n) => return n, None() => 0 };
            add(y, 1)
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => n, None() => let y : int = 0 in add(y, 1) } |};

      test "the value is a block"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            let y : int = { use(1); match x { Some(n) => return n, None() => 0 } };
            add(y, 1)
          } |}
        ~expected:{|
          function f(x) = {
            use(1);
            match x { Some(n) => n, None() => let y : int = 0 in add(y, 1) }
          } |};

      test "an arm's variable that the let uses is renamed"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            let y : int = match x { Some(n) => add(n, 1), None() => return 0 };
            add(y, n)
          } |}
        ~expected:{|
          function f(x, n) =
            match x { Some(n_1) => let y : int = add(n_1, 1) in add(y, n), None() => 0 } |};

      test "two lets with returns"
        ~other_definitions:[ {| val f : (option(int), option(int)) -> int |} ]
        ~source:{|
          function f(x, z) = {
            let y : int = match x { Some(n) => return n, None() => 0 };
            let w : int = match z { Some(m) => return m, None() => 1 };
            add(y, w)
          } |}
        ~expected:{|
          function f(x, z) =
            match x {
              Some(n) => n,
              None() => let y : int = 0 in match z { Some(m) => m, None() => let w : int = 1 in add(y, w) }
            } |};

      test "a var"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            var y : int = match x { Some(n) => return n, None() => 0 };
            y = add(y, 1);
            y
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => n, None() => { var y : int = 0; y = add(y, 1); y } } |};

      test "a let followed by more code"
        ~other_definitions:[ val_f ]
        ~source:{|
          function f(x) = {
            (let y : int = match x { Some(n) => return n, None() => 0 } in use(y));
            3
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => n, None() => { (let y : int = 0 in use(y)); 3 } } |};
    ];

    "renaming" >::: [
      test "an arm's variable that the rest uses is renamed"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            match x { Some(n) => use(n), None() => return 0 };
            n
          } |}
        ~expected:{|
          function f(x, n) =
            match x { Some(n_1) => { use(n_1); n }, None() => 0 } |};

      test "an arm that returns keeps its variable"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            match x { Some(n) => return n, None() => () };
            n
          } |}
        ~expected:{|
          function f(x, n) =
            match x { Some(n) => n, None() => n } |};

      test "a variable the rest does not use keeps its name"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, k) = {
            match x { Some(n) => use(n), None() => return 0 };
            k
          } |}
        ~expected:{|
          function f(x, k) =
            match x { Some(n) => { use(n); k }, None() => 0 } |};

      test "a variable the rest binds again before using it keeps its name"
        ~other_definitions:[ {| val f : option(int) -> int |} ]
        ~source:{|
          function f(x) = {
            match x { Some(n) => use(n), None() => return 0 };
            let n : int = 1;
            n
          } |}
        ~expected:{|
          function f(x) =
            match x { Some(n) => { use(n); let n : int = 1 in n }, None() => 0 } |};

      test "the new name avoids names in use"
        ~other_definitions:[ {| val f : (option(int), int, int) -> int |} ]
        ~source:{|
          function f(x, n, n_1) = {
            match x { Some(n) => use(n), None() => return 0 };
            add(n, n_1)
          } |}
        ~expected:{|
          function f(x, n, n_1) =
            match x { Some(n_2) => { use(n_2); add(n, n_1) }, None() => 0 } |};

      test "the new name avoids top-level names"
        ~other_definitions:[ {| let n_1 : int = 5 |}; {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            match x { Some(n) => use(n), None() => return 0 };
            n
          } |}
        ~expected:{|
          function f(x, n) =
            match x { Some(n_2) => { use(n_2); n }, None() => 0 } |};

      test "a let's variable that the rest uses is renamed"
        ~other_definitions:[ {| val f : int -> int |} ]
        ~source:{|
          function f(n) = {
            (let n : int = 1 in { if check(n) then return n; use(n) });
            n
          } |}
        ~expected:{|
          function f(n) =
            let n_1 : int = 1 in if check(n_1) then n_1 else { use(n_1); n } |};

      test "the guard is renamed too"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            match x { Some(n) if check(n) => use(n), _ => return 0 };
            n
          } |}
        ~expected:{|
          function f(x, n) =
            match x { Some(n_1) if check(n_1) => { use(n_1); n }, _ => 0 } |};

      test "nested lets with returns take the first free name"
        ~other_definitions:[ {| val f : (option(int), int) -> int |} ]
        ~source:{|
          function f(x, n) = {
            let a : int = {
              let b : int = match x { Some(m) => m, None() => return 0 };
              match x { Some(n) => add(n, b), None() => return 1 }
            };
            add(a, n)
          } |}
        ~expected:{|
          function f(x, n) =
            match x {
              Some(m) => let b : int = m in match x { Some(n_1) => let a : int = add(n_1, b) in add(a, n), None() => 1 },
              None()  => 0
            } |};
    ];

    "left alone" >::: [
      test_unchanged "return inside a loop"
        ~source:{|
          function f(x : int) -> int = {
            foreach (i from 0 to 3) { if check(i) then return i };
            x
          } |};

      test_unchanged "return in the value assigned to a variable"
        ~source:{|
          function f(x : option(int)) -> int = {
            var y : int = 0;
            y = match x { Some(n) => return n, None() => 1 };
            y
          } |};

      (* moved into the arm, the let's 'k is the arm's 'k, not the function's *)
      test_unchanged "a function that does not type-check without its returns"
        ~other_definitions:[ {| val f : forall 'k, 'k >= 0. (option(int), int('k)) -> int |} ]
        ~source:{|
          function f(x, y) = {
            match x { Some(_ as int('k)) => use(y), None() => return 0 };
            let z : int('k) = y;
            z
          } |};
    ];
  ]

open Base
open OUnit2
open Nanosail


let int    = FExpr.mk_int
let str    = FExpr.mk_string
let list   = FExpr.mk_list
let app ?(positional = []) ?(keyword = []) head = FExpr.mk_application ~positional ~keyword head


let test_equal =
  let test (label, fexpr_1, fexpr_2, expected) =
    label >:: fun _ -> begin
        assert_equal
          ~printer:Bool.to_string
          expected
          (FExpr.equal fexpr_1 fexpr_2)
      end
  in
  "equal" >::: List.map ~f:test [
    ("same integer"              , int 1                                      , int 1                                      , true );
    ("different integers"        , int 1                                      , int 2                                      , false);
    ("integer and string"        , int 1                                      , str "1"                                    , false);
    ("bools"                     , FExpr.mk_bool true                         , FExpr.mk_bool false                        , false);
    ("nil"                       , FExpr.mk_nil                               , FExpr.mk_nil                               , true );
    ("nil and empty list"        , FExpr.mk_nil                               , list []                                    , false);
    ("same list"                 , list [int 1; int 2]                        , list [int 1; int 2]                        , true );
    ("list of other length"      , list [int 1; int 2]                        , list [int 1]                               , false);
    ("same application"          , app ~positional:[int 1] "F"                , app ~positional:[int 1] "F"                , true );
    ("different heads"           , app ~positional:[int 1] "F"                , app ~positional:[int 1] "G"                , false);
    ("different positionals"     , app ~positional:[int 1] "F"                , app ~positional:[int 2] "F"                , false);
    ("different keyword names"   , app ~keyword:[("k", int 1)] "F"            , app ~keyword:[("j", int 1)] "F"            , false);
    ("different keyword values"  , app ~keyword:[("k", int 1)] "F"            , app ~keyword:[("k", int 2)] "F"            , false);
    ("keyword order matters"     , app ~keyword:[("k", int 1); ("j", int 2)] "F", app ~keyword:[("j", int 2); ("k", int 1)] "F", false);
    ("positional vs keyword"     , app ~positional:[int 1] "F"                , app ~keyword:[("k", int 1)] "F"            , false);
  ]


(*
   pp_diff with a highlight that surrounds the highlighted part with stars,
   so that the expected output can be written down as a plain string.
   Whitespace is removed: these tests check what is highlighted, not the layout
   (pp puts every argument after the first on its own line).
*)
let diff ~(printed : FExpr.t) ~(compared_with : FExpr.t) : string =
  let highlight (document : PP.t) : PP.t =
    PP.horizontal [ PP.string "*"; document; PP.string "*" ]
  in
  String.filter ~f:(Fn.non Char.is_whitespace) @@ PP.to_string @@ FExpr.pp_diff highlight ~compared_with ~printed


let test_pp_diff =
  let test (label, printed, compared_with, expected) =
    label >:: fun _ -> begin
        assert_equal
          ~printer:(fun s -> "\n" ^ s)
          expected
          (diff ~printed ~compared_with)
      end
  in
  "pp_diff" >::: List.map ~f:test [
    (
      "equal integers are not highlighted",
      int 1,
      int 1,
      "1"
    );
    (
      "different integers are highlighted",
      int 1,
      int 2,
      "*1*"
    );
    (
      "different kinds are highlighted",
      int 1,
      str "1",
      "*1*"
    );
    (
      "equal applications",
      app ~positional:[int 1; int 2] "F",
      app ~positional:[int 1; int 2] "F",
      "F[1,2]"
    );
    (
      "only the differing argument",
      app ~positional:[int 1; int 2] "F",
      app ~positional:[int 1; int 3] "F",
      "F[1,*2*]"
    );
    (
      "different head",
      app ~positional:[int 1] "F",
      app ~positional:[int 1] "G",
      "*F*[1]"
    );
    (
      "missing positional argument",
      app ~positional:[int 1] "F",
      app ~positional:[int 1; int 2] "F",
      "F[1,*<missing>*]"
    );
    (
      "extra positional argument",
      app ~positional:[int 1; int 2] "F",
      app ~positional:[int 1] "F",
      "F[1,*2*]"
    );
    (
      "different keyword value",
      app ~keyword:[("k", int 1)] "F",
      app ~keyword:[("k", int 2)] "F",
      "F[k=*1*]"
    );
    (
      "different keyword name",
      app ~keyword:[("k", int 1)] "F",
      app ~keyword:[("j", int 1)] "F",
      "F[*k*=1]"
    );
    (
      "missing keyword argument",
      app ~keyword:[("k", int 1)] "F",
      app ~keyword:[("k", int 1); ("j", int 2)] "F",
      "F[k=1,*<missing>*=*<missing>*]"
    );
    (
      "nested difference",
      app ~positional:[app ~positional:[int 1; int 2] "G"] "F",
      app ~positional:[app ~positional:[int 1; int 3] "G"] "F",
      "F[G[1,*2*]]"
    );
    (
      "only the differing list element",
      list [int 1; int 2],
      list [int 1; int 3],
      "[1,*2*]"
    );
    (
      "list of other length is highlighted as a whole",
      list [int 1; int 2],
      list [int 1],
      "*[1,2]*"
    );
  ]


let test_suite =
  "fexpr" >::: [
    test_equal;
    test_pp_diff;
  ]

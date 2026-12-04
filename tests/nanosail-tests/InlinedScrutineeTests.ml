open Base
open OUnit2

module InlinedScrutinee = Nanosail.MuSailIR.Translation.InlinedScrutinee
module Statement        = Nanosail.Ast.Statement
module Expression       = Nanosail.Ast.Expression
module Type             = Nanosail.Ast.Type
module Identifier       = Nanosail.Ast.Identifier


(*
   MuSailIR.Translation.InlinedScrutinee.of_let: whether let x = S in match x { ... } is printed as match S { ... }.
   The tests use an enum

     enum color = { Red, Green }

   of_let does not look at the bound statement S itself; the descriptions write it as f().
*)

let id = Identifier.mk

let color : Type.t = Enum (id "color")

(* the statement x, a variable of type color *)
let variable (name : string) : Statement.t = Expression (Variable (id name, color))

(* match matched { Red => when_red, Green => when_green } *)
let match_color (matched : string) (when_red : Statement.t) (when_green : Statement.t) : Statement.match_pattern =
  MatchEnum {
    matched      = id matched;
    matched_type = id "color";
    cases        = Identifier.Map.of_alist_exn [ (id "Red", when_red); (id "Green", when_green) ];
  }

(* the constants Red and Green as statements *)
let red   : Statement.t = Expression (Enum { type_identifier = id "color"; constructor_identifier = id "Red" })
let green : Statement.t = Expression (Enum { type_identifier = id "color"; constructor_identifier = id "Green" })

let to_string (result : Statement.match_pattern option) : string =
  match result with
  | Some match_pattern -> Nanosail.FExpr.to_string @@ Statement.to_fexpr (Match match_pattern)
  | None               -> "the let stays"

let equal (result : Statement.match_pattern option) (result' : Statement.match_pattern option) : bool =
  Option.equal (fun match_pattern match_pattern' -> Statement.equal (Match match_pattern) (Match match_pattern')) result result'


let test_of_let =
  let test
      (description             : string                         )
      ?(binder                 : string = "x"                   )
      ?(binding_statement_type : Type.t = color                 )
      (body_statement          : Statement.t                    )
      (expected                : Statement.match_pattern option ) =
    description >:: fun _ -> begin
        assert_equal ~printer:to_string ~cmp:equal expected
          (InlinedScrutinee.of_let ~binder:(id binder) ~binding_statement_type ~body_statement)
      end
  in
  "of_let" >::: [
    test "let x = f() in match x { Red => Green, Green => Red } becomes a match on f()"
      (Match (match_color "x" green red))
      (Some (match_color "x" green red));

    test "the match may be wrapped in a location"
      (Located (Shared.dummy_location, Match (match_color "x" green red)))
      (Some (match_color "x" green red));

    test "a case that uses x keeps the let: match x { Red => x, Green => Red }"
      (Match (match_color "x" (variable "x") red))
      None;

    test "a match on another variable keeps the let: let x = f() in match y { ... }"
      (Match (match_color "y" green red))
      None;

    test "a body that is no match keeps the let"
      (variable "x")
      None;

    test "a match on unit keeps the let: it is printed as its only case"
      ~binding_statement_type:Unit
      (Match (MatchEnum { matched = id "x"; matched_type = id "unit"; cases = Identifier.Map.of_alist_exn [ (id "()", red) ] }))
      None;

    test "a width family keeps the let: its type gives the width, as in let x : ast(32) = f() in match x { ... }"
      ~binding_statement_type:(Application (Variant (id "ast"), [ NumericExpression (Constant (Z.of_int 32)) ]))
      (Match (MatchVariant { matched = id "x"; matched_type = id "ast"; cases = Identifier.Map.of_alist_exn [ (id "Nop", ([], red)) ] }))
      None;

    test "a case that binds its own x does not use the outer one: match x { Some(x) => x }"
      (Match (MatchVariant { matched = id "x"; matched_type = id "option"; cases = Identifier.Map.of_alist_exn [ (id "Some", ([ id "x" ], variable "x")) ] }))
      (Some (MatchVariant { matched = id "x"; matched_type = id "option"; cases = Identifier.Map.of_alist_exn [ (id "Some", ([ id "x" ], variable "x")) ] }));
  ]


let test_suite =
  "InlinedScrutinee" >::: [
    test_of_let;
  ]

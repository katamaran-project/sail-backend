(*
   Printing the parameters of width families (see Nanosail.Ast.TypeFamily), shared by unions (Variants) and records (Records).
   parameters is Nanosail.Ast.TypeFamily.parameters of the type: [ kid__m ] for S('m), [] for a type that is no family.
*)
open ExtBase


(* name applied to the parameters: Rs kid__m, MemoryOpResult_bits kid__n; name alone for a type that is no family *)
let applied_to_parameters (parameters : Nanosail.Ast.Identifier.t list) (name : PP.t) : PP.t =
  PP.separate_horizontally ~separator:PP.space (name :: List.map ~f:Identifier.pp parameters)


(* The parameters as binders of the type or its tag: (kid__m : nat) *)
let binders (parameters : Nanosail.Ast.Identifier.t list) : PP.t list =
  List.map parameters ~f:(fun parameter ->
      PP.(surround parens @@ separate_horizontally ~separator:space [ Identifier.pp parameter; colon; string "nat" ]))


(*
   The functions (constructors, projections) take the parameters implicitly, so that one writes MkS v, not MkS m v:
   #[global] Arguments MkS {kid__m}. for each; none for a type that is no family.
*)
let implicit_arguments (parameters : Nanosail.Ast.Identifier.t list) (function_identifiers : Nanosail.Ast.Identifier.t list) : PP.t list =
  match parameters with
  | []     -> []
  | _ :: _ -> begin
      List.map function_identifiers ~f:(fun function_identifier ->
          PP.string @@ Printf.sprintf "#[global] Arguments %s {%s}."
            (Nanosail.Ast.Identifier.to_string function_identifier)
            (String.concat ~sep:" " @@ List.map ~f:Nanosail.Ast.Identifier.to_string parameters))
    end


(*
   The tag as an argument of exp_union or of a match: Rs, or (Rs _) for a family, whose size Rocq infers
   from the type of the constructed or matched value
*)
let tag_argument (parameters : Nanosail.Ast.Identifier.t list) (tag : PP.t) : PP.t =
  match parameters with
  | []     -> tag
  | _ :: _ -> PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space (tag :: List.map parameters ~f:(fun _ -> PP.string "_"))

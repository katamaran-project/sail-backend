(*
   muSail functions, as the translation decides them: a Fun constructor (declaration) and the body of
   the function (definition). Rocq.ProgramModule prints them (FunDeclKit, FunDefKit).

     val f : forall 'n, 'n > 0. (bits('n), int) -> bits('n)

   is declared as

     identifier  f
     signature   {kid__n : nat} {H : IsTrue (0 <? Z.of_nat kid__n)%Z}     (see Nanosail.Ast.TypeLevelParameters)
     parameters  [ x : Bitvector (Size kid__n); i : Int ]
     result_type Bitvector (Size kid__n)

   A function with monomorphization requests, f('n) with 'n := 8 and 'n := 16, is two muSail functions,
   f_8 and f_16 (see Nanosail.Ast.Definition.Function.concrete_instances).
*)
open ExtBase

module Identifier = Nanosail.Ast.Identifier


type declaration =
  {
    identifier  : Identifier.t;
    signature   : Nanosail.Ast.TypeLevelParameters.signature;
    parameters  : (Identifier.t * Ty.t) list;
    result_type : Ty.t;
  }


(*
   The body of a function, with its declaration: the types of the declaration are decided inside the
   function, with the size variables of its signature bound (see Translation.decide_size).
   originals are the Sail definitions it comes from (its type constraint, then the function), which the
   generated code shows as comments; ast_dump the nanosail definitions, as titled FExprs, for the comment
   that the configuration annotate-functions-with-ast asks for.
*)
type definition =
  {
    declaration : declaration;
    body        : Stm.t;
    originals   : Sail.sail_definition list;
    ast_dump    : (string * FExpr.t) list Lazy.t;
  }


(* A Sail function: its own body, or those of its monomorphs; original is its Sail definition *)
type t =
  {
    identifier : Identifier.t;
    original   : Sail.sail_definition;
    instances  : definition list;
  }


let equal_kind (kind : Nanosail.Ast.Kind.t) (kind' : Nanosail.Ast.Kind.t) : bool =
  match kind, kind' with
  | Type, Type -> true
  | Int , Int  -> true
  | Bool, Bool -> true
  | Type, (Int | Bool)
  | Int , (Type | Bool)
  | Bool, (Type | Int) -> false


let equal_signature
    (signature  : Nanosail.Ast.TypeLevelParameters.signature)
    (signature' : Nanosail.Ast.TypeLevelParameters.signature) : bool
  =
  let equal_parameter ((identifier, kind) : Identifier.t * Nanosail.Ast.Kind.t) ((identifier', kind') : Identifier.t * Nanosail.Ast.Kind.t) : bool =
    Identifier.equal identifier identifier' && equal_kind kind kind'
  in
  List.equal equal_parameter signature.parameters signature'.parameters
  && List.equal Identifier.equal signature.inferable signature'.inferable
  && List.equal Nanosail.Ast.Numeric.Constraint.equal signature.hypotheses signature'.hypotheses


let equal_declaration (declaration : declaration) (declaration' : declaration) : bool =
  let equal_parameter ((identifier, typ) : Identifier.t * Ty.t) ((identifier', typ') : Identifier.t * Ty.t) : bool =
    Identifier.equal identifier identifier' && Ty.equal typ typ'
  in
  Identifier.equal declaration.identifier declaration'.identifier
  && equal_signature declaration.signature declaration'.signature
  && List.equal equal_parameter declaration.parameters declaration'.parameters
  && Ty.equal declaration.result_type declaration'.result_type


(* The Sail definitions and the AST dump are not compared: they only become comments *)
let equal_definition (definition : definition) (definition' : definition) : bool =
  equal_declaration definition.declaration definition'.declaration
  && Stm.equal definition.body definition'.body


let declaration_to_string (declaration : declaration) : string =
  let parameters =
    List.map declaration.parameters ~f:(fun (identifier, typ) -> Printf.sprintf "%s : %s" (Identifier.to_string identifier) (Ty.to_string typ))
  in
  Printf.sprintf "%s [%s] : %s"
    (Identifier.to_string declaration.identifier)
    (String.concat ~sep:"; " parameters)
    (Ty.to_string declaration.result_type)


let definition_to_string (definition : definition) : string =
  Printf.sprintf "%s := %s" (declaration_to_string definition.declaration) (Stm.to_string definition.body)

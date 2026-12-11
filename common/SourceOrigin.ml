(*

   What a part of the generated Rocq comes from, for the source map: a definition (a function's body,
   a type, a register or a value) and the Sail definitions it is translated from, or a statement and
   its Sail location.
   The printer annotates the documents it prints with origins (see PP.annotate_origin), and rendering
   reports where each one ended up (see PP.to_string_with_origins).

   PP's annotations hold origins, so this module cannot use PP, FExpr or SourceLocation, which all
   depend on PP: it has no to_fexpr or pp, and holds Sail's own definitions and locations. Those are
   converted to SourceLocations once, when the source map is written and the paths of the model are known.

*)
open ExtBase


module Kind = struct
  type t =
    | Body        (* a function's body *)
    | Type        (* a type definition, or the notation for an abbreviation *)
    | Register    (* a register's constructor in the inductive type Reg *)
    | Value       (* a top-level value *)

  let equal
      (kind_1 : t)
      (kind_2 : t) : bool
    =
    match kind_1, kind_2 with
    | Body,     Body     -> true
    | Type,     Type     -> true
    | Register, Register -> true
    | Value,    Value    -> true
    | Body,     (Type | Register | Value) -> false
    | Type,     (Body | Register | Value) -> false
    | Register, (Body | Type | Value)     -> false
    | Value,    (Body | Type | Register)  -> false

  (* as the source map writes it *)
  let to_string (kind : t) : string =
    match kind with
    | Body     -> "body"
    | Type     -> "type"
    | Register -> "register"
    | Value    -> "value"
end


(* What a reference refers to *)
module Target = struct
  type t =
    | Function     (* a function of the program: a call, its Fun constructor, its case in FunDef *)
    | Register     (* a register read or written *)
    | Type         (* a type: an enum, union, record or abbreviation, in a type or as a tag *)
    | Constructor  (* a constructor of an enum or a union, in a value or a pattern *)

  let equal
      (target_1 : t)
      (target_2 : t) : bool
    =
    match target_1, target_2 with
    | Function,    Function    -> true
    | Register,    Register    -> true
    | Type,        Type        -> true
    | Constructor, Constructor -> true
    | Function,    (Register | Type | Constructor) -> false
    | Register,    (Function | Type | Constructor) -> false
    | Type,        (Function | Register | Constructor) -> false
    | Constructor, (Function | Register | Type)     -> false
end


type t =
  | Definition of { kind : Kind.t; originals : Sail.sail_definition list }
    (* originals: the Sail definitions it is translated from, such as a function's val and function *)
  | Statement  of Libsail.Parse_ast.l
  | Reference  of { target : Target.t; name : string }
    (*
       a name that refers to a definition: name is its muSail identifier (Identifier.to_string), which
       the source map looks up in the program (a function's instance, or a register)
    *)


(* The role of the origin in the source map: body, type, register, value, statement or reference *)
let role (origin : t) : string =
  match origin with
  | Definition { kind; _ } -> Kind.to_string kind
  | Statement _            -> "statement"
  | Reference _            -> "reference"


let rec equal_location
    (location_1 : Libsail.Parse_ast.l)
    (location_2 : Libsail.Parse_ast.l) : bool
  =
  let equal_position
      (position_1 : Libsail.Sail_file.position)
      (position_2 : Libsail.Sail_file.position) : bool
    =
    Libsail.Sail_file.handle_equal position_1.pos_fname position_2.pos_fname
    && Int.equal position_1.pos_lnum position_2.pos_lnum
    && Int.equal position_1.pos_bol  position_2.pos_bol
    && Int.equal position_1.pos_cnum position_2.pos_cnum
  in
  match location_1, location_2 with
  | Unknown,                    Unknown                    -> true
  | Unique (mark_1, inner_1),   Unique (mark_2, inner_2)   -> Int.equal mark_1 mark_2 && equal_location inner_1 inner_2
  | Generated inner_1,          Generated inner_2          -> equal_location inner_1 inner_2
  | Hint (text_1, hint_1, inner_1), Hint (text_2, hint_2, inner_2) ->
    String.equal text_1 text_2 && equal_location hint_1 hint_2 && equal_location inner_1 inner_2
  | Range (start_1, stop_1),    Range (start_2, stop_2)    -> equal_position start_1 start_2 && equal_position stop_1 stop_2
  | Unknown,     (Unique _ | Generated _ | Hint _ | Range _)   -> false
  | Unique _,    (Unknown | Generated _ | Hint _ | Range _)    -> false
  | Generated _, (Unknown | Unique _ | Hint _ | Range _)       -> false
  | Hint _,      (Unknown | Unique _ | Generated _ | Range _)  -> false
  | Range _,     (Unknown | Unique _ | Generated _ | Hint _)   -> false


(* Two Sail definitions are taken to be the same if they are at the same location and define the same names *)
let equal_sail_definition
    (definition_1 : Sail.sail_definition)
    (definition_2 : Sail.sail_definition) : bool
  =
  let Libsail.Ast.DEF_aux (_, annotation_1) = definition_1
  and Libsail.Ast.DEF_aux (_, annotation_2) = definition_2
  in
  equal_location annotation_1.loc annotation_2.loc
  && Libsail.Ast_compare.IdSet.equal (Libsail.Ast_util.ids_of_def definition_1) (Libsail.Ast_util.ids_of_def definition_2)


let equal
    (origin_1 : t)
    (origin_2 : t) : bool
  =
  match origin_1, origin_2 with
  | Definition { kind = kind_1; originals = originals_1 }, Definition { kind = kind_2; originals = originals_2 } ->
    Kind.equal kind_1 kind_2 && List.equal equal_sail_definition originals_1 originals_2
  | Statement location_1, Statement location_2 -> equal_location location_1 location_2
  | Reference { target = target_1; name = name_1 }, Reference { target = target_2; name = name_2 } ->
    Target.equal target_1 target_2 && String.equal name_1 name_2
  | Definition _, (Statement _ | Reference _)  -> false
  | Statement _,  (Definition _ | Reference _) -> false
  | Reference _,  (Definition _ | Statement _) -> false

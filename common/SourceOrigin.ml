(*

   What a part of the generated Rocq comes from, for the source map: its role, and the Sail location.
   The printer annotates the documents it prints with origins (see PP.annotate_origin), and rendering
   reports where each one ended up (see PP.to_string_with_origins).

   PP's annotations hold origins, so this module cannot use PP, FExpr or SourceLocation, which all
   depend on PP: it has no to_fexpr or pp, and holds Sail's own location. That is converted to a
   SourceLocation once, when the source map is written and the paths of the model are known.

*)
open ExtBase


module Role = struct
  type t =
    | Body        (* a function's body *)
    | Type        (* a type definition, or the notation for an abbreviation *)
    | Statement   (* a statement inside a function's body *)
    | Register
    | Value       (* a top-level value *)
    | Reference   (* a mention of a definition elsewhere, such as its Fun constructor *)

  let equal
      (role_1 : t)
      (role_2 : t) : bool
    =
    match role_1, role_2 with
    | Body,      Body      -> true
    | Type,      Type      -> true
    | Statement, Statement -> true
    | Register,  Register  -> true
    | Value,     Value     -> true
    | Reference, Reference -> true
    | Body,      (Type | Statement | Register | Value | Reference) -> false
    | Type,      (Body | Statement | Register | Value | Reference) -> false
    | Statement, (Body | Type | Register | Value | Reference)      -> false
    | Register,  (Body | Type | Statement | Value | Reference)     -> false
    | Value,     (Body | Type | Statement | Register | Reference)  -> false
    | Reference, (Body | Type | Statement | Register | Value)      -> false

  (* as the source map writes it *)
  let to_string (role : t) : string =
    match role with
    | Body      -> "body"
    | Type      -> "type"
    | Statement -> "statement"
    | Register  -> "register"
    | Value     -> "value"
    | Reference -> "reference"
end


type t = {
  role     : Role.t;
  location : Libsail.Parse_ast.l;
}

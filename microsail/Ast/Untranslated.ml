(*
   A Sail definition that the translation into nanosail could not translate, with where it gave up:
   the OCaml file and line, the Sail location and a message. The generated code lists them in a comment
   (see Rocq.Untranslated).
*)

type t =
  {
    filename      : string             ;
    line_number   : int                ;
    sail_location : Libsail.Parse_ast.l;
    message       : string option      ;
  }

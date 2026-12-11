(*

   Where a piece of the program comes from in the Sail files, as the source map writes it.

   Sail's own location type (Libsail.Parse_ast.l) is a tree: a range in a file, wrapped in markers
   (Unique, Hint) and in Generated when Sail or a rewrite made the code. This module decides once
   what such a location means for the source map, and only that; the rest of the translator
   carries the result.

   - A range: start and end positions in one Sail file.
   - Generated from a range: the code was made by Sail or by a rewrite, from the code at that range.
     Generated inside Generated is the same as one Generated.
   - Unknown: no usable range. This includes a range in one of Sail's virtual files (such as EMPTY,
     which Sail uses for some definitions it generates), and a range whose ends are in different files.
     A location that is not exact is not given at all.

   Positions follow the conventions of the source map: lines count from 1, columns from 0 in bytes
   (as Sail's lexer and String.length count), and the end of a range is exclusive (Sail's lexer
   gives the position after the last character).

   Paths are written as SourcePaths.relative writes them: relative to the model's root, and
   <file.sail> for a file of Sail's library.

*)
open ExtBase


module Position = struct
  type t = {
    line   : int;   (* from 1 *)
    column : int;   (* from 0, in bytes *)
  }

  let equal
      (position_1 : t)
      (position_2 : t) : bool
    =
    Int.equal position_1.line position_2.line
    && Int.equal position_1.column position_2.column

  let compare
      (position_1 : t)
      (position_2 : t) : int
    =
    match Int.compare position_1.line position_2.line with
    | 0     -> Int.compare position_1.column position_2.column
    | order -> order

  let of_sail (position : Libsail.Sail_file.position) : t =
    {
      line   = position.pos_lnum;
      column = position.pos_cnum - position.pos_bol;
    }

  let to_string (position : t) : string =
    Printf.sprintf "%d:%d" position.line position.column

  let to_fexpr (position : t) : FExpr.t =
    FExpr.mk_application
      ~keyword:[
        ("line",   FExpr.mk_int position.line  );
        ("column", FExpr.mk_int position.column);
      ]
      "Position"
end


module Range = struct
  type t = {
    file    : string;       (* as SourcePaths.relative writes it *)
    library : bool;         (* whether the file is one of Sail's library *)
    start   : Position.t;
    stop    : Position.t;   (* exclusive *)
  }

  let equal
      (range_1 : t)
      (range_2 : t) : bool
    =
    String.equal range_1.file range_2.file
    && Bool.equal range_1.library range_2.library
    && Position.equal range_1.start range_2.start
    && Position.equal range_1.stop range_2.stop

  let to_string (range : t) : string =
    Printf.sprintf "%s:%s-%s" range.file (Position.to_string range.start) (Position.to_string range.stop)

  let to_fexpr (range : t) : FExpr.t =
    FExpr.mk_application
      ~keyword:[
        ("file",    FExpr.mk_string range.file   );
        ("library", FExpr.mk_bool range.library  );
        ("start",   Position.to_fexpr range.start);
        ("stop",    Position.to_fexpr range.stop );
      ]
      "Range"
end


type t =
  | Range     of Range.t
  | Generated of Range.t
  | Unknown


let equal
    (location_1 : t)
    (location_2 : t) : bool
  =
  match location_1, location_2 with
  | Range range_1,     Range range_2     -> Range.equal range_1 range_2
  | Generated range_1, Generated range_2 -> Range.equal range_1 range_2
  | Unknown,           Unknown           -> true
  | Range _,           (Generated _ | Unknown) -> false
  | Generated _,       (Range _ | Unknown)     -> false
  | Unknown,           (Range _ | Generated _) -> false


(* The range, whether it was written in the Sail files or generated from them *)
let range (location : t) : Range.t option =
  match location with
  | Range range     -> Some range
  | Generated range -> Some range
  | Unknown         -> None


let is_generated (location : t) : bool =
  match location with
  | Generated _ -> true
  | Range _     -> false
  | Unknown     -> false


let to_string (location : t) : string =
  match location with
  | Range range     -> Range.to_string range
  | Generated range -> Printf.sprintf "generated from %s" (Range.to_string range)
  | Unknown         -> "unknown location"


let to_fexpr (location : t) : FExpr.t =
  match location with
  | Range range     -> FExpr.mk_application ~positional:[ Range.to_fexpr range ] "SourceLocation:Range"
  | Generated range -> FExpr.mk_application ~positional:[ Range.to_fexpr range ] "SourceLocation:Generated"
  | Unknown         -> FExpr.mk_symbol "SourceLocation:Unknown"


let pp (location : t) : PP.t =
  PP.string @@ to_string location


(*
   The range between two positions of Sail's lexer, if both are in the same real file.
   The path of the file is written relative to the model (see SourcePaths.relative).
*)
let range_of_positions
    (paths : SourcePaths.t              )
    (start : Libsail.Sail_file.position)
    (stop  : Libsail.Sail_file.position) : Range.t option
  =
  if Libsail.Sail_file.handle_equal start.pos_fname stop.pos_fname
  then begin
    let path = Libsail.Sail_file.to_path start.pos_fname
    in
    let start = Position.of_sail start
    and stop  = Position.of_sail stop
    in
    (* a range whose end is before its start is not exact, for example one made from the start of one location and the end of an earlier one *)
    if Libsail.Sail_file.Path.is_virtual path || Position.compare start stop > 0
    then None
    else begin
      let path = Libsail.Sail_file.Path.to_string path
      in
      Some {
        file    = SourcePaths.relative paths path;
        library = SourcePaths.is_library_file ~library_directories:paths.library_directories path;
        start;
        stop;
      }
    end
  end
  else None


(*
   What a location of Sail means for the source map.

   - Unique (_, l): Sail's mark to tell otherwise equal locations apart; the location is l.
   - Hint (_, hint, l): l with a related location hint, used for error messages; the location is l.
   - Generated l: generated from l, if l has a range.
*)
let of_sail
    (paths    : SourcePaths.t       )
    (location : Libsail.Parse_ast.l) : t
  =
  let rec convert (location : Libsail.Parse_ast.l) : t =
    match location with
    | Unknown                 -> Unknown
    | Unique (_, location)    -> convert location
    | Hint (_, _, location)   -> convert location
    | Generated location      -> begin
        match convert location with
        | Range range     -> Generated range
        | Generated range -> Generated range
        | Unknown         -> Unknown
      end
    | Range (start, stop)     -> begin
        match range_of_positions paths start stop with
        | Some range -> Range range
        | None       -> Unknown
      end
  in
  convert location

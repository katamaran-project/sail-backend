(*

   The source map: a JSON file that links the generated Rocq to the Sail code it comes from, for
   tools such as an editor extension. The printer annotates what it prints with origins (see
   SourceOrigin); the templates report where each ended up (see OutputFile); this module turns
   that into the file, converting Sail's locations with SourcePaths once.

     {
       "version": 1,
       "generator": { "sail": "0.20.3" },
       "root": "/home/me/model",
       "library_directories": [ ".../sail/lib" ],
       "sources": [ { "path": "model/insts.sail" }, { "path": "<vector.sail>", "library": true } ],
       "outputs": [ "base.v", "machine.v" ],
       "definitions": [
         { "name": "execute_ADD", "kind": "function",
           "sail": [ { "source": 0, "start": { "line": 110, "column": 0 }, "end": { "line": 110, "column": 40 }, "kind": "val" },
                     { "source": 0, "start": { "line": 120, "column": 0 }, "end": { "line": 134, "column": 1 }, "kind": "function" } ] }
       ],
       "spans": [
         { "output": 1, "start": { "line": 512, "column": 0 }, "end": { "line": 540, "column": 0 }, "role": "body", "definition": 0 },
         { "output": 1, "start": { "line": 518, "column": 4 }, "end": { "line": 519, "column": 30 }, "role": "statement", "definition": 0,
           "sail": { "source": 0, "start": { "line": 125, "column": 4 }, "end": { "line": 125, "column": 31 } } }
       ],
       "untranslated": [ { "definition": 3, "reason": "...", "at": "Function.ml:1583" } ],
       "ignored": [ 4, 5 ]
     }

   Positions are { "line": ..., "column": ... }: lines from 1, columns from 0 in bytes, ends exclusive. A Sail range
   that a rewrite or Sail made from the code at that range has "generated": true. A definition's kind
   is that of its last Sail definition; each of its ranges has the kind of its own.

   The path of a source is relative to root, the model's root directory (see SourcePaths.relative),
   or <file> for a file of Sail's library, in one of library_directories; the paths of the outputs
   are relative to the directory in which Sail ran.

   - Definitions are in Sail order (by their first Sail range; those without one last, in the order
     they first appear); a definition is its list of Sail definitions, such as a function's val and
     function, so the monomorphs of a function share one.
   - A statement span points at the definition whose span encloses it. A statement whose location
     is unknown gets no span: it falls back to the enclosing statement's, which the editor finds.
   - A reference span (a called function, a register read or written, a function's Fun constructor
     and FunDef case, a type, a constructor of an enum or a union) points at the definition it refers
     to; a name the program does not define has none.
   - Spans are sorted by output, then by position, enclosing spans first.

*)
open ExtBase


let version = 1


(* A Sail definition's kind, as the map writes it: the keyword that starts it in Sail *)
let kind_of_sail_definition (definition : Sail.sail_definition) : string =
  let Libsail.Ast.DEF_aux (unwrapped_definition, _) = definition
  in
  match unwrapped_definition with
  | DEF_type _                 -> "type"
  | DEF_fundef _               -> "function"
  | DEF_mapdef _               -> "mapping"
  | DEF_impl _                 -> "impl"
  | DEF_let _                  -> "value"
  | DEF_val _                  -> "val"
  | DEF_outcome _              -> "outcome"
  | DEF_instantiation _        -> "instantiation"
  | DEF_fixity _               -> "fixity"
  | DEF_overload _             -> "overload"
  | DEF_default _              -> "default"
  | DEF_scattered _            -> "scattered"
  | DEF_measure _              -> "termination_measure"
  | DEF_loop_measures _        -> "termination_measure"
  | DEF_register _             -> "register"
  | DEF_internal_mutrec _      -> "mutual"
  | DEF_constraint _           -> "constraint"
  | DEF_pragma _               -> "pragma"


(* A name as the Sail code spells it: operator >_u, where Sail's string_of_id gives (operator >_u) *)
let string_of_id (Libsail.Ast.Id_aux (id, _) : Libsail.Ast.id) : string =
  match id with
  | Id name       -> name
  | Operator name -> "operator " ^ name
  | And_bool      -> "and_bool"   (* Sail's names for the builtins of && and || *)
  | Or_bool       -> "or_bool"


(* The names a Sail definition defines, such as x, y for let (x, y) = ...; None if it defines none *)
let name_of_sail_definition (definition : Sail.sail_definition) : string option =
  match Libsail.Ast_compare.IdSet.elements @@ Libsail.Ast_util.ids_of_def definition with
  | []  -> None
  | ids -> Some (String.concat ~sep:", " @@ List.map ids ~f:string_of_id)


let location_of_sail_definition (definition : Sail.sail_definition) : Libsail.Parse_ast.l =
  let Libsail.Ast.DEF_aux (_, annotation) = definition
  in
  annotation.loc


(* A range in a Sail file, and whether Sail or a rewrite generated the code from the code at the range *)
type sail_range = {
  range     : SourceLocation.Range.t;
  generated : bool;
}


let sail_range_of_location
    (paths    : SourcePaths.t      )
    (location : Libsail.Parse_ast.l) : sail_range option
  =
  match SourceLocation.of_sail paths location with
  | Range range     -> Some { range; generated = false }
  | Generated range -> Some { range; generated = true }
  | Unknown         -> None


(* A definition of the map: the Sail definitions it is translated from, with their ranges and kinds *)
type definition = {
  originals : Sail.sail_definition list;
  ranges    : (string * sail_range) list;
}


(*
   The key of a definition, to find it again: its Sail definitions, each by its kind, range and names.
   Two definitions of the same kind without ranges with the same names share a key, which is rare and harmless.
*)
let key_of_originals
    (paths     : SourcePaths.t            )
    (originals : Sail.sail_definition list) : string
  =
  String.concat ~sep:";" @@ List.map originals ~f:(fun (original : Sail.sail_definition) ->
      Printf.sprintf "%s %s %s"
        (kind_of_sail_definition original)
        (SourceLocation.to_string @@ SourceLocation.of_sail paths @@ location_of_sail_definition original)
        (Option.value ~default:"" @@ name_of_sail_definition original))


(* Collects the definitions, in the order they are first met, without duplicates *)
module Definitions = struct
  type t = {
    paths   : SourcePaths.t;
    table   : (string, definition) Base.Hashtbl.t;
    ordered : definition list;   (* last met first *)
  }

  let create (paths : SourcePaths.t) : t =
    { paths; table = Base.Hashtbl.create (module String); ordered = [] }

  let add
      (definitions : t                        )
      (originals   : Sail.sail_definition list) : t
    =
    let key = key_of_originals definitions.paths originals
    in
    (* a part without Sail definitions has no definition in the map *)
    if List.is_empty originals || Base.Hashtbl.mem definitions.table key
    then definitions
    else begin
      let definition =
        {
          originals;
          ranges = List.filter_map originals ~f:(fun original ->
              Option.map (sail_range_of_location definitions.paths (location_of_sail_definition original)) ~f:(fun range ->
                  (kind_of_sail_definition original, range)));
        }
      in
      Base.Hashtbl.set definitions.table ~key ~data:definition;
      { definitions with ordered = definition :: definitions.ordered }
    end

  (* In Sail order: by first range, those without one last; otherwise in the order they were met (stable) *)
  let sorted (definitions : t) : definition list =
    let compare_definitions (definition_1 : definition) (definition_2 : definition) : int =
      match definition_1.ranges, definition_2.ranges with
      | [],                 []                 -> 0
      | [],                 _ :: _             -> 1
      | _ :: _,             []                 -> -1
      | (_, range_1) :: _,  (_, range_2) :: _  -> begin
          match String.compare range_1.range.file range_2.range.file with
          | 0     -> SourceLocation.Position.compare range_1.range.start range_2.range.start
          | order -> order
        end
    in
    List.stable_sort ~compare:compare_definitions @@ List.rev definitions.ordered
end


(* Numbers the Sail files in the order they are first met *)
module Sources = struct
  type t = {
    table   : (string, int) Base.Hashtbl.t;
    ordered : SourceLocation.Range.t list;   (* a range of each file, last met first *)
  }

  let create () : t =
    { table = Base.Hashtbl.create (module String); ordered = [] }

  let index
      (sources : t                     )
      (range   : SourceLocation.Range.t) : t * int
    =
    match Base.Hashtbl.find sources.table range.file with
    | Some index -> (sources, index)
    | None       -> begin
        let index = Base.Hashtbl.length sources.table
        in
        Base.Hashtbl.set sources.table ~key:range.file ~data:index;
        ({ sources with ordered = range :: sources.ordered }, index)
      end

  let to_json (sources : t) : Yojson.Safe.t =
    `List begin
      List.map (List.rev sources.ordered) ~f:(fun (range : SourceLocation.Range.t) ->
          `Assoc begin
            List.build_list (fun { add; _ } ->
                add ("path", `String range.file);
                if range.library then add ("library", `Bool true))
          end)
    end
end


let position_to_json (position : SourceLocation.Position.t) : Yojson.Safe.t =
  `Assoc [ ("line", `Int position.line); ("column", `Int position.column) ]


(* A position of an output: Span counts lines from 0 *)
let output_position_to_json (position : Document.Span.Position.t) : Yojson.Safe.t =
  `Assoc [ ("line", `Int (position.line + 1)); ("column", `Int position.column) ]


let sail_range_to_json
    ?(kind   : string option)
    (sources : Sources.t    )
    (range   : sail_range   ) : Sources.t * Yojson.Safe.t
  =
  let sources, index = Sources.index sources range.range
  in
  let json =
    `Assoc begin
      List.build_list (fun { add; _ } ->
          add ("source", `Int index);
          add ("start",  position_to_json range.range.start);
          add ("end",    position_to_json range.range.stop);
          Option.iter kind ~f:(fun kind -> add ("kind", `String kind));
          if range.generated then add ("generated", `Bool true))
    end
  in
  (sources, json)


(*
   The Sail definitions that the names of references refer to (see SourceOrigin.Reference), by their
   muSail identifiers: each instance of a function (a monomorph f_8 has its own), each register, each
   type, and each constructor of an enum or a union (which refers to its type's definition)
*)
let reference_targets (program : Ast.Program.t) : SourceOrigin.Target.t -> string -> Sail.sail_definition list option =
  let functions    = Base.Hashtbl.create (module String)
  and registers    = Base.Hashtbl.create (module String)
  and types        = Base.Hashtbl.create (module String)
  and constructors = Base.Hashtbl.create (module String)
  in
  let add table (identifier : Identifier.t) (originals : Sail.sail_definition list) : unit =
    Base.Hashtbl.set table ~key:(Identifier.to_string identifier) ~data:originals
  in
  List.iter program.functions ~f:(fun ((_, function_) : Sail.sail_definition * Ast.Fun.t) ->
      List.iter function_.instances ~f:(fun (instance : Ast.Fun.definition) ->
          add functions instance.declaration.identifier instance.originals));
  List.iter program.registers ~f:(fun ((sail_definition, register) : Sail.sail_definition * Ast.Reg.t) ->
      add registers register.identifier [ sail_definition ]);
  List.iter program.type_definitions ~f:(fun ((sail_definition, type_definition) : Sail.sail_definition * Ast.TypeDef.t) ->
      add types (Ast.TypeDef.identifier type_definition) [ sail_definition ];
      let type_constructors : Identifier.t list =
        match type_definition with
        | Enum enum           -> enum.cases
        | Variant variant     -> List.map variant.constructors ~f:fst
        | Sum sum             -> [ sum.left.constructor_identifier; sum.right.constructor_identifier ]
        | Abbreviation _      -> []
        | Record _            -> []
      in
      List.iter type_constructors ~f:(fun constructor -> add constructors constructor [ sail_definition ]));
  fun (target : SourceOrigin.Target.t) (name : string) ->
    match target with
    | Function    -> Base.Hashtbl.find functions name
    | Register    -> Base.Hashtbl.find registers name
    | Type        -> Base.Hashtbl.find types name
    | Constructor -> Base.Hashtbl.find constructors name


(* The source map of the program, whose outputs are given with their spans *)
let to_json
    ~(paths      : SourcePaths.t          )
    ~(statements : bool                   )
    (program     : Ast.Program.t          )
    (outputs     : OutputFile.t list      ) : Yojson.Safe.t
  =
  let find_target = reference_targets program
  in
  (* a reference whose name is not in the program (a builtin, a foreign function) has none *)
  let originals_of_origin (origin : SourceOrigin.t) : Sail.sail_definition list option =
    match origin with
    | Definition { originals; _ }  -> Some originals
    | Statement _                  -> None
    | Reference { target; name }   -> find_target target name
  in
  (* the definitions: those printed, and those listed as untranslated or ignored *)
  let definitions =
    let all_spans = List.concat_map outputs ~f:(fun (output : OutputFile.t) -> output.spans)
    in
    let with_printed =
      List.fold all_spans ~init:(Definitions.create paths) ~f:(fun definitions (span : SourceOrigin.t Document.Span.t) ->
          match originals_of_origin span.origin with
          | Some originals -> Definitions.add definitions originals
          | None           -> definitions)
    in
    let with_untranslated =
      List.fold program.untranslated_definitions ~init:with_printed ~f:(fun definitions ((original, _) : Sail.sail_definition * Ast.Untranslated.t) ->
          Definitions.add definitions [ original ])
    in
    List.fold program.ignored_definitions ~init:with_untranslated ~f:(fun definitions (original : Sail.sail_definition) ->
        Definitions.add definitions [ original ])
  in
  let sorted_definitions = Definitions.sorted definitions
  in
  let definition_index =
    let indices = Base.Hashtbl.create (module String)
    in
    List.iteri sorted_definitions ~f:(fun (index : int) (definition : definition) ->
        Base.Hashtbl.set indices ~key:(key_of_originals paths definition.originals) ~data:index);
    fun (originals : Sail.sail_definition list) : int ->
      Base.Hashtbl.find_exn indices (key_of_originals paths originals)
  in
  (* the definitions, numbering their files first, so that the files are numbered in Sail order *)
  let sources, definitions_json =
    List.fold_map sorted_definitions ~init:(Sources.create ()) ~f:(fun sources (definition : definition) ->
        let sources, ranges_json =
          List.fold_map definition.ranges ~init:sources ~f:(fun sources ((kind, range) : string * sail_range) -> sail_range_to_json ~kind sources range)
        in
        let last_original = List.last_exn definition.originals
        in
        let json =
          `Assoc begin
            List.build_list (fun { add; _ } ->
                Option.iter (name_of_sail_definition last_original) ~f:(fun name -> add ("name", `String name));
                add ("kind", `String (kind_of_sail_definition last_original));
                add ("sail", `List ranges_json))
          end
        in
        (sources, json))
  in
  (*
     The spans of an output. The spans come sorted, enclosing spans first, so the enclosing definition
     of a statement is the innermost definition span still open at its start.
  *)
  let spans_of_output
      (sources      : Sources.t   )
      (output_index : int         )
      (output       : OutputFile.t) : Sources.t * Yojson.Safe.t list
    =
    let encloses (outer : SourceOrigin.t Document.Span.t) (inner : SourceOrigin.t Document.Span.t) : bool =
      Document.Span.Position.compare outer.start inner.start <= 0 && Document.Span.Position.compare inner.stop outer.stop <= 0
    in
    let span_json
        (span       : SourceOrigin.t Document.Span.t)
        (definition : int option                    )
        (sail       : Yojson.Safe.t option          ) : Yojson.Safe.t
      =
      `Assoc begin
        List.build_list (fun { add; _ } ->
            add ("output", `Int output_index);
            add ("start",  output_position_to_json span.start);
            add ("end",    output_position_to_json span.stop);
            add ("role",   `String (SourceOrigin.role span.origin));
            Option.iter definition ~f:(fun index -> add ("definition", `Int index));
            Option.iter sail ~f:(fun sail -> add ("sail", sail)))
      end
    in
    let (sources, _), spans_json =
      List.fold_map output.spans ~init:(sources, []) ~f:(fun (sources, open_definitions) (span : SourceOrigin.t Document.Span.t) ->
          let open_definitions =
            List.drop_while open_definitions ~f:(fun ((outer, _) : SourceOrigin.t Document.Span.t * int) -> not @@ encloses outer span)
          in
          match span.origin with
          (* a reference points at the definition it refers to; it encloses no statements *)
          | Reference { target; name } -> begin
              match find_target target name with
              | Some (_ :: _ as originals) -> ((sources, open_definitions), Some (span_json span (Some (definition_index originals)) None))
              | Some []                    -> ((sources, open_definitions), None)
              | None                       -> ((sources, open_definitions), None)
            end
          | Definition { originals = []; _ } -> ((sources, open_definitions), None)
          | Definition { originals; _ } -> begin
              let index = definition_index originals
              in
              ((sources, (span, index) :: open_definitions), Some (span_json span (Some index) None))
            end
          | Statement location -> begin
              let enclosing = Option.map (List.hd open_definitions) ~f:snd
              in
              match statements, sail_range_of_location paths location with
              | true, Some range -> begin
                  let sources, sail = sail_range_to_json sources range
                  in
                  ((sources, open_definitions), Some (span_json span enclosing (Some sail)))
                end
              | true,  None -> ((sources, open_definitions), None)
              | false, _    -> ((sources, open_definitions), None)
            end)
    in
    (sources, List.filter_opt spans_json)
  in
  let sources, spans_json =
    List.fold_mapi outputs ~init:sources ~f:(fun output_index sources output -> spans_of_output sources output_index output)
  in
  (* Sail can name the same directory twice (SAIL_DIR and its installation) *)
  let library_directories =
    List.rev @@ List.fold paths.library_directories ~init:[] ~f:(fun (directories : string list) (directory : string) ->
        if List.mem directories directory ~equal:String.equal then directories else directory :: directories)
  in
  let untranslated_json =
    List.map program.untranslated_definitions ~f:(fun ((original, untranslated) : Sail.sail_definition * Ast.Untranslated.t) ->
        `Assoc begin
          List.build_list (fun { add; _ } ->
              add ("definition", `Int (definition_index [ original ]));
              Option.iter untranslated.message ~f:(fun message -> add ("reason", `String message));
              add ("at", `String (Printf.sprintf "%s:%d" untranslated.filename untranslated.line_number)))
        end)
  and ignored_json =
    (* several ignored Sail definitions can be one definition of the map, such as Sail's own without a location *)
    let indices =
      List.fold program.ignored_definitions ~init:[] ~f:(fun (indices : int list) (original : Sail.sail_definition) ->
          let index = definition_index [ original ]
          in
          if List.mem indices index ~equal:Int.equal then indices else index :: indices)
    in
    List.map (List.rev indices) ~f:(fun (index : int) -> `Int index)
  in
  `Assoc [
    ("version",             `Int version);
    ("generator",           `Assoc [ ("sail", `String (Libsail.Version.to_string Libsail.Version.current)) ]);
    ("root",                `String (SourcePaths.root_directory paths));
    ("library_directories", `List (List.map library_directories ~f:(fun directory -> `String directory)));
    ("sources",             Sources.to_json sources);
    ("outputs",             `List (List.map outputs ~f:(fun (output : OutputFile.t) -> `String output.path)));
    ("definitions",         `List definitions_json);
    ("spans",               `List (List.concat spans_json));
    ("untranslated",        `List untranslated_json);
    ("ignored",             `List ignored_json);
  ]


(*
   Removes the source map of an earlier run, if the configuration asks for one (source-map), before
   the outputs are written: a translation that fails then leaves no map that points into other text
*)
let remove_if_configured () : unit =
  match Configuration.(get source_map) with
  | None      -> ()
  | Some file -> if Stdlib.Sys.file_exists file then Stdlib.Sys.remove file


(* Writes the source map, if the configuration asks for one (source-map) *)
let write_if_configured
    (paths   : SourcePaths.t    )
    (program : Ast.Program.t    )
    (outputs : OutputFile.t list) : unit
  =
  match Configuration.(get source_map) with
  | None      -> ()
  | Some file -> begin
      let statements = Configuration.(get source_map_statements)
      in
      Logging.info [%here] @@ lazy (PP.format "Writing the source map to %s" file);
      Yojson.Safe.to_file file @@ to_json ~paths ~statements program outputs
    end

(*

   The paths of the Sail files of a model, and how the translator writes them.

   Sail writes the paths of its files as it got them (absolute if the command line gives
   absolute paths) into the strings that its front end and rewrites make from source locations:
   __FILE__, __LOC__, the message of an assert without one, and the assert of a match that
   is not exhaustive ("Pattern match failure at ..."). The translator writes these paths
   relative to the model instead (see relative), so that the generated Rocq does not depend
   on where the Sail files are:

   - a file of Sail's library (included with $include <...>) as in its $include, <vector_dec.sail>;
   - any other file relative to the root of the model: the longest common directory of the
     model's files (the files of the definitions and expressions of the AST, other than the library's).

*)
open ExtBase


(*
   The components of a path, made absolute with current_directory if it is relative,
   without . and with .. resolved (without looking at the file system, so not through symbolic links).
*)
let components_of_path
    ~(current_directory : string)
    (path               : string) : string list
  =
  let absolute =
    if Stdlib.Filename.is_relative path then Stdlib.Filename.concat current_directory path else path
  in
  List.rev @@ List.fold (String.split absolute ~on:'/') ~init:[] ~f:(fun reversed component ->
      match component with
      | ""   -> reversed
      | "."  -> reversed
      | ".." -> Option.value ~default:[] @@ List.tl reversed
      | name -> name :: reversed
    )


let rec common_prefix (components_1 : string list) (components_2 : string list) : string list =
  match components_1, components_2 with
  | first_1 :: rest_1, first_2 :: rest_2 when String.equal first_1 first_2 -> first_1 :: common_prefix rest_1 rest_2
  | _ :: _, _ :: _ -> []
  | [], _          -> []
  | _ :: _, []     -> []


(* The longest common directory of files, given as components *)
let common_directory (files : string list list) : string list =
  let directory (file : string list) : string list =
    Option.value ~default:[] @@ List.drop_last file
  in
  match List.map files ~f:directory with
  | []                   -> []
  | first :: directories -> List.fold directories ~init:first ~f:common_prefix


(*
   The directories that hold Sail's library (the files included with $include <...>).
   Sail looks for them in $SAIL_DIR/lib, or else in the share/sail/lib directory of its
   installation, which is next to the share/libsail directory that holds its plugins.
*)
let library_directories () : string list =
  let from_environment =
    match Stdlib.Sys.getenv_opt "SAIL_DIR" with
    | Some sail_directory -> [ Stdlib.Filename.concat sail_directory "lib" ]
    | None                -> []
  and from_installation =
    (* each plugin directory is <prefix>/share/libsail/plugins *)
    List.map Libsail.Libsail_sites.Sites.plugins ~f:(fun plugin_directory ->
        let share_directory = Stdlib.Filename.dirname @@ Stdlib.Filename.dirname plugin_directory
        in
        Stdlib.Filename.concat (Stdlib.Filename.concat share_directory "sail") "lib"
      )
  in
  List.append from_environment from_installation


(* The path below directory, if path is in it *)
let path_in_directory ~(directory : string) (path : string) : string option =
  let directory =
    if String.is_suffix directory ~suffix:"/" then directory else directory ^ "/"
  in
  String.chop_prefix path ~prefix:directory


let is_in_directory ~(directory : string) (path : string) : bool =
  Option.is_some @@ path_in_directory ~directory path


let is_library_file
    ~(library_directories : string list)
    (path                 : string     ) : bool
  =
  List.exists library_directories ~f:(fun directory -> is_in_directory ~directory path)


(*
   The Sail file of a location, if any. A location in one of Sail's virtual files
   (e.g. EMPTY, which Sail uses for some definitions it generates, such as Mk_B for a bitfield B)
   does not count.
*)
let file_of_location (location : Libsail.Parse_ast.l) : string option =
  match Libsail.Reporting.loc_file location with
  | Some handle -> begin
      let path = Libsail.Sail_file.to_path handle
      in
      if Libsail.Sail_file.Path.is_virtual path
      then None
      else Some (Libsail.Sail_file.Path.to_string path)
    end
  | None -> None


(*
   The files of the definitions and expressions of an AST, each once.
   The expressions count too, since a file may have none of the definitions: after Sail merges
   a scattered function, the definition is at the declaration, and the files of the clauses have only
   their expressions (such as CHERIoT's cheri_insts.sail, with clauses of execute).
*)
let files_of_ast (ast : ('a, 'b) Libsail.Ast_defs.ast) : string list =
  let locations : Libsail.Parse_ast.l list ref = ref []
  in
  let expression_algebra =
    {
      Libsail.Rewriter.id_exp_alg with
      e_aux = (fun (expression, ((location, _) as annotation)) -> locations := location :: !locations; Libsail.Ast.E_aux (expression, annotation))
    }
  in
  let rewriters =
    { Libsail.Rewriter.rewriters_base with rewrite_exp = (fun _ expression -> Libsail.Rewriter.fold_exp expression_algebra expression) }
  in
  let _ : ('a, 'b) Libsail.Ast_defs.ast = Libsail.Rewriter.rewrite_ast_base rewriters ast
  in
  let definition_locations =
    List.map ast.defs ~f:(fun (Libsail.Ast.DEF_aux (_, annotation)) -> annotation.loc)
  in
  List.filter_map (List.append definition_locations !locations) ~f:file_of_location
  |> List.dedup_and_sort ~compare:String.compare


(* How to write the paths of a model's Sail files *)
type t = {
  current_directory   : string     ;   (* against which Sail's relative paths are resolved *)
  library_directories : string list;
  root                : string list;   (* the components of the model's root directory *)
  files               : string list;   (* the paths of the model's files, as Sail writes them *)
}


let make
    ~(current_directory   : string     )
    ~(library_directories : string list)
    (files                : string list) : t
  =
  let model_files =
    List.filter files ~f:(fun file -> not @@ is_library_file ~library_directories file)
  in
  let root =
    common_directory @@ List.map model_files ~f:(components_of_path ~current_directory)
  in
  { current_directory; library_directories; root; files }


let of_ast (ast : ('a, 'b) Libsail.Ast_defs.ast) : t =
  make
    ~current_directory:(Stdlib.Sys.getcwd ())
    ~library_directories:(library_directories ())
    (files_of_ast ast)


(* The model's root, as an absolute path: the directory that relative writes the model's paths relative to *)
let root_directory (paths : t) : string =
  "/" ^ String.concat ~sep:"/" paths.root


(* A path relative to the model: <file> for a file of Sail's library, and otherwise relative to the root *)
let relative
    (paths : t     )
    (path  : string) : string
  =
  match List.find_map paths.library_directories ~f:(fun directory -> path_in_directory ~directory path) with
  | Some library_path -> Printf.sprintf "<%s>" library_path
  | None              -> begin
      let rec below (root : string list) (components : string list) : string list =
        match root, components with
        | first_root :: rest_root, first :: rest when String.equal first_root first -> below rest_root rest
        | _ :: _, _ :: _ -> List.map root ~f:(fun _ -> "..") @ components
        | _ :: _, []     -> List.map root ~f:(fun _ -> "..")
        | [], _          -> components
      in
      String.concat ~sep:"/" @@ below paths.root @@ components_of_path ~current_directory:paths.current_directory path
    end


(* Whether a character can be part of a file name, so that a path next to it is part of a longer one *)
let is_file_name_character (character : char) : bool =
  Char.is_alphanum character || Char.equal character '_' || Char.equal character '-' || Char.equal character '/'


(*
   The text with the paths of the model's files in it written relative to the model (see relative).
   A path counts only as a whole: not preceded by a character of a file name or a dot,
   nor followed by a character of a file name, so that a.sail is not found in data.sail or a.sail-old.
   Of several paths at the same place, the longest counts.
*)
let rewrite_text
    (paths : t     )
    (text  : string) : string
  =
  let files =
    List.filter paths.files ~f:(fun file -> not @@ String.is_empty file)
    |> List.sort ~compare:(fun file_1 file_2 -> Int.compare (String.length file_2) (String.length file_1))
  in
  let length = String.length text
  in
  let starts_path (position : int) : bool =
    Int.equal position 0 || begin
      let previous = String.get text (position - 1)
      in
      not (is_file_name_character previous || Char.equal previous '.')
    end
  and ends_path (position : int) : bool =
    position >= length || not (is_file_name_character @@ String.get text position)
  in
  let file_at (position : int) : string option =
    if starts_path position
    then List.find files ~f:(fun file -> String.is_substring_at text ~pos:position ~substring:file && ends_path (position + String.length file))
    else None
  in
  let buffer = Buffer.create length
  in
  let rec scan (position : int) : unit =
    if position < length
    then begin
      match file_at position with
      | Some file -> begin
          Buffer.add_string buffer (relative paths file);
          scan (position + String.length file)
        end
      | None -> begin
          Buffer.add_char buffer (String.get text position);
          scan (position + 1)
        end
    end
  in
  if List.exists files ~f:(fun file -> String.is_substring text ~substring:file)
  then (scan 0; Buffer.contents buffer)
  else text


(*
   The paths of the model being translated, set by the plugin once Sail has checked the model,
   for the parts of the translation that write paths outside the AST (see Untranslated).
   Before, paths are written as Sail has them.
*)
let model : t option ref = ref None


let set_model (paths : t) : unit =
  model := Some paths


let rewrite_text_of_model (text : string) : string =
  match !model with
  | Some paths -> rewrite_text paths text
  | None       -> text

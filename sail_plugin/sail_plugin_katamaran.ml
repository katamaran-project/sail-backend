open Base


let configuration_file = ref None

(*
   By default, use all rewrites listed in Rewrites.katamaran_rewrites.
   Setting the environment variable REWRITES allow to only enable
   a prefix of these rewrites.
*)
let rewrites () =
  let rewrite_count =
    match Sys.getenv "REWRITES" with
    | None     -> List.length Rewrites.katamaran_rewrites
    | Some str -> Int.of_string str
  in
  List.take Rewrites.katamaran_rewrites rewrite_count


module CLI = struct
  module Arg = struct
    (*
       Flag.create would join the prefix and key using an underscore;
       we use override to keep the option name -katamaran-config
    *)
    let mk_option s =
      let words = String.split s ~on:' '
      in
      Libsail.Flag.create ~override:(String.concat ~sep:"-" ("katamaran" :: words)) s

    let config_file = mk_option "config"
  end
end


(*
   Command line options added to sail when the sail_katamaran_backend is loaded or installed.
*)
let katamaran_options = [
  (CLI.Arg.config_file,
   Stdlib.Arg.String (fun s -> configuration_file := Some s),
   "Specify configuration file");
]


(*
   Entry point for Katamaran target
*)
let katamaran_target
      (_     : string option                   )
      (state : Libsail.Interactive.State.istate)
  =
  match !configuration_file with
  | Some s -> begin
      Stdio.print_endline "Starting translation from Sail to nanoSail";
      (* start by reading the configuration, as it impacts how the following phases act *)
      Sail_katamaran_common.Configuration.load_configuration s;
      (* Sail has run the rewrites in Rewrites.katamaran_rewrites; the plugin's own come after *)
      let _context, ast, _effect_info, env =
        Libsail.Rewrites.rewrite state.ctx state.effect_info state.env Rewrites.plugin_rewrites state.ast
      in
      (* with translate-reachable-from, ignore what its roots do not reach in the rewritten program *)
      begin
        match Sail_katamaran_rewrites.ReachableDefinitions.apply ast with
        | Some unreachable -> Stdio.printf "Not translating what translate-reachable-from does not reach: %d functions and %d values\n"
                                (Set.length unreachable.functions) (Set.length unreachable.values)
        | None             -> ()
      end;
      (* the translation writes the paths of the model's files relative to the model *)
      let source_paths : Sail_katamaran_common.SourcePaths.t = Sail_katamaran_common.SourcePaths.of_ast ast
      in
      Sail_katamaran_common.SourcePaths.set_model source_paths;
      (* translate the Sail code into nanosail *)
      let translation : Nanosail.Ast.Program.t =
        Nanosail.SailToNanosail.translate ast env
      in
      Stdio.print_endline "Done with translation from Sail to nanoSail";
      Stdio.print_endline "Starting translation from nanoSail to muSail";
      (* translate the nanosail program into microsail, which the templates print *)
      let musail : Microsail.Ast.Program.t =
        let inline_abbreviations = Sail_katamaran_common.Configuration.(get inline_definitions_in_notations)
        in
        Nanosail.NanosailToMicrosail.of_program ~inline_abbreviations translation
      in
      (* how many statements have a Sail location, for the source map (logged at info level) *)
      Microsail.SourceMap.LocationCoverage.log source_paths musail;
      Microsail.SourceMap.Writer.remove_if_configured ();
      let outputs = Microsail.Templates.process musail
      in
      (* the source map, if the configuration asks for one (source-map) *)
      Microsail.SourceMap.Writer.write_if_configured source_paths musail outputs;
      Stdio.print_endline "Done with translation from nanoSail to muSail"
    end
  | None -> begin
      Stdio.print_endline "No configuration file specified; use --katamaran-config to specify one"
    end


(*
   Tell Sail about new Katamaran target
*)
let _ =
  Libsail.Target.register
    ~name:"katamaran"
    ~options:katamaran_options
    ~rewrites:(rewrites ())
    katamaran_target

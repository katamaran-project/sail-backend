open ExtBase

module Blocks  = Blocks
module Outputs = Outputs
module AdditionalFiles = AdditionalFiles

type katamaran = Rocq.Katamaran.katamaran


(* Rendering a template failed with the exception (and its backtrace), after the text so far *)
exception Failed_rendering of Outputs.text * exn * Base.Backtrace.t


(*
   The text of a template, given as a channel, with the spans of the origins in it: the lines outside
   blocks are copied, and each block is replaced by its text; each is followed by a line break
*)
let render_template
    (translation    : katamaran         )
    ~(template_name : string            )
    (input_channel  : Stdio.In_channel.t) : Outputs.text
  =
  let module Input = struct
    let next_line () =
      Stdio.In_channel.input_line input_channel

    let is_block_entry line =
      let left_delimiter =
        Configuration.(get template_block_left_delimiter)
      in
      String.equal (String.rstrip line) left_delimiter

    let is_block_exit line =
      let right_delimiter =
        Configuration.(get template_block_right_delimiter)
      in
      String.equal (String.rstrip line) right_delimiter
  end
  in
  (* the pieces of the output, last first *)
  let pieces : Outputs.text list ref = ref []
  in
  let add_line (line : Outputs.text) : unit =
    pieces := Document.SpannedText.of_string "\n" :: line :: !pieces
  in
  let process_out_of_block_line line =
    add_line @@ Document.SpannedText.of_string line
  and process_block lines =
    let contents = String.concat ~sep:"\n" lines
    in
    add_line @@ Outputs.render translation ~file:template_name contents
  in
  begin
    try
      Blocks.process_lines (module Input) ~process_out_of_block_line ~process_block
    with error -> begin
        let backtrace = Base.Backtrace.Exn.most_recent ()
        in
        raise (Failed_rendering (Document.SpannedText.concat @@ List.rev !pieces, error, backtrace))
      end
  end;
  Document.SpannedText.concat @@ List.rev !pieces


let is_rocq_file (file : string) : bool =
  String.is_suffix file ~suffix:".v"


(*
   What the output of a template ends with when the translation failed: a comment that says why and,
   in a Rocq file (rocq), a command that Rocq rejects, so that the output does not compile.
   what says when it failed, such as "while generating this file".
*)
let failure_lines
    ~(rocq  : bool  )
    ~(what  : string)
    (error  : exn   ) : string
  =
  let message = Base.Exn.to_string error
  in
  if rocq
  then begin
    (* Rocq comments nest and hold strings: comment delimiters and double quotes in the message would end the comment elsewhere *)
    let message =
      List.fold [ ("(*", "( *"); ("*)", "* )"); ("\"", "'") ] ~init:message ~f:(fun message (pattern, with_) ->
          String.substr_replace_all message ~pattern ~with_)
    in
    Printf.sprintf "\n(* The translation failed %s:\n   %s *)\nCheck translation_failed.\n" what message
  end
  else begin
    (* an HTML comment cannot hold -- *)
    let message = String.substr_replace_all message ~pattern:"--" ~with_:"- -"
    in
    Printf.sprintf "\n<!-- The translation failed %s:\n     %s -->\n" what message
  end


(* Processes a single template, given the names of the input and output files; returns the output with its spans *)
let process_template
    (translation : katamaran)
    (input_file  : string   )
    (output_file : string   ) : SourceMap.OutputFile.t
  =
  Logging.info [%here] @@ lazy (PP.format "Processing template %s -> %s" input_file output_file);
  AdditionalFiles.current_output_file := Some output_file;
  Outputs.start_template ();
  let output =
    try
      Stdio.In_channel.with_file ~binary:false input_file ~f:begin fun input_stream ->
        render_template translation ~template_name:input_file input_stream
      end
    with Failed_rendering (partial, error, backtrace) -> begin
        (* the output shows what was generated, but does not compile; the translation still fails *)
        Stdio.Out_channel.write_all output_file ~data:(partial.text ^ failure_lines ~rocq:(is_rocq_file output_file) ~what:"while generating this file" error);
        AdditionalFiles.current_output_file := None;
        Base.Exn.raise_with_original_backtrace error backtrace
      end
  in
  Stdio.Out_channel.write_all output_file ~data:output.text;
  AdditionalFiles.current_output_file := None;
  { path = output_file; spans = output.spans }


(* Processes all templates defined in the configuration; returns the files written, with their spans *)
let process (translation : Ast.Program.t) : SourceMap.OutputFile.t list =
  let sanitized_translation =
    new Rocq.Katamaran.katamaran translation
  in
  let templates = Configuration.(get template_translations)
  in
  AdditionalFiles.reset ();
  (*
     If a template fails, the outputs after it, and the files of preserve-file-structure, would keep
     the text of an earlier run: they are replaced by the failure, so that they do not compile either
  *)
  let rec process_templates (templates : Configuration.template_translation list) : SourceMap.OutputFile.t list =
    match templates with
    | [] -> []
    | { template_filename; output_filename } :: rest -> begin
        match process_template sanitized_translation template_filename output_filename with
        | output -> output :: process_templates rest
        | exception error -> begin
            let backtrace = Base.Backtrace.Exn.most_recent ()
            in
            List.iter rest ~f:(fun ({ output_filename; _ } : Configuration.template_translation) ->
                Stdio.Out_channel.write_all output_filename ~data:(failure_lines ~rocq:(is_rocq_file output_filename) ~what:"before generating this file" error));
            AdditionalFiles.replace_earlier_files ~failure:(failure_lines ~rocq:true ~what:"before generating this file" error);
            Base.Exn.raise_with_original_backtrace error backtrace
          end
      end
  in
  let template_outputs =
    process_templates templates
  in
  (* the files of preserve-file-structure, which need to know the outputs of all templates *)
  let additional_files =
    AdditionalFiles.write_all ()
  in
  template_outputs @ additional_files

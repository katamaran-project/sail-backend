open ExtBase

module Blocks  = Blocks
module Outputs = Outputs
module AdditionalFiles = AdditionalFiles

type katamaran = Rocq.Katamaran.katamaran


(* Rendering a template failed with the exception (and its backtrace), after the text so far *)
exception Failed_rendering of Outputs.text * exn * Stdlib.Printexc.raw_backtrace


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
        let backtrace = Stdlib.Printexc.get_raw_backtrace ()
        in
        raise (Failed_rendering (Document.SpannedText.concat @@ List.rev !pieces, error, backtrace))
      end
  end;
  Document.SpannedText.concat @@ List.rev !pieces


(*
   What the output of a template whose rendering failed ends with: a comment that says why, and a
   command that Rocq rejects, so that the output, which shows what was generated, does not compile
*)
let failure_lines (error : exn) : string =
  (* a star followed by a closing parenthesis in the message would end the comment early *)
  let message = String.substr_replace_all (Base.Exn.to_string error) ~pattern:"*)" ~with_:"* )"
  in
  Printf.sprintf "\n(* The translation failed while generating this file:\n   %s *)\nCheck translation_failed.\n" message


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
        Stdio.Out_channel.write_all output_file ~data:(partial.text ^ failure_lines error);
        AdditionalFiles.current_output_file := None;
        Stdlib.Printexc.raise_with_backtrace error backtrace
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
  let template_outputs =
    List.map ~f:(fun { template_filename; output_filename } -> process_template sanitized_translation template_filename output_filename) templates
  in
  (* the files of preserve-file-structure, which need to know the outputs of all templates *)
  let additional_files =
    AdditionalFiles.write_all ()
  in
  template_outputs @ additional_files

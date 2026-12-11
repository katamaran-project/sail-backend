(*
   A file that the translation wrote, with the spans of the origins in it, for the source map:
   a template's output, or a file of preserve-file-structure. The path is as the plugin wrote
   it, relative to the directory in which Sail runs; span positions are relative to the file.
*)
type t = {
  path  : string;
  spans : SourceOrigin.t Document.Span.t list;
}

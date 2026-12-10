open Base
open OUnit2


let test_components_of_path =
  let test (path : string) (expected : string list) =
    path >:: fun _ -> begin
        assert_equal
          ~printer:(String.concat ~sep:"/")
          ~cmp:(List.equal String.equal)
          expected
          (SourcePaths.components_of_path ~current_directory:"/work/model" path)
      end
  in
  "components_of_path" >::: [
    test "foo.sail"                  [ "work"; "model"; "foo.sail" ];
    test "./foo.sail"                [ "work"; "model"; "foo.sail" ];
    test "src/./foo.sail"            [ "work"; "model"; "src"; "foo.sail" ];
    test "../src/foo.sail"           [ "work"; "src"; "foo.sail" ];
    test "/abs//dir/../foo.sail"     [ "abs"; "foo.sail" ];
    test "/../foo.sail"              [ "foo.sail" ];
  ]



let test_file_of_location =
  let position_in (handle : Libsail.Sail_file.handle) : Libsail.Sail_file.position =
    { pos_fname = handle; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  let check (expected : string option) (location : Libsail.Parse_ast.l) : unit =
    assert_equal
      ~printer:(Option.value ~default:"<none>")
      ~cmp:(Option.equal String.equal)
      expected
      (SourcePaths.file_of_location location)
  in
  "file_of_location" >::: [
    "unknown location" >:: (fun _ -> check None Libsail.Parse_ast.Unknown);
    "Sail's virtual file EMPTY" >:: begin fun _ ->
      let position = position_in Libsail.Sail_file.dummy
      in
      check None (Libsail.Parse_ast.Range (position, position))
    end;
    "a Sail file, also through Generated" >:: begin fun _ ->
      let path = Stdlib.Filename.temp_file "source-paths" ".sail"
      in
      Stdio.Out_channel.write_all path ~data:"default Order dec\n";
      let position = position_in @@ Libsail.Sail_file.open_file (Libsail.Sail_file.Path.actual path)
      in
      check (Some path) (Libsail.Parse_ast.Range (position, position));
      check (Some path) (Libsail.Parse_ast.Generated (Libsail.Parse_ast.Range (position, position)));
      Stdlib.Sys.remove path
    end;
  ]



(* A model in /work/model, run from /work, with Sail's library in /opt/sail/lib *)
let paths (files : string list) : SourcePaths.t =
  SourcePaths.make ~current_directory:"/work" ~library_directories:[ "/opt/sail/lib" ] files


let cheriot_files : string list = [
  "/work/cheriot-sail/src/cheri_insts.sail";
  "/work/cheriot-sail/sail-riscv/model/riscv_types.sail";
  "/opt/sail/lib/vector_dec.sail";
]


let test_relative =
  let test (description : string) (files : string list) (path : string) (expected : string) =
    description >:: fun _ -> begin
        assert_equal ~printer:Fn.id expected (SourcePaths.relative (paths files) path)
      end
  in
  "relative" >::: [
    test "below the root"                    cheriot_files                         "/work/cheriot-sail/src/cheri_insts.sail"             "src/cheri_insts.sail";
    test "deeper below the root"             cheriot_files                         "/work/cheriot-sail/sail-riscv/model/riscv_types.sail" "sail-riscv/model/riscv_types.sail";
    test "library file"                      cheriot_files                         "/opt/sail/lib/vector_dec.sail"                       "<vector_dec.sail>";
    test "one file"                          [ "/work/model/model.sail" ]          "/work/model/model.sail"                              "model.sail";
    test "relative path"                     [ "model/model.sail" ]                "model/model.sail"                                    "model.sail";
    test "relative path with .."             [ "model/model.sail" ]                "model/src/../src/a.sail"                             "src/a.sail";
    test "outside the root"                  [ "model/src/a.sail"; "model/src/b.sail" ] "model/other/c.sail"                         "../other/c.sail";
    test "above the root"                    [ "model/src/a.sail" ]                "model/b.sail"                                        "../b.sail";
  ]


let test_root_directory =
  let test (description : string) (files : string list) (expected : string) =
    description >:: fun _ -> begin
        assert_equal ~printer:Fn.id expected (SourcePaths.root_directory (paths files))
      end
  in
  "root_directory" >::: [
    test "the common directory of the model's files, without the library's" cheriot_files            "/work/cheriot-sail";
    test "relative to the current directory"                                [ "model/model.sail" ]   "/work/model";
    test "no files"                                                         []                       "/";
  ]


let test_rewrite_text =
  let test (description : string) (text : string) (expected : string) =
    description >:: fun _ -> begin
        assert_equal ~printer:Fn.id expected (SourcePaths.rewrite_text (paths cheriot_files) text)
      end
  in
  "rewrite_text" >::: [
    test "file name"                         "/work/cheriot-sail/src/cheri_insts.sail"                                "src/cheri_insts.sail";
    test "location"                          "/work/cheriot-sail/src/cheri_insts.sail:688.40-688.41"                  "src/cheri_insts.sail:688.40-688.41";
    test "inside a message"                  "Pattern match failure at /opt/sail/lib/vector_dec.sail:4.2-9.3"         "Pattern match failure at <vector_dec.sail>:4.2-9.3";
    test "twice"                             "/opt/sail/lib/vector_dec.sail, /opt/sail/lib/vector_dec.sail"           "<vector_dec.sail>, <vector_dec.sail>";
    test "no path"                           "failure"                                                               "failure";
    test "other file"                        "/work/cheriot-sail/src/other.sail:1.1-1.2"                              "/work/cheriot-sail/src/other.sail:1.1-1.2";
    test "part of a longer path"             "/x/work/cheriot-sail/src/cheri_insts.sail"                              "/x/work/cheriot-sail/src/cheri_insts.sail";
    test "followed by more of a name"        "/work/cheriot-sail/src/cheri_insts.sail-old"                            "/work/cheriot-sail/src/cheri_insts.sail-old";
    "relative file in a longer name" >:: begin fun _ ->
      let paths = SourcePaths.make ~current_directory:"/work" ~library_directories:[] [ "model/a.sail" ]
      in
      assert_equal ~printer:Fn.id "data.sail, a.sail" (SourcePaths.rewrite_text paths "data.sail, model/a.sail")
    end;
    "longest path first" >:: begin fun _ ->
      let paths = SourcePaths.make ~current_directory:"/work" ~library_directories:[] [ "/m/a.sail"; "/m/a.sail.d/b.sail" ]
      in
      assert_equal ~printer:Fn.id "a.sail.d/b.sail" (SourcePaths.rewrite_text paths "/m/a.sail.d/b.sail")
    end;
  ]


let test_suite =
  "source paths" >::: [
    test_components_of_path;
    test_file_of_location;
    test_relative;
    test_root_directory;
    test_rewrite_text;
  ]

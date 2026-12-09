open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = GenerationContext


let genblock loc label doc =
  GC.generation_block loc label doc


(*
   The libraries the program needs, the output program-requires. They must come before the Require of base:
   a library imported after base hides the generated names of the same name (stdpp has size, Half and Empty;
   Stdlib's lists have In). So the program prelude does not require them; a template puts program-requires
   above its Require of base, and the files of preserve-file-structure start with them (see AdditionalFiles).
*)
let pp_program_requires () : PP.t =
  let coq_imports =
    List.build_list (fun { add; _ } ->
        if Configuration.(get pretty_print_lists) then add "Lists.List";
        add "Classes.EquivDec";
        add "Strings.String";
        add "ZArith.BinInt"
      )
  in
  PP.(paragraphs [
      PP.annotate [%here] @@ Coq.pp_require ~from:(Some "Stdlib"   ) ~mode:(Some Coq.Import) coq_imports;
      PP.annotate [%here] @@ Coq.pp_require ~from:(Some "Katamaran") ~mode:(Some Coq.Import) [ "Semantics.Registers"; "Bitvector"; "Program" ];
      PP.annotate [%here] @@ Coq.pp_require ~from:(Some "stdpp"    ) ~mode:(Some Coq.Import) [ "finite" ];
      PP.annotate [%here] @@ Coq.pp_require ~from:(Some "Equations") ~mode:(Some Coq.Import) [ "Equations" ];
    ])


(* The modules imported here hold only notations, so they cannot hide generated names *)
let pp_imports () : PP.t =
  let imports =
    List.build_list (fun { add; _ } ->
        add "ctx.notations";
        add "ctx.resolution";
        add "env.notations";
        add "bv.notations";
        if Configuration.(get pretty_print_lists) then add "ListNotations";
      )
  in
  PP.annotate [%here] @@ Coq.pp_imports imports


let pp_open_scopes () : PP.t =
  let scopes =
    List.build_list (fun { add; _ } ->
        add "string_scope";
        add "list_scope";
      )
  in
  PP.annotate [%here] @@ Coq.pp_open_scopes scopes


let pp_import_base () : PP.t =
  PP.annotate [%here] @@ Coq.pp_imports [ Configuration.(get base_name) ]


let generate_program_prelude () : PP.t GC.t =
  GC.return begin
      PP.annotate [%here] begin
          PP.paragraphs [
              pp_imports ();
              pp_open_scopes ();
              pp_import_base ();
            ]
        end
    end


(*
   stm_bindfree of each body, by vm_compute. The bodies that decide a branch in Rocq
   (see Nanosail.Ast.TypeLevelParameters.specialised_functions) are unfolded and the decisions case-split first.
*)
let fundef_bindfree
    ?(qualifier            : Identifier.t -> string option = fun _ -> None)
    (specialised_functions : Identifier.t list                             ) : string
  =
  let specialised =
    specialised_functions
    |> List.map ~f:(fun (function_name : Identifier.t) ->
        let identifier = Identifier.to_string @@ Identifier.add_prefix "fun_" function_name
        in
        match qualifier function_name with
        | Some library -> library ^ "." ^ identifier
        | None         -> identifier
      )
  in
  let proof =
    match specialised with
    | [] -> "Proof. destruct f; now vm_compute. Qed."
    | _ :: _ -> begin
        String.concat ~sep:"\n" [
          "Proof.";
          "    destruct f; cbv [FunDef " ^ String.concat ~sep:" " specialised ^ "];";
          "      repeat match goal with";
          "             | |- context [PeanoNat.Nat.eq_dec ?a ?b] => destruct (PeanoNat.Nat.eq_dec a b)";
          "             | |- context [sail_decide ?b] => destruct (sail_decide b)";
          "             end;";
          "      now vm_compute.";
          "  Qed.";
        ]
      end
  in
  "  Lemma fundef_bindfree (Δ : PCtx) (τ : Ty) (f : Fun Δ τ) :\n    stm_bindfree (FunDef f).\n  " ^ proof


(*
   ProgramMixin and the call graph, which close the program module. specialised_functions are the
   functions whose bodies decide a branch in Rocq (see Ast.Program).
*)
let pp_program_mixin_and_call_graph
    ?(qualifier            : Identifier.t -> string option = fun _ -> None)
    (specialised_functions : Identifier.t list                             ) : PP.t
  =
  let base_identifier = Configuration.(get base_name)
  in
  PP.paragraphs [
    PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Include ProgramMixin " ^ base_identifier;
    PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Import callgraph.

"
      ^ fundef_bindfree ~qualifier specialised_functions ^ "

  Definition 𝑭_call_graph := generic_call_graph.
  Lemma 𝑭_call_graph_wellformed : CallGraphWellFormed 𝑭_call_graph.
  Proof. apply generic_call_graph_wellformed, fundef_bindfree. Qed.

  Definition 𝑭_accessible {Δ τ} (f : 𝑭 Δ τ) : option (Accessible 𝑭_call_graph f) :=
    None";
  ]


let pp_program_module (program : Ast.Program.t) : PP.t GC.t =
  genblock [%here] "Program Module" begin
    let mode            = Some Coq.Import
    and identifier      = Configuration.(get program_name)
    and base_identifier = Configuration.(get base_name)
    in
    let module_types    = [ PP.separate_horizontally ~separator:PP.space [ PP.string "Program"; PP.string base_identifier ] ]
    in
    (* bind `contents` monadically to a PP.t value in the GC.t monad *)
    let* contents =
      (* bind all these kits monadically to PP.t values in the GC.t monad *)
      let* function_definition_kit =
        GC.pp_annotate [%here] begin
          FunDefKit.pp_function_definition_kit ~declarations:program.declarations (List.map ~f:snd program.functions)
        end
      in
      let* function_declaration_kit =
        GC.pp_annotate [%here] begin
            FunDeclKit.generate ~foreign_functions:program.foreign_functions ~needs_hypothesis_support:program.needs_hypothesis_support program.declarations;
          end

      and* foreign_kit =
        GC.pp_annotate [%here] begin
            ForeignKit.pp_foreign_kit ~foreign_functions:program.foreign_functions
          end

      in
      (*
        combine the PP.t terms that are the different kits with some
        text into a big PP.t. wrap this in GC and monadically bind it
        to `contents`.
      *)
      GC.return @@ PP.paragraphs [
        PP.annotate [%here] @@ function_declaration_kit;
        PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Include FunDeclMixin " ^ base_identifier;
        PP.annotate [%here] @@ function_definition_kit;
        PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@"Include DefaultRegStoreKit " ^ base_identifier;
        PP.annotate [%here] @@ foreign_kit;
        PP.annotate [%here] @@ pp_program_mixin_and_call_graph program.specialised_functions;
      ]
    in
    (* 
      the function as a whole must return a (PP.t GC.t).
      have the `contents` pretty-printed by `Coq.pp_module` and wrap
      that in a GC.
     *)
    GC.return @@ PP.annotate [%here] @@ Coq.pp_module
      ~mode
      ~module_types
      identifier
      contents
  end


(*
   The program, when the configuration asks to preserve the file structure of the Sail model
   (preserve-file-structure; see FileStructure and docs/usage.md#preserve-file-structure):

   - declarations: the module with the declarations of the functions (Fun, FunX, and Stm through
     FunDeclMixin), which the bodies need;
   - sail_files: for each Sail file with functions, the bodies of its functions (Definition fun_f);
   - assembly: the bodies of the other functions (Sail's library, and functions without a source
     location), then the program module, which includes the declarations and whose FunDef refers
     to the bodies in the files of the Sail files.

   The declarations and the files of the Sail files do not start with the Require of the base
   library: its name is only known once all templates are processed (see Templates.AdditionalFiles).
*)
type files =
  {
    declarations         : PP.t;
    sail_files_directory : string;
    sail_files           : (FileStructure.ModulePath.t * PP.t) list;
    assembly             : PP.t;
  }


(* The name of the module with the declarations of the functions *)
let declarations_module_name () : string =
  Configuration.(get program_name) ^ "Decl"


let generate_files
    ~(declarations_library                 : string                                                                 )
    ~(library_directories                  : string list                                                            )
    ~(current_directory                    : string                                                                 )
    ~(sail_files_directory                 : string                                                                 )
    ~(root                                 : string option                                                          )
    ~(reserved_names                       : string list                                                            )
    (program                               : Ast.Program.t                                                     ) : files GC.t
  =
  let plan : (Sail.sail_definition, Ast.Fun.t) FileStructure.plan =
    FileStructure.plan
      ~file_of_sail_definition:FileStructure.file_of_sail_definition
      ~function_names:(fun (function_ : Ast.Fun.t) ->
          (function_.identifier, List.map function_.instances ~f:(fun (instance : Ast.Fun.definition) -> instance.declaration.identifier)))
      ~library_directories
      ~current_directory
      ~sail_files_directory
      ~root
      ~reserved_names
      (List.map program.type_definitions ~f:(fun (sail_definition, type_definition) -> (sail_definition, Ast.TypeDef.identifier type_definition)))
      program.functions
  in
  let grouping = plan.grouping
  in
  let* () =
    let message = lazy begin
      let describe (file : string) (definitions : (Sail.sail_definition * Ast.Fun.t) list) : PP.t =
        PP.vertical [
          PP.string file;
          PP.indent @@ PP.vertical @@ List.map definitions ~f:(fun (_, (definition : Ast.Fun.t)) -> RocqIdentifier.pp definition.identifier)
        ]
      in
      PP.vertical begin
        List.build_list (fun { add; addall; _ } ->
            add @@ PP.string "Files of the functions (preserve-file-structure)";
            addall @@ List.map grouping.sail_files ~f:(fun (sail_file : (Sail.sail_definition * Ast.Fun.t) FileStructure.sail_file) -> describe (FileStructure.ModulePath.to_file ~directory:sail_files_directory sail_file.module_path) sail_file.items);
            add @@ describe "<program>" grouping.assembly
          )
      end
    end
    in
    GC.log [%here] Logging.info message
  in
  let qualifier : Identifier.t -> string option =
    Identifier.Map.find plan.libraries
  in
  let base_identifier         = Configuration.(get base_name)
  and declarations_identifier = declarations_module_name ()
  in
  let pp_import_declarations : PP.t =
    PP.annotate [%here] @@ Coq.pp_imports [ declarations_identifier ]
  in
  let* sail_file_bodies, assembly_bodies =
    begin
      let* sail_file_bodies : (FileStructure.ModulePath.t * string * PP.t list) list =
        GC.map grouping.sail_files ~f:(fun ({ module_path; relative_path; items; path = _ } : (Sail.sail_definition * Ast.Fun.t) FileStructure.sail_file) ->
            let* bodies = FunDefKit.pp_function_definitions (List.map ~f:snd items)
            in
            GC.return (module_path, relative_path, bodies)
          )
      in
      let* assembly_bodies =
        FunDefKit.pp_function_definitions (List.map ~f:snd grouping.assembly)
      in
      GC.return (sail_file_bodies, assembly_bodies)
    end
  in
  let* declarations =
    let* program_prelude = generate_program_prelude ()
    and* function_declaration_kit =
      genblock [%here] "Function Declarations" begin
        FunDeclKit.generate ~foreign_functions:program.foreign_functions ~needs_hypothesis_support:program.needs_hypothesis_support program.declarations
      end
    in
    let declarations_module =
      Coq.pp_module
        ~mode:(Some Coq.Export)
        ~module_types:[ PP.string @@ "FunDecl " ^ base_identifier ]
        declarations_identifier
        begin
          PP.paragraphs [
            PP.annotate [%here] @@ function_declaration_kit;
            PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Include FunDeclMixin " ^ base_identifier;
          ]
        end
    in
    GC.return @@ PP.paragraphs [ program_prelude; declarations_module ]
  in
  let* sail_files =
    GC.map sail_file_bodies ~f:(fun (module_path, relative_path, bodies) ->
        let* program_prelude = generate_program_prelude ()
        in
        let header =
          PP.annotate [%here] @@ Coq.pp_comment @@ PP.string @@ Printf.sprintf "The functions of %s" relative_path
        in
        GC.return (module_path, PP.paragraphs (header :: program_prelude :: pp_import_declarations :: bodies))
      )
  in
  let* assembly =
    let* program_prelude = generate_program_prelude ()
    and* fundef =
      FunDefKit.pp_fundef_inductive_type ~qualifier program.declarations
    and* foreign_kit =
      GC.pp_annotate [%here] @@ ForeignKit.pp_foreign_kit ~foreign_functions:program.foreign_functions
    in
    let requires =
      PP.vertical begin
        List.build_list (fun { add; _ } ->
            add @@ Coq.pp_require ~mode:(Some Coq.Export) [ declarations_library ];
            if not @@ List.is_empty grouping.sail_files
            then add @@ Coq.pp_require (List.map grouping.sail_files ~f:(fun ({ module_path; path = _; relative_path = _; items = _ } : (Sail.sail_definition * Ast.Fun.t) FileStructure.sail_file) -> FileStructure.ModulePath.to_library ~directory:sail_files_directory module_path))
          )
      end
    and program_module =
      Coq.pp_module
        ~mode:(Some Coq.Import)
        ~module_types:[ PP.string @@ "Program " ^ base_identifier ]
        Configuration.(get program_name)
        begin
          PP.paragraphs [
            PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Include " ^ declarations_identifier;
            PP.annotate [%here] @@ fundef;
            PP.annotate [%here] @@ Coq.pp_sentence @@ PP.string @@ "Include DefaultRegStoreKit " ^ base_identifier;
            PP.annotate [%here] @@ foreign_kit;
            PP.annotate [%here] @@ pp_program_mixin_and_call_graph ~qualifier program.specialised_functions;
          ]
        end
    in
    GC.return @@ PP.paragraphs (List.concat [ [ requires; program_prelude; pp_import_declarations ]; assembly_bodies; [ program_module ] ])
  in
  GC.return { declarations; sail_files_directory; sail_files; assembly }

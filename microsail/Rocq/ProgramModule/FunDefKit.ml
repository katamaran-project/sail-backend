open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(*
   Coarse fallback: wraps a generation computation so that, if it fails *without*
   already carrying a Sail source location (e.g. a failure during signature/type
   generation, outside any located statement), the error message is augmented with
   the location of the given Sail definition. Failures that are already located
   (see GenerationContext.with_sail_location) are left untouched to avoid
   duplicating location information.
*)
let augment_failure_with_sail_location
    (sail_definition : Sail.sail_definition)
    (computation     : PP.t GC.t           ) : PP.t GC.t
  =
  GC.recover computation begin fun error_message ->
    if
      (* already annotated with a precise location further down the pipeline *)
      (* TODO improve this test. *)
      String.is_substring error_message ~substring:"\n  at "
    then
      GC.fail_raw error_message
    else
      let Libsail.Ast.DEF_aux (_, annotation) = sail_definition in
      let location_string = Sail.string_of_location annotation.loc in
      GC.fail_raw @@
        Printf.sprintf "%s\n  at %s" error_message location_string
  end


(*
   The parameters and result type of a function, as the type of its body or of its Fun constructor:
   ["x" ∷ ty.bvec (kid__n); "i" ∷ ty.int] and ty.bvec (kid__n)
*)
let pp_parameters_and_result_type (declaration : Ast.Fun.declaration) : (PP.t * PP.t) GC.t =
  let* bindings =
    let* parameters : (PP.t * PP.t) list =
      let pp
          (id  : Identifier.t)
          (typ : Ast.Ty.t   ) : (PP.t * PP.t) GC.t
        =
        let pp_id =
          RocqIdentifier.pp id
        in
        let* pp_typ =
          Type.pp_ty typ
        in
        GC.return (pp_id, pp_typ)
      in
      GC.map ~f:(Fn.uncurry pp) declaration.parameters
    in
    let docs =
      List.map ~f:(Fn.uncurry MuSail.pp_bind) parameters
    in
    GC.return @@ PP.annotate [%here] @@ Coq.pp_list docs
  in
  let* pp_result_type =
    Type.pp_ty declaration.result_type
  in
  GC.return (bindings, pp_result_type)


(* The body (Definition fun_f) of one concrete instance of a function (see Nanosail.Ast.Definition.Function.concrete_instances) *)
let pp_concrete_function_definition (definition : Ast.Fun.definition) : PP.t GC.t =
  let declaration = definition.declaration
  in
  begin
    GC.generation_block [%here] (Printf.sprintf "Function Definition %s" @@ Identifier.to_string declaration.identifier) begin
      GC.block begin
        (* log that we're generating code for the current function. *)
        let* () =
          GC.log [%here] Logging.debug begin
            lazy begin
              let string_of_function_name =
                Identifier.to_string declaration.identifier
              in
              PP.string begin
                Printf.sprintf
                  "Generating code for function %s"
                  string_of_function_name
              end
            end
          end
        in
        (* create the identifier by which the function will be known in
          the rocq code. *)
        let pp_identifier =
          RocqIdentifier.pp @@ Identifier.add_prefix "fun_" declaration.identifier
        in
        let* coq_definition =
          (* a PP.t with the result type, as expressed in rocq, will be
           one of the arguments passed to Coq.pp_definition. *)
          let* pp_result_type =
            let* bindings, pp_result_type = pp_parameters_and_result_type declaration
            in
            GC.return begin
              Some begin
                PP.annotate [%here] begin
                  Coq.pp_hanging_application (PP.string "Stm") [
                    bindings;
                    PP.(surround parens) pp_result_type
                  ]
                end
              end
            end
          in
          (* the body is a statement and is pretty-printed by the code
            for statements. it will be passed to Coq.pp_definition. *)
          let* pp_body =
            GC.with_context (Printf.sprintf "body of function %s" @@ Identifier.to_string declaration.identifier) begin
              GC.pp_annotate [%here] begin
                Statements.pp_stm definition.body
              end
            end
          in
          (* if the config setting is set, annotate the rocq code for a
            function with its sail ast. *)
          let* () =
            if
              Configuration.(get annotate_functions_with_ast)
            then
              GC.add_comment begin
                PP.vertical begin
                  List.intersperse ~sep:[ PP.string "" ] begin
                    List.map (Lazy.force definition.ast_dump) ~f:(fun (title, fexpr) -> [
                          PP.string title;
                          PP.indent @@ PP.undecorate @@ FExpr.pp fexpr;
                        ])
                  end
                  |> List.concat
                end
              end
            else
              GC.return ()
          in
          (* in the end we print the definition simply by passing the
            identifier, result type and body (which are all PP.t) to
            Coq.definition. *)
          GC.return begin
            PP.annotate_origin (Definition { kind = Body; originals = definition.originals }) @@ PP.annotate [%here] begin
              Coq.pp_definition
                ~identifier:pp_identifier
                ~implicit_parameters:(TypeLevelParameterPrinting.signature_as_definition_parameters declaration.signature)
                ~result_type:pp_result_type
                pp_body
            end
          end
        in
        (* the Sail definitions the function comes from become comments *)
        let* () = GC.add_original_definitions definition.originals
        in
        (* return the rocq definition  *)
        GC.return coq_definition
      end
    end
  end


(* The bodies of a function: its own, or those of its monomorphs *)
let pp_function_definition (function_ : Ast.Fun.t) : PP.t GC.t =
  augment_failure_with_sail_location function_.original begin
    let* pp_instances =
      GC.map function_.instances ~f:pp_concrete_function_definition
    in
    GC.return @@ PP.paragraphs pp_instances
  end


let pp_function_definitions (functions : Ast.Fun.t list) : PP.t list GC.t =
  let* () =
    GC.log [%here] Logging.debug @@ lazy (PP.string "Generating translations for all functions")
  in
  GC.map ~f:pp_function_definition functions


(*
   FunDef, the match from functions to their bodies. qualifier gives the Rocq library
   that defines the body of a function (fun_f), if it is not the current one
   (see FileStructure, for preserve-file-structure).
*)
let pp_fundef_inductive_type
    ?(qualifier   : Identifier.t -> string option = fun _ -> None)
    (declarations : Ast.Fun.declaration list                     ) : PP.t GC.t
  =
  GC.generation_block [%here] "FunDef" begin
    let identifier =
      RocqIdentifier.pp @@ Identifier.mk "FunDef"
    and implicit_parameters = [
      PP.string "Δ", None;
      PP.string "τ", None;
    ]
    and parameters =
      [
        (
          PP.string "f",
          Some (PP.string "Fun Δ τ")
        )
      ]
    and result_type =
      Some (PP.string "Stm Δ τ")
    and body =
      let matched_expression =
        PP.string "f in Fun Δ τ return Stm Δ τ"
      and cases =
        let case_of_declaration (declaration : Ast.Fun.declaration) =
          (
            TypeLevelParameterPrinting.pp_signature_explicit_application (RocqIdentifier.pp_reference ~target:Function declaration.identifier) declaration.signature,
            let pp_body_identifier =
              (* fun_f refers to the function f, whose body it names *)
              let pp_identifier =
                PP.annotate_origin (Reference { target = Function; name = Identifier.to_string declaration.identifier }) @@
                  RocqIdentifier.pp @@ Identifier.add_prefix "fun_" declaration.identifier
              in
              match qualifier declaration.identifier with
              | Some library -> PP.horizontal [ PP.string library; PP.string "."; pp_identifier ]
              | None         -> pp_identifier
            in
            TypeLevelParameterPrinting.pp_signature_explicit_application pp_body_identifier declaration.signature
          )
        in
        List.map ~f:case_of_declaration declarations
      in
      Coq.pp_match matched_expression cases
    in
    GC.return @@ Coq.pp_definition ~identifier ~implicit_parameters ~parameters ~result_type body
  end


(*
   The bodies of the functions and FunDef. declarations are those of the concrete instances of the
   functions, in order (see Nanosail.Ast.Definition.Function.concrete_instances).
*)
let pp_function_definition_kit
    ~(declarations : Ast.Fun.declaration list)
    (functions     : Ast.Fun.t list          ) : PP.t GC.t
  =
  GC.generation_block [%here] "FunDefKit" begin
    let* contents =
      let* pp_function_definitions =
        pp_function_definitions functions
      and* pp_fundef =
        pp_fundef_inductive_type declarations
      in
      GC.return begin
        PP.paragraphs begin
          List.build_list (fun { add; addall; _ } ->
              addall pp_function_definitions;
              add    pp_fundef
            )
        end
      end
    in
    (*
       Not in a Section: it would have no variables, and closing it makes Rocq check every
       definition in it again (End FunDefKit took 72 s on CHERIoT's decoder).
    *)
    GC.return @@ PP.annotate [%here] @@ PP.paragraphs [ Coq.pp_comment (PP.string "FunDefKit"); contents ]
  end

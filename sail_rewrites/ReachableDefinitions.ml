(*
   The definitions that the roots of the option translate-reachable-from do not reach.

     (translate-reachable-from step init_model)

   A model usually holds much more than a proof needs: printing, other extensions, helpers that
   nothing calls. The translation leaves out the functions and top-level values that the roots
   do not reach, as if (ignore (functions ...) (values ...)) listed them, so that code nobody runs
   needs no translation.

   The reach is that of Sail's call graph (Libsail.Callgraph) of the program after the rewrites,
   which is the program the plugin translates:

     roots  the functions the option names, and every register that is not excluded (a register's
            initial value can call a function, and the translation keeps every register)
     cuts   the functions and values that the configuration ignores or excludes: their bodies
            are not translated, so what they call is not reached through them

   Types are always kept: a type that only dead code uses costs little, and leaving one out
   could break the definitions that remain.
*)
open Base

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

module CG = Libsail.Callgraph


(* The functions and values that the roots do not reach, by the names the configuration uses for them *)
type t = {
  functions : Set.M(String).t;
  values    : Set.M(String).t;
}


let error (message : string) : 'a =
  failwith @@ Printf.sprintf "translate-reachable-from: %s" message


(*
   The functions (bodies and top-level type constraints) and the values that a definition defines,
   by the names that IgnoredDefinitions checks; other definitions are always kept
*)
let names_of_definition (definition : Libsail.Type_check.typed_def) : string list * string list =
  let S.DEF_aux (definition, _annotation) = definition
  in
  match definition with
  | DEF_fundef function_definition    -> ([ Sail.identifier_of_function_definition function_definition ], [])
  | DEF_val top_level_type_constraint -> ([ Sail.identifier_of_top_level_type_constraint top_level_type_constraint ], [])
  | DEF_let (pattern, _)              -> ([], [ Sail.identifier_of_value_definition pattern ])
  | DEF_type _                        -> ([], [])
  | DEF_mapdef _                      -> ([], [])
  | DEF_impl _                        -> ([], [])
  | DEF_outcome (_, _)                -> ([], [])
  | DEF_instantiation (_, _)          -> ([], [])
  | DEF_fixity (_, _, _)              -> ([], [])
  | DEF_overload (_, _)               -> ([], [])
  | DEF_default _                     -> ([], [])
  | DEF_scattered _                   -> ([], [])
  | DEF_measure (_, _, _)             -> ([], [])
  | DEF_loop_measures (_, _)          -> ([], [])
  | DEF_register _                    -> ([], [])
  | DEF_internal_mutrec _             -> ([], [])
  | DEF_constraint _                  -> ([], [])
  | DEF_pragma (_, _)                 -> ([], [])


(* The graph node of each function with a body, by its name *)
let function_nodes (ast : Libsail.Type_check.typed_ast) : CG.node Map.M(String).t =
  let add (nodes : CG.node Map.M(String).t) (definition : Libsail.Type_check.typed_def) : CG.node Map.M(String).t =
    let S.DEF_aux (unwrapped_definition, _annotation) = definition
    in
    match unwrapped_definition with
    | DEF_fundef function_definition -> Map.set nodes ~key:(Sail.identifier_of_function_definition function_definition) ~data:(CG.Function (S.id_of_fundef function_definition))
    | DEF_type _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_val _ | DEF_outcome _ | DEF_instantiation _ | DEF_fixity _
    | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _ | DEF_register _
    | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> nodes
  in
  List.fold ast.defs ~init:(Map.empty (module String)) ~f:add


(* The name and identifier of a register definition; None for other definitions *)
let register_of_definition (definition : Libsail.Type_check.typed_def) : (string * S.id) option =
  let S.DEF_aux (definition, _annotation) = definition
  in
  match definition with
  | DEF_register (S.DEC_aux (S.DEC_reg (_type, identifier, _initial_value), _) as register_definition) ->
     Some (Sail.identifier_of_register_definition register_definition, identifier)
  | DEF_type _ | DEF_fundef _ | DEF_mapdef _ | DEF_impl _ | DEF_let _ | DEF_val _ | DEF_outcome _ | DEF_instantiation _
  | DEF_fixity _ | DEF_overload _ | DEF_default _ | DEF_scattered _ | DEF_measure _ | DEF_loop_measures _
  | DEF_internal_mutrec _ | DEF_constraint _ | DEF_pragma _ -> None


(* The graph nodes of the definitions that the configuration ignores or excludes, and of the excluded registers *)
let cut_nodes (ast : Libsail.Type_check.typed_ast) : CG.NodeSet.t =
  let is_cut (definition : Libsail.Type_check.typed_def) : bool =
    match register_of_definition definition with
    | Some (name, _identifier) -> Configuration.is_excluded_register name
    | None -> begin
        let functions, values = names_of_definition definition
        in
        List.exists functions ~f:Configuration.should_ignore_function_definition
        || List.exists values ~f:Configuration.should_ignore_value_definition
      end
  in
  List.fold ast.defs ~init:CG.NodeSet.empty ~f:(fun cuts definition ->
      if is_cut definition then CG.NodeSet.union cuts (CG.nodes_of_def definition) else cuts)


(* The registers that are not excluded *)
let register_nodes (ast : Libsail.Type_check.typed_ast) : CG.node list =
  List.filter_map ast.defs ~f:(fun definition ->
      match register_of_definition definition with
      | Some (name, identifier) when not (Configuration.is_excluded_register name) -> Some (CG.Register identifier)
      | Some (_name, _identifier)                                                -> None
      | None                                                                     -> None)


let unreachable
    ~(roots : string list                )
    (ast    : Libsail.Type_check.typed_ast) : t
  =
  let functions = function_nodes ast
  in
  let root_node (root : string) : CG.node =
    match Map.find functions root with
    | None                                                          -> error @@ Printf.sprintf "the model defines no function %s with a body" root
    | Some _ when Configuration.should_ignore_function_definition root -> error @@ Printf.sprintf "the root %s is ignored or excluded" root
    | Some node                                                     -> node
  in
  let roots = CG.NodeSet.of_list (List.map roots ~f:root_node @ register_nodes ast)
  and cuts  = cut_nodes ast
  in
  let reached = CG.NodeSet.diff (CG.G.reachable roots cuts (CG.graph_of_ast ast)) cuts
  in
  let is_reached (definition : Libsail.Type_check.typed_def) : bool =
    CG.NodeSet.exists (fun node -> CG.NodeSet.mem node reached) (CG.nodes_of_def definition)
  in
  List.fold ast.defs ~init:{ functions = Set.empty (module String); values = Set.empty (module String) } ~f:(fun result definition ->
      if is_reached definition
      then result
      else begin
        let functions, values = names_of_definition definition
        in
        {
          functions = List.fold functions ~init:result.functions ~f:Set.add;
          values    = List.fold values ~init:result.values ~f:Set.add;
        }
      end)


(*
   With translate-reachable-from, makes the configuration ignore what its roots do not reach, and
   returns that; without it, returns None. It runs after the rewrites, on the program that is translated.
*)
let apply (ast : Libsail.Type_check.typed_ast) : t option =
  (* An earlier apply's result is not a configured ignore: it must not count as a cut or ignored root *)
  Configuration.(set unreachable_functions) (Set.empty (module String));
  Configuration.(set unreachable_values) (Set.empty (module String));
  match Configuration.(get reachability_roots) with
  | None       -> None
  | Some roots -> begin
      let result = unreachable ~roots ast
      in
      Configuration.(set unreachable_functions) result.functions;
      Configuration.(set unreachable_values) result.values;
      Logging.info [%here] @@ lazy begin
        PP.format "Unreachable from %s, not translated: %s" (String.concat ~sep:", " roots)
          (String.concat ~sep:", " (Set.to_list result.functions @ Set.to_list result.values))
      end;
      Some result
    end

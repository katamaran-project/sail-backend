module R = Libsail.Rewrites


(*
  List of all rewrites, copied from sail source code.

    recheck_defs
    realize_mappings
    remove_duplicate_valspecs
    toplevel_string_append
    pat_string_append
    mapping_patterns
    truncate_hex_literals
    mono_rewrites
    complete_record_params
    toplevel_nexps
    toplevel_consts
    monomorphise
    atoms_to_singletons
    add_bitvector_casts
    remove_impossible_int_cases
    const_prop_mutrec
    pattern_exhaustivity_redundancy
    undefined
    remove_not_pats
    pattern_literals
    vector_concat_assignments
    tuple_assignments
    simple_assignments
    simple_struct_assignments
    remove_vector_concat
    remove_vector_subrange_pats
    remove_bitvector_pats
    remove_numeral_pats
    guarded_pats
    bit_lists_to_lits
    exp_lift_assign
    early_return
    nexp_ids
    remove_blocks
    letbind_effects
    remove_e_assign
    internal_lets
    remove_superfluous_letbinds
    remove_superfluous_returns
    merge_function_clauses
    minimise_recursive_functions
    move_termination_measures
    rewrite_explicit_measure
    rewrite_loops_with_escape_effect
    simple_types
    instantiate_outcomes
    top_sort_defs
    constant_fold
    split
    properties
    infer_effects
    attach_effects
    prover_regstate
    add_unspecified_rec
    toplevel_let_patterns
    remove_bitfield_records
*)


(*
   List of rewrites applied to the sail AST after type checking and before
   any translation to intermediate representation language.
*)
let katamaran_rewrites =
  [
    (*
      Moves termination measures into the functions they belong to, and loop
      measures (termination_measure f repeat/while/until N) into the loops.
      Must come first, like in Sail's own Coq and Lem backends: monomorphise
      rejects top-level loop measures as unreachable.
    *)
    ("move_termination_measures", []);

    (*
      Since Sail 0.20, this rewrite takes an extra argument keep_original_defs.
      Previous versions behaved as if it were false.
    *)
    ("instantiate_outcomes", [R.String_arg "coq"; R.Bool_arg false]);

    (*
      Rewrites mappings as two functions.
    *)
    ("realize_mappings", []);

    ("remove_vector_subrange_pats", []);
    ("remove_duplicate_valspecs", []);
    ("toplevel_string_append", []);
    ("pat_string_append", []);
    ("mapping_patterns", []);
    ("recheck_defs", []);
    ("simple_assignments", []);
    ("remove_bitvector_pats", []);
    ("remove_bitfield_records", []);
    ("recheck_defs", []);
    ("truncate_hex_literals", []);
    ("recheck_defs", []);
    ("mono_rewrites", []);
    ("recheck_defs", []);

    (*
      Rewrites type signatures of polymorphic functions so that no numeric expressions
      appear in the parameter/return types.

      Example:

        val append_64 = pure {_: "append_64"}: forall 'n. (bitvector('n), bitvector(64)) -> bitvector('n + 64)

      gets rewritten to

        val append_64 = pure {_: "append_64"}: forall 'n 'n_plus_p64, 'n_plus_p64 == 'n + 64.
          (bitvector('n), bitvector(64)) -> bitvector('n_plus_p64)

    *)
    ("toplevel_nexps", []);
    (*
      Monomorphisation: copies of functions for the values of their size arguments.
      Only with --auto-mono or --mono-split, as in Sail's own backends. Without the
      analysis these options enable, it still splits a union constructor whose payload
      width ranges over a finite set into one constructor per width, while uses whose
      width is not a constant keep naming the original constructor, which no longer exists.
    *)
    ("monomorphise", [String_arg "c"; If_mono_arg]);

    (*
      Turns int('n) parameters that determine a bitvector width into itself('n)
      parameters, passed as make_the_value(n) and read back with size_itself_int(n).
      Part of monomorphisation, so only with --auto-mono or --mono-split, as in Sail's
      own backends. The translator does not need it: it translates make_the_value and
      size_itself_int as the identity and itself('n) as an int.
    *)
    ("atoms_to_singletons", [String_arg "c"; If_mono_arg]);

    (*
      Type checks the definitions again, so that their type annotations agree with the
      val specs that toplevel_nexps changed (bits(8 * 'n) becomes bits('p8_times_n)), and
      that atoms_to_singletons changed if it ran. Later rewrites (e.g., remove_vector_concat)
      fail on the outdated annotations otherwise.
    *)
    ("recheck_defs", []);

    ("add_unspecified_rec", []);

    (*
      Replaces undefined by calls to the appropriate undefined_xxx() function
      depending on the type, e.g., undefined_int, undefined_bool, etc.
    *)
    ("undefined", [R.Bool_arg true]);

    (*
       vector_string_pats_to_bit_list (translates 0b010 into [bitzero, bitone, bitzero])
       was removed in Sail 0.20; the Coq backend dropped it without replacement.
    *)

    ("remove_not_pats", []);

    (*
      Simplifies code where sufficient information is available at compile time.Abi_aarch64_le

        function let_test () =
          let a = true in
          let b = false in
          let c = if b then a else b in
          c

      is rewritten to

        function let_test () =
          let a = true in
          let b = false
          in let c = b in
          c

    *)
    ("remove_impossible_int_cases", []);
    ("tuple_assignments", []);
    ("vector_concat_assignments", []);
    ("simple_struct_assignments", []);
    ("simple_assignments", []);
    ("remove_vector_concat", []);
    ("remove_bitvector_pats", []);

    (*

      Numerical patterns are replaced by pattern guards.

        function iszero x = {
          match x {
            0 => true,
            _ => false
          }
        }

      gets rewritten to

        zero x = {
          match x {
            l__0 if eq_int(l__0, 0) => true,
              _ => false
          }
        }

    *)
    ("remove_numeral_pats", []);
    (* ("pattern_literals", [Literal_arg "lem"]);                (\* From Coq backend *\) *)
    ("pattern_literals", [Literal_arg "all"]);

    (*
      Makes cases exhaustive.

        enum Foo = { x, y, z }

        function foo e = $[incomplete] match e {x => 1}

        function foo e = match e {
          x => 1,
          _ => {
              assert(false, "Pattern match failure at model.sail:10.18-12.1");
              exit(())
          }
        }

    *)
    ("guarded_pats", []);
    ("split", [R.String_arg "execute"]);
    ("minimise_recursive_functions", []);
    ("recheck_defs", []);
    ("const_prop_mutrec", [R.String_arg "coq"]);
    ("exp_lift_assign", []);
    (*
      Pulls early returns out of the positions after which nothing else runs
      (the last expression of a block, both branches of an if, all arms of a match,
      the body of a let or var), so that the function body computes the result directly.
      An if with a return in one branch takes the rest of the block as its other branch.

        function f(x) = {
          if x < 0 then return 0;
          let y = x + 1;
          return y
        }

      becomes

        function f(x) = if x < 0 then 0 else { let y = x + 1; y }

      A return that cannot be pulled out becomes a call to the builtin early_return.
      The plugin's own fold_early_returns (see plugin_rewrites) removes most of these;
      the translator does not support the remaining ones (see Function.statement_of_application).
      Functions without return are left alone.
    *)
    ("early_return", []);                                              (* From Coq backend *)
    ("recheck_defs", []);

    (*
      One would expect this rewrite to make cases exhaustive, but it doesn't seem to.
      Instead, the guarded_pats rewrite adds code dealing with missing cases.

      One might think make_cases_exhaustive would do the same were it not
      that guarded_pats already took care of it. However, this is not the case:
      deactivating guarded_pats simply leads to Sail crashing.

      This rewrite does seem to remove useless cases though.
      It rewrote

        function my_enum_to_int_forwards_matches arg# = $[complete] match arg# {
          Foo => true,
          Bar => true,
          Baz => true,
          _ => false
        }

      to

        $[complete]
        function my_enum_to_int_forwards_matches arg# = $[complete] match arg# {
          Foo => true,
          Bar => true,
          Baz => true
        }

    *)
    (*
      make_cases_exhaustive was replaced by pattern_exhaustivity_redundancy in Sail 0.20.
    *)
    ("pattern_exhaustivity_redundancy", []);

    (*
      Joins function clauses into one function.

        function execute Increment = {
            eax = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eax, 1);
            eip = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eip, 1)
        }
        and execute Decrement = {
            eax = $[overloaded { "name" = "-", "is_infix" = true }] sub_atom(eax, 1);
            eip = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eip, 1)

      is rewritten to

        function execute merge#var = match merge#var {
          Increment => {
              eax = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eax, 1);
              eip = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eip, 1)
          },
          Decrement => {
              eax = $[overloaded { "name" = "-", "is_infix" = true }] sub_atom(eax, 1);
              eip = $[overloaded { "name" = "+", "is_infix" = true }] add_atom(eip, 1)
          }

    *)
    ("merge_function_clauses", []);
    ("constant_fold", [String_arg "c"]);
    ("recheck_defs", []);
    (* ("rewrite_explicit_measure", []); *)
    ("rewrite_loops_with_escape_effect", []);
    ("recheck_defs", []);

    (*
        function neg x = {
            neq_bool(x, true)
        }

      becomes

        function neg x = neq_bool(x, true)

      Not used: it turns "{ assert(c); e }" into "let _ : unit = assert(c) in e",
      and Sail's type checker only adds c to the constraints for e when the assert
      is a statement of a block. When e type-checks only thanks to c, the recheck_defs
      below crashes Sail (see tests/coq-tests/assert-flow-typing-fixed-width).
      The translator does not need this rewrite: it handles blocks itself (AE_block).
    *)
    (* ("remove_blocks", []);                                          (\* From Coq backend *\) *)

    ("attach_effects", []);                                            (* From Coq backend *)
    (* ("letbind_effects", []);                                           (\* From Coq backend *\) *)
    (* ("remove_e_assign", []);                                           (\* From Coq backend *\) *)
    (* ("attach_effects", []);                                            (\* From Coq backend *\) *)
    (* ("internal_lets", []);                                             (\* From Coq backend *\) *)

    (*
       function foo _ = let x = true in x

       becomes

       function foo _ = true

    *)
    (* ("remove_superfluous_letbinds", []);                               (\* From Coq backend *\) *)

    (* ("remove_superfluous_returns", []);                                (\* From Coq backend *\) *)

    (*
      Rewrites bit lists to binary literals.

        [bitzero, bitone]

      gets rewritten to

        0b01
    *)
    (* ("bit_lists_to_lits", []); *)

    ("toplevel_let_patterns", []);                                     (* From Coq backend *)
    ("recheck_defs", []);                                              (* From Coq backend *)
    ("attach_effects", []);                                            (* From Coq backend *)

    (*
      Simplifies types (turns them unrefined), but causes trouble in most cases
      If actived, should probably be placed at the very end of the rewrite list
    *)
    (* ("simple_types", []); *)
  ]


(*
  Rewrites of the plugin's own, run by the plugin after katamaran_rewrites.
  Sail knows only its own rewrites by name (Libsail.Rewrites.all_rewriters) and runs
  the rewrites a target registers before it calls the target, so the plugin runs these
  itself, with Libsail.Rewrites.rewrite; --ddump-rewrite-ast dumps them too.
*)
let plugin_rewrites : R.rewrite_sequence =
  (*
    The first two rewrites type-check the functions they change against the environment,
    which must agree with the AST, so they run before the others.

    Copies the statements that depend on a size known only at run time once per value of the size,
    when the configuration asks for it (enumerate-runtime-sizes, see Sail_katamaran_rewrites.RuntimeSizes).
    It comes before fold_early_returns, so that the copies cover the statements as written.
  *)
  ("enumerate_runtime_sizes", Sail_katamaran_rewrites.RuntimeSizes.rewrite)
  (*
    Removes the early returns that Sail's early_return rewrite leaves, by moving the code after
    a statement into its branches that do not return (see Sail_katamaran_rewrites.EarlyReturns).
  *)
  :: ("fold_early_returns", Sail_katamaran_rewrites.EarlyReturns.rewrite)
  :: ("fold_constant_type_conditionals", Sail_katamaran_rewrites.ConstantTypeConditionals.rewrite)
  (* Writes the paths of the model's Sail files in string literals relative to the model (see SourcePaths) *)
  :: ("relative_source_paths", Sail_katamaran_rewrites.RelativeSourcePaths.rewrite)
  (*
    With (split-vector-registers), splits each register whose type is a vector into one register per element (see Sail_katamaran_rewrites.VectorRegisters).
    It adds and removes definitions, so the recheck_defs below must follow it.
  *)
  :: ("split_vector_registers", Sail_katamaran_rewrites.VectorRegisters.rewrite)
  :: R.instantiate_rewrites [
         ("recheck_defs", []);
         ("attach_effects", []);
       ]
  (*
    The rewrites below change only the bodies (and parameters) of the functions that are translated
    (see Sail_katamaran_rewrites.FunctionClauses). Each type checks what it changes in the environment
    of the original, which leaves the types of the expressions around a change as they were
    (not(f()) keeps type bool(not('p)) after f() becomes true); the recheck_defs at the end brings them up to date.

    Replaces the assert messages computed at run time by a literal. It reads the effects that
    attach_effects just attached, so it comes first (see Sail_katamaran_rewrites.AssertMessages).
  *)
  @ [
      ("drop_run_time_assert_messages", Sail_katamaran_rewrites.AssertMessages.rewrite);
      (* Replaces the calls that exclude-functions-as-value excludes by their value (see Sail_katamaran_rewrites.ExcludedCalls) *)
      ("replace_excluded_calls", Sail_katamaran_rewrites.ExcludedCalls.rewrite);
      (* Makes literals of the slice indices that Sail's solver knows (see Sail_katamaran_rewrites.SolvedIndices) *)
      ("literal_solved_indices", Sail_katamaran_rewrites.SolvedIndices.rewrite);
      (*
        Replaces each if whose condition is known by its live branch (see Sail_katamaran_rewrites.ConstantConditions).
        It comes after replace_excluded_calls, so that the conditions on excluded calls fold too.
      *)
      ("fold_constant_conditions", Sail_katamaran_rewrites.ConstantConditions.rewrite);
      (* Removes bitvectors whose width is known only at run time with shifts and masks (see Sail_katamaran_rewrites.RuntimeWidths) *)
      ("remove_runtime_widths", Sail_katamaran_rewrites.RuntimeWidths.rewrite);
      (* Replaces each parameter that is a pattern by a fresh name that the body matches on (see Sail_katamaran_rewrites.ParameterPatterns) *)
      ("demote_parameter_patterns", Sail_katamaran_rewrites.ParameterPatterns.rewrite);
      (* Inlines the calls to bitfield setters with a register reference, r->F() = v (see Sail_katamaran_rewrites.RegisterSetters) *)
      ("inline_register_setters", Sail_katamaran_rewrites.RegisterSetters.rewrite);
      (*
        Gives a function whose single parameter is bound to the tuple of its arguments, as Sail's
        merge_function_clauses makes of a scattered function, one parameter per argument (see Sail_katamaran_rewrites.TupleParameters)
      *)
      ("split_tuple_parameters", Sail_katamaran_rewrites.TupleParameters.rewrite);
      (*
        Copies each function polymorphic in the type parameter of a specialised union per type it is called at,
        or inlines its calls (see Sail_katamaran_rewrites.UnionPolymorphicFunctions). It comes last, so that
        the copies and inlined bodies are those of the rewritten functions.
      *)
      ("specialise_union_polymorphic_functions", Sail_katamaran_rewrites.UnionPolymorphicFunctions.rewrite);
    ]
  (*
    Types the program again after the rewrites above, so that the translation sees the types and
    effects of the code as it now is, not of the code before.
  *)
  @ R.instantiate_rewrites [
      ("recheck_defs", []);
      ("attach_effects", []);
    ]

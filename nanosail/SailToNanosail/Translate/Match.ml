(*

   This module contains all logic related to the translation of a Sail match to a nSail equivalent.


   Problem statement
   =================
   Sail code contains match statements which we need to support.
   A simple example would be

     enum MyEnum = { x, y, z }

     match e {
       x => 1,
       y => 2,
       z => 3
     }

   In nSail this is represented by (has not been checked thoroughly):

     Ast.Statement.Match begin
       MatchEnum {
         matched      = Id "e";
         matched_type = Enum (Id "MyEnum");
         cases        = Ast.Identifier.Map.of_alist [
                          (Id "x", Expression (Val (Ast.Value.Int 1)));
                          (Id "y", Expression (Val (Ast.Value.Int 2)));
                          (Id "z", Expression (Val (Ast.Value.Int 3)));
                        ]
       }
     end

   which should ultimately be translated to

     stm_match_enum Emyenum
                    (stm_exp (exp_var "e"))
                    (fun K => match K with
                              | x => stm_exp (exp_int 1%Z)
                              | y => stm_exp (exp_int 2%Z)
                              | z => stm_exp (exp_int 3%Z)
                              end)


   ISSUE 1 : Statements vs Expressions
   -----------------------------------
   A first small issue is the fact that muSail match statements operate on *expressions*, whereas
   some Sail-expressions are actually translated into muSail *statements*.
   This problem is dealt with outside this module using a helper let constructor:

     match e {
       ...
     }

   becomes

     let generated = e
     in
     match generated {
       ...
     }

   or, more formally,

     Ast.Statement.Let {
       binder                 = Id "generated";
       binding_statement_type = Enum (Id "MyEnum");
       binding_statement      = Expression e;
       body_statement         = Match begin
                                  MatchEnum {
                                    matched      = Id "generated";
                                    matched_type = Enum (Id "MyEnum");
                                    ...
                                  }
                                end


   ISSUE 2 : Nested Patterns
   -------------------------
   Sail supports nested patterns, such as

     enum A = { A1, A2 }
     union B = { B1 : A, B2 : A }

     match B_value {
       B1(A1) => 1,
       B1(A2) => 2,
       B2(A1) => 3,
       B2(A2) => 4,
     }

   In muSail we use stm_match_prod, stm_match_tuple, stm_match_list, stm_match_enum,
   stm_match_union_alt_list, and so on, which only match "one deep", so we
   need to transform the above match into

     match B_value {
       B1(x) => match x {
                  A1 => 1,
                  A2 => 2
                },
       B2(x) => match x {
                  A1 => 3,
                  A2 => 4
                }
     }

   The current implementation does NOT support this yet.
   Only one specific instance of subpatterns is allowed for now,
   namely those appearing in tuples:

     enum A = { A1, A2 }
     match pair {
       (A1, A1) => 1,
       (A1, A2) => 2,
       (A2, A1) => 3,
       (A2, A2) => 4
     }

   We support this special case because of scattered functions,
   which are rewritten by Sail as matches against tuples.

     enum A = { A1, A2 }
     val foo : (MyEnum, int) -> int
     scattered function foo

     function clause foo(A1, x) = ...
     function clause foo(A2, x) = ...

   is rewritten (in Sail itself) into

     function foo merge#var =      // merge#var is a tuple typed (A, int)
       match merge#var {
         (A1, x) => ...,
         (A2, x) => ...,
       }


   ISSUE 3 : Wildcards
   -------------------
   Sail allows wildcards in patterns, making it possible to deal with
   multiple cases at once.
   When our current implementation encounters a wildcard, e.g.,
   _ => foo or x => foo, it will duplicate foo for every as of yet unmatched case.
   In other words,

      enum A = { A1, A2, A3 }
      match A_value {
        A1 => 1,
        _  => 2
      }

   is reinterpreted as

     match A_value {
       A1 => 1,
       A2 => 2,
       A3 => 2
     }

   Note that if a value (e.g., enum, variant/union, bool)


   ISSUE 4 : Clashing Binders
   --------------------------
   It is possible that the same value is bound to different identifiers in
   different match clauses.

     enum A { A1, A2 }
     match (int_value, A_value) {
       x, A1 => x,
       y, A2 => y
     }

   In the above example, int_value is bound to x and y by different clauses.
   In general, the current implementation expects the same value to be bound to the same
   identifier in all clauses.
   (It just so happens that in this example, although clear, the implementation is actually
   able to handle the clashing binders, as explained below. An example
   of an unsupported case is also given.)

    There are some specific cases where the current implementation can
   deal with clashing binders: a binder X is upgraded to a wildcard if no reference to X
   appears in the right hand side of the clause.

     match (int_value, A_value) {
       x, A1 => stm1          // x not in free(stm1)
     }

   becomes

     match (int_value, A_value) {
       _, A1 => stm1
     }

   Another case where clashing binders are allowed is when
   the same value has been matched exclusively against binders/wildcards:

     enum A = { A1, A2 }
     match pair {
       (x, A1) => x,
       (y, A2) => y
     }

   This will be transformed into

     match pair {
       (gen, A1) => gen,
       (gen, A2) => gen
     }

   An example that will be rejected by the current implementation is

     enum A = { A1, A2 }
     match pair {
       (A1, A1) => 1,
       (x,  A1) => 2,
       (y,   _) => 3,
     }

   This fails because the pattern node is expanded by the first clause,
   while the implementation can only resolve unexpanded nodes.


   Optimization
   ------------
   Given a tuple (x, y, z), the order in which the values are matched against
   impact the size of the generated code.

   The current implementation relies on brute force to find the smallest tree:
   it tries all possible orderings. This approach should be acceptable
   for most cases, i.e., where tuples don't grow larger than 7-8 elements.


   Pattern Trees
   =============
   (Disclaimer: this explanation is a gradual one. It does not detail the final implementation
   in one go but instead starts off with a simplified version which is then refined upon.
   In other words, white lies lie ahead.)

   As a working example, we'll use the following enums:

     enum A { A1, A2 }
     enum B { B1, B2 }
     etc.

   Given a tuple of type A * B, it can be one of four possible values: (A1, B1), (A1, B2), etc.
   Pattern matching such a tuple entails associating statements to each of these four possibilities.

     match tuple {
       (A1, B1) => S11
       (A1, B2) => S12
       (A2, B1) => S21
       (A2, B2) => S22
     }

   We can represent this by a tree:


            A1       |       A2
            ---------+---------
            |                 |
       B1   |   B2        B1  |  B2
       -----+-----        ----+----
       |         |        |       |
       |         |        |       |
      S11       S12      S21     S22


   * Each level of the tree corresponds to a value. A tuple of N elements leads to a tree with depth N.
   * The branching factor of each node is equal to the number of cases in the corresponding value.
   * For each kind of type (union, variant, bool, ...) there is a corresponding pattern tree node
     (PatternTree.Enum, PatternTree.Variant, PatternTree.Bool).
   * The leaves contain statements and are represented using PatternTree.Leaf values.


   Pattern Tree Construction
   -------------------------
   The construction of this tree goes as follows:

   * As input, the construction algorithm takes the types of each element in the tuple (e.g., A and B for a tuple A*B).
   * First, an empty pattern tree is built.
     "Empty" here means that the tree does have its shape based on the types (N-tuple leads to N-levelled tree, ...),
     but that it has no statements in its leaves.

                A1       |       A2
                ---------+---------
                |                 |
           B1   |   B2        B1  |  B2
           -----+-----        ----+----
           |         |        |       |
           |         |        |       |
          None      None     None    None

   * Next, each match clause (i.e., pattern => statement) is used in turn to "adorn" the tree.
     For example, the clause (A2, B1) => S21 would cause the tree to be updated to

                A1       |       A2
                ---------+---------
                |                 |
           B1   |   B2        B1  |  B2
           -----+-----        ----+----
           |         |        |       |
           |         |        |       |
          None      None     S21     None

   After all clauses have been used to adorn the tree, it can be translated to a series of nested match statements:

       match first_value {
         A1 => match second_value {
                 B1 => S11,
                 B2 => S12
               },
         A2 => match second_value {
                 B1 => S21,
                 B2 => S22
               }
       }


   Binders and Wildcards
   ---------------------
   Patterns can also contain binders and/or wildcards:

       match tuple {
         A1, B1 => S11,
         A2, _  => S2x
       }

   When a wildcard/binder is encountered, adornment continues on all the subtrees of the current branch and
   a statement is assigned to a leaf only if it is empty.


   Binder Branches
   ---------------
   Consider the following match statement:

     match (fst, snd) {
       (_, B1) => Sx1,
       (_, B2) => Sx2
     }

   Based on the information given earlier, this should lead to the tree

                A1       |       A2
                ---------+---------
                |                 |
           B1   |   B2        B1  |  B2
           -----+-----        ----+----
           |         |        |       |
           |         |        |       |
          Sx1       Sx2      Sx1     Sx2

   and muSail code

      match fst {
        A1 => match snd {
                B1 => Sx1,
                B2 => Sx2
              },
        A2 => match snd {
                B1 => Sx1,
                B2 => Sx2
              }
      }

   This could be simplified to

       match snd {
           B1 => Sx1,
           B2 => Sx2
       }

   since the value of fst does not matter.
   Such a simplification can also dramatically decrease the tree's size
   when dealing with long tuples containing types with many cases.

   A special PatternTree.Binder node allows us to perform this simplification.
   This node makes no distinction between different cases and therefore has branching factor 1.
   Using it would make the above tree


                |
                |
              Binder
                |
           B1   |   B2
           -----+-----
           |         |
           |         |
          Sx1       Sx2


   Pattern Tree Construction (revisited)
   -------------------------------------
   Instead of starting off with a fully expanded tree, i.e.,
   a tree where each branch has one subtree for each of the possible case,
   we can start with a fully "collapsed" tree populated only by binders.

   For example, consider a tree for a tuple A * A * A * A * A.
   Fully expanded, the pattern tree would contain 1 + 2 + 4 + 8 + 16 + 32 nodes.
   However, if we start off with only binders, the tree would only count 6 nodes.

         |
         |
       Binder
         |
         |
       Binder
         |
         |
       Binder
         |
         |
       Binder
         |
         |
       Binder
         |
         |
        None

   If a clause mentions a specific case, e.g. (_, _, A1, _, _) => S, then the corresponding
   node should be expanded:

         |
         |
       Binder
         |
         |
       Binder
         |
     A1  |  A2
     ----+----
     |       |
   Binder  Binder
     |       |
   Binder  Binder
     |       |
     S      None

   Upon expansion, the subtree of the Binder is duplicated N times, where N is the number of possible cases.

   Expansion happens as soon as a pattern mentions a specific case, but as long as wildcards/binders are
   used to match against a particular value, the corresponding node will remain a Binder and no duplication will occur,
   keeping the tree small.

   In normal circumstances, this optimization should not be very effective: if a value is matched against,
   one would expect that its value actually matters and that node expansion is bound to happen for every node.
   However,

   * Some cases might only appear under specific circumstances, so that only nodes in part of the pattern tree get expanded.
     For example,

       match (a, b) {
         (A1, _)  => S1x,
         (A2, B1) => S21,
         (A2, B2) => S22
       }

     leads to

                A1       |       A2
                ---------+---------
                |                 |
                |             B1  |  B2
              Binder          ----+----
                |             |       |
                |             |       |
               S1x           S21     S22

     As shown, the b-node is only expanded in the right side of the pattern tree.
   * Scattered functions are translated to pattern matches, causing values not actually matched against to appear in the tuple.
     For example,

       val foo : (A * B) -> int
       scattered function foo
       function clause foo(A1, b) { ... }
       function clause foo(A2, b) { ... }

     The b-value is not matched against, so the corresponding node does not need expansion.


   Further Optimization
   --------------------
   The order in which the values of a tuple are matched against affects the size of the pattern tree.
   Consider again the example

     match (a1, a2, a3, a4, a5) {
       (_, _, A1, _, _) => S,
     }

   gives rise to

         |
         |
       Binder
         |
         |
       Binder
         |
     A1  |  A2
     ----+----
     |       |
   Binder  Binder
     |       |
   Binder  Binder
     |       |
     S      None

   This tree counts 10 nodes.
   If the order of the tuple elements were changed:

     match (a1, a2, a4, a5, a3) {
       (_, _, _, _, A1) => S,
     }

   We get as tree

         |
         |
       Binder
         |
         |
       Binder
         |
         |
       Binder
         |
         |
       Binder
         |
     A1  |  A2
     ----+----
     |       |
     |       |
     S      None


   This tree counts only 8 nodes.

   Note that the translation preserves the order of function parameters.
   It is merely the order in which they are matched that can change.

   To find the smallest tree, all permutations (up to a certain number,
   determined by Configuration.pattern_tree_maximum_permutations)
   are tried out and the smallest tree is picked.


   Possible Sail-Level Code Optimizations
   ======================================
   Below we discuss a number of ways to limit the amount of generated code.


   Helper functions
   ----------------
   Since upon expansion of a Binder node its subtree is copied N times,
   leading to a lot of duplication in the final code generation.
   For example,

     enum A { A1, A2, ..., An }
     match (a1, a2) {
       (A1, _) => S1,
       (_ , _) => bigchunkofcode,
     }

   This leads to the following code:

     match a {
       A1 => S1,
       A2 => bigchunkofcode,
       A3 => bigchunkofcode,
       A3 => bigchunkofcode,
       ...,
       An => bigchunkofcode
     }

   The duplication of bigchunkofcode can be prevented by introducing a helper function:

     function helper(parameters) {
       bigchunkofcode
     }

     match a {
       A1 => S1,
       A2 => helper(arguments),
       A2 => helper(arguments),
       A3 => helper(arguments),
       ...,
       An => helper(arguments)
     }

   Partitioning
   ------------
   Consider the following code:

     enum A { A1, A2, ..., An }
     match a {
       A1 => S1,
       _  => Sx
     }

   This will always lead to a match with n cases, where n can be large.
   If matching against one particular case occurs frequently,
   this can be optimized by grouping the values in partitions (i.e., similar to view patterns):

     function is_A1(a) =
       match a {
         A1 => true,
         _  => false
       }


     match is_A1(a) {
       true  => S1,
       false => Sx
     }

   A large match statement will still exist in is_A1, but all other matches distinguishing between
   A1 and all other values will only need two clauses.


   TODOs
   =====
   * Generalized support for nested patterns
   * Improved optimization
   * Avoid duplication in case of wildcards
      * Introduce wildcards in muSail
      * Put duplicated code in a function
*)

open ExtBase

module S = struct
  include Libsail
  include Libsail.Ast
  include Libsail.Ast_defs
  include Libsail.Ast_util
  include Libsail.Anf
end

module TC = TranslationContext

open Monads.Notations.Star(TC)


module Binder = struct
  type t = { identifier : Ast.Identifier.t; wildcard : bool }

  let equal
      (binder_1 : t)
      (binder_2 : t) : bool
    =
    Ast.Identifier.equal
      binder_1.identifier
      binder_2.identifier
    &&
    Bool.equal
      binder_1.wildcard
      binder_2.wildcard


  let to_fexpr (binder : t) : FExpr.t =
    let keyword =
      [
        (
          "identifier",
          Ast.Identifier.to_fexpr binder.identifier
        );
        (
          "wildcard",
          FExpr.mk_bool binder.wildcard
        );
      ]
    in
    FExpr.mk_application ~keyword "Binder"


  let unify
      (binder_1 : t)
      (binder_2 : t) : t TC.t
    =
    match binder_1.wildcard, binder_2.wildcard with
    | true, true -> begin
        if
          Ast.Identifier.is_generated binder_1.identifier
        then
          TC.return binder_2
        else
          TC.return binder_1
      end
    | true , false -> TC.return binder_2
    | false, true  -> TC.return binder_1
    | false, false -> begin
        if
          Ast.Identifier.equal binder_1.identifier binder_2.identifier
        then
          TC.return binder_1
        else begin
          let error_message =
            Printf.sprintf "cannot unify binders %s and %s"
              (Ast.Identifier.to_string binder_1.identifier)
              (Ast.Identifier.to_string binder_2.identifier)
          in
          TC.fail [%here] error_message
        end
      end


  let unify'
      (binder_1 : t)
      (binder_2 : t) : t option TC.t
    =
    match binder_1.wildcard, binder_2.wildcard with
    | true, true -> begin
        if
          Ast.Identifier.is_generated binder_1.identifier
        then
          TC.return @@ Some binder_2
        else
          TC.return @@ Some binder_1
      end
    | true , false -> TC.return @@ Some binder_2
    | false, true  -> TC.return @@ Some binder_1
    | false, false -> begin
        if
          Ast.Identifier.equal binder_1.identifier binder_2.identifier
        then
          TC.return @@ Some binder_1
        else
          TC.return None
      end


  let generate_binder : t TC.t =
    let* identifier = TC.generate_unique_identifier ()
    in
    TC.return { identifier; wildcard = false }


  let generate_wildcard : t TC.t =
    let* identifier = TC.generate_unique_identifier ()
    in
    TC.return { identifier; wildcard = true }
end


module Pattern = struct
  type t =
    | ListCons    of t * t
    | ListNil
    | Tuple       of t list
    | EnumCase    of Ast.Identifier.t
    | VariantCase of Ast.Identifier.t * t
    | SumCase     of Ast.SumSide.t * t          (* constructor of a union that is translated to a sum *)
    | BoolCase    of bool
    | Binder      of Binder.t
    | Unit


  let upgrade_unused_binders_to_wildcards
      (pattern        : t                   )
      (free_variables : Ast.Identifier.Set.t) : t
    =
    let rec upgrade (pattern : t) : t =
      match pattern with
      | Binder { identifier; wildcard = _ } -> begin
          if
            Ast.Identifier.Set.mem free_variables identifier
          then
            pattern
          else
            Binder { identifier; wildcard = true }
        end
      | ListCons (head_pattern, tail_pattern)   -> ListCons (upgrade head_pattern, upgrade tail_pattern)
      | ListNil                                 -> pattern
      | Tuple subpatterns                       -> Tuple (List.map ~f:upgrade subpatterns)
      | EnumCase _                              -> pattern
      | VariantCase (field_binders, subpattern) -> VariantCase (field_binders, upgrade subpattern)
      | SumCase (side, subpattern)              -> SumCase (side, upgrade subpattern)
      | BoolCase _                              -> pattern
      | Unit                                    -> pattern
    in
    upgrade pattern


  let rec to_fexpr (pattern : t) : FExpr.t =
    let head id =
      Printf.sprintf "Pattern:%s" id
    in
    match pattern with
    | ListCons (head_pattern, tail_pattern) -> begin
        let keyword =
          [
            ("head", to_fexpr head_pattern);
            ("tail", to_fexpr tail_pattern);
          ]
        in
        FExpr.mk_application ~keyword @@ head "Cons"
      end

    | ListNil -> FExpr.mk_symbol @@ head "Nil"

    | Tuple subpatterns -> begin
        let positional =
          List.map ~f:to_fexpr subpatterns
        in
        FExpr.mk_application ~positional @@ head "Tuple"
      end

    | EnumCase identifier -> begin
        let positional =
          [
            Ast.Identifier.to_fexpr identifier
          ]
        in
        FExpr.mk_application ~positional @@ head "EnumCase"
      end

    | VariantCase (identifier, subpattern) -> begin
        let positional = [
          Ast.Identifier.to_fexpr identifier;
          to_fexpr subpattern
        ]
        in
        FExpr.mk_application ~positional @@ head "VariantCase"
      end

    | SumCase (side, subpattern) -> begin
        let positional = [
          Ast.SumSide.to_fexpr side;
          to_fexpr subpattern
        ]
        in
        FExpr.mk_application ~positional @@ head "SumCase"
      end

    | BoolCase value -> begin
        let positional = [
          FExpr.mk_bool value
        ]
        in
        FExpr.mk_application ~positional @@ head "BoolCase"
      end

    | Binder { identifier; wildcard } -> begin
        let positional =
          [
            Ast.Identifier.to_fexpr identifier;
          ]
        and keyword =
          [
            ("wildcard", FExpr.mk_bool wildcard)
          ]
        in
        FExpr.mk_application ~positional ~keyword @@ head "Variable"
      end

    | Unit -> FExpr.mk_symbol @@ head "Unit"


  let is_binder (pattern : t) : bool =
    match pattern with
     | Binder _ -> true
     | _        -> false


  let identifier_of_binder (pattern : t) : Ast.Identifier.t =
    match pattern with
    | Binder { identifier; _ } -> identifier
    | _                        -> failwith "bug: should only be called on Binder patterns"
end


module PatternTree = struct
  type t =
    | Enum       of { enum_identifier    : Ast.Identifier.t; table : (Binder.t * t) Ast.Identifier.Map.t }
    | Variant    of { variant_identifier : Ast.Identifier.t; table : (Binder.t * variant_binders * t) Ast.Identifier.Map.t }
    | Sum        of { left_type : Ast.Type.t; right_type : Ast.Type.t; when_left : sum_branch; when_right : sum_branch }
    | Bool       of { when_true : t; when_false : t }
    | Binder     of { matched_type : Ast.Type.t; binder : Binder.t; subtree : t }
    | Leaf       of Ast.Statement.t option

  (*
     From Sail's standpoint, all constructors are unary:

      * nullary constructors take a single unit value
      * unary constructors take the one value as field
      * n-ary constructors take a single tuple containing all fields
  *)
  and variant_binders =
    | NullaryConstructor of Binder.t         (* binder necessary for unit value *)
    | UnaryConstructor   of Binder.t
    | NAryConstructor    of { field_binders : Binder.t list; tuple_binder : Binder.t }
        (*
           One binder per field, and a binder for the tuple of all fields:
           C(e) binds e to the tuple (the field binders then get fresh names, and e is the tuple rebuilt from them).
        *)

  (*
     One side of a sum. Each side holds exactly one value:
     the field binder binds that value (stm_match_sum requires a name for it, even if it is unused),
     the binder binds the matched sum as a whole.
  *)
  and sum_branch =
    {
      binder       : Binder.t;
      field_binder : Binder.t;
      subtree      : t;
    }


  let rec equal
      (node_1 : t)
      (node_2 : t) : bool
    =
    match node_1 with
    | Enum { enum_identifier = enum_identifier_1; table = table_1 } -> begin
        match node_2 with
        | Enum { enum_identifier = enum_identifier_2; table = table_2 } -> begin
            let table_entry_equality
                (binder_1, subtree_1)
                (binder_2, subtree_2)
              =
              Binder.equal
                binder_1
                binder_2
              &&
              equal
                subtree_1
                subtree_2
            in
            Ast.Identifier.equal
              enum_identifier_1
              enum_identifier_2
            &&
            Ast.Identifier.Map.equal table_entry_equality
              table_1
              table_2
          end
        | _ -> false
      end

    | Bool { when_true = when_true_1; when_false = when_false_1 } -> begin
        match node_2 with
        | Bool { when_true = when_true_2; when_false = when_false_2 } -> begin
            equal
              when_true_1
              when_true_2
            &&
            equal
              when_false_1
              when_false_2
          end
        | _ -> false
      end

    | Variant { variant_identifier = variant_identifier_1; table = table_1 } -> begin
        match node_2 with
        | Variant { variant_identifier = variant_identifier_2; table = table_2 } -> begin
            let variant_table_data_equality
                ((binder_1, field_binders_1, subtree_1) : Binder.t * variant_binders * t)
                ((binder_2, field_binders_2, subtree_2) : Binder.t * variant_binders * t) : bool
              =
              Binder.equal
                binder_1
                binder_2
              &&
              equal
                subtree_1
                subtree_2
              &&
              begin
                match field_binders_1, field_binders_2 with
                | NullaryConstructor field_binder_1, NullaryConstructor field_binder_2 -> begin
                    Binder.equal
                      field_binder_1
                      field_binder_2
                  end
                | NullaryConstructor _ , _ -> false

                | UnaryConstructor field_binder_1, UnaryConstructor field_binder_2 -> begin
                    Binder.equal
                      field_binder_1
                      field_binder_2
                  end
                | UnaryConstructor _, _ -> false

                | NAryConstructor { field_binders = field_binders_1; tuple_binder = tuple_binder_1 },
                  NAryConstructor { field_binders = field_binders_2; tuple_binder = tuple_binder_2 } -> begin
                    List.equal Binder.equal
                      field_binders_1
                      field_binders_2
                    &&
                    Binder.equal
                      tuple_binder_1
                      tuple_binder_2
                    &&
                    equal
                      subtree_1
                      subtree_2
                  end
                | NAryConstructor _, _ -> false
              end
            in
            Ast.Identifier.equal
              variant_identifier_1
              variant_identifier_2
            &&
            Ast.Identifier.Map.equal variant_table_data_equality
              table_1
              table_2
          end
        | _ -> false
      end

    | Sum { left_type = left_type_1; right_type = right_type_1; when_left = when_left_1; when_right = when_right_1 } -> begin
        match node_2 with
        | Sum { left_type = left_type_2; right_type = right_type_2; when_left = when_left_2; when_right = when_right_2 } -> begin
            let equal_branches
                (branch_1 : sum_branch)
                (branch_2 : sum_branch) : bool
              =
              Binder.equal
                branch_1.binder
                branch_2.binder
              &&
              Binder.equal
                branch_1.field_binder
                branch_2.field_binder
              &&
              equal
                branch_1.subtree
                branch_2.subtree
            in
            Ast.Type.equal
              left_type_1
              left_type_2
            &&
            Ast.Type.equal
              right_type_1
              right_type_2
            &&
            equal_branches
              when_left_1
              when_left_2
            &&
            equal_branches
              when_right_1
              when_right_2
          end
        | _ -> false
      end

    | Leaf statement_1 -> begin
        match node_2 with
        | Leaf statement_2 -> begin
            Option.equal Ast.Statement.equal statement_1 statement_2
          end
        | _ -> false
      end

    | Binder { matched_type = type_1; binder = binder_1; subtree = subtree_1 } -> begin
        match node_2 with
        | Binder { matched_type = type_2; binder = binder_2; subtree = subtree_2 } -> begin
            Ast.Type.equal
              type_1
              type_2
            &&
            Binder.equal
              binder_1
              binder_2
            &&
            equal
              subtree_1
              subtree_2
          end
        | _ -> false
      end


  let rec to_fexpr (node : t) : FExpr.t =
    let mk_head (tag : string) : string =
      Printf.sprintf "PatternTree:%s" tag
    in
    match node with
    | Enum { enum_identifier; table } -> begin
        let keyword =
          [
            (
              "enum_identifier",
              Ast.Identifier.to_fexpr enum_identifier
            );
            (
              "table",
              let fexpr_of_table_entry (binder, subtree) =
                FExpr.mk_list [
                  Binder.to_fexpr binder;
                  to_fexpr subtree;
                ]
              in
              Ast.Identifier.Map.to_fexpr fexpr_of_table_entry table
            );
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Enum"
      end

    | Bool { when_true; when_false } -> begin
        let keyword =
          [
            ("true", to_fexpr when_true);
            ("false", to_fexpr when_false);
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Bool"
      end

    | Variant { variant_identifier; table } -> begin
        let keyword =
          [
            (
              "variant_identifier",
              Ast.Identifier.to_fexpr variant_identifier
            );
            (
              "table",
              let fexpr_of_table_entry ((binder, field_binders, subtree) : Binder.t * variant_binders * t) : FExpr.t =
                let fexpr_of_data =
                  match field_binders with
                  | NullaryConstructor field_binder -> begin
                      let positional =
                        [
                          Binder.to_fexpr field_binder
                        ]
                      in
                      FExpr.mk_application ~positional "NullaryConstructor"
                    end
                  | UnaryConstructor field_binder -> begin
                      let positional =
                        [
                          Binder.to_fexpr field_binder
                        ]
                      in
                      FExpr.mk_application ~positional "UnaryConstructor"
                    end
                  | NAryConstructor { field_binders; tuple_binder } -> begin
                      let keyword =
                        [
                          ("field_binders", FExpr.mk_list @@ List.map ~f:Binder.to_fexpr field_binders);
                          ("tuple_binder",  Binder.to_fexpr tuple_binder);
                        ]
                      in
                      FExpr.mk_application ~keyword "NAryConstructor"
                    end
                in
                FExpr.mk_list [ Binder.to_fexpr binder; fexpr_of_data; to_fexpr subtree ]
              in
              Ast.Identifier.Map.to_fexpr fexpr_of_table_entry table
            )
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Variant"
      end

    | Sum { left_type; right_type; when_left; when_right } -> begin
        let fexpr_of_branch (branch : sum_branch) : FExpr.t =
          let keyword =
            [
              ("binder"      , Binder.to_fexpr branch.binder      );
              ("field_binder", Binder.to_fexpr branch.field_binder);
              ("subtree"     , to_fexpr branch.subtree            );
            ]
          in
          FExpr.mk_application ~keyword "Branch"
        in
        let keyword =
          [
            ("left_type" , Ast.Type.to_fexpr left_type );
            ("right_type", Ast.Type.to_fexpr right_type);
            ("when_left" , fexpr_of_branch when_left   );
            ("when_right", fexpr_of_branch when_right  );
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Sum"
      end

    | Binder { matched_type; binder; subtree } -> begin
        let keyword =
          [
            (
              "type",
              Ast.Type.to_fexpr matched_type
            );
            (
              "binder",
              Binder.to_fexpr binder
            );
            (
              "subtree",
              to_fexpr subtree
            )
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Binder"
      end

    | Leaf statement -> begin
        let keyword =
          [
            (
              "statement",
              FExpr.mk_option @@ Option.map statement ~f:Ast.Statement.to_fexpr
            );
          ]
        in
        FExpr.mk_application ~keyword @@ mk_head "Terminal"
      end


  let rec count_nodes (tree : t) : int =
    match tree with
    | Enum { enum_identifier = _; table } -> begin
        1 + List.sum
          (module Int)
          (Ast.Identifier.Map.data table)
          ~f:(fun (_, subtree) -> count_nodes subtree)
      end

    | Variant { variant_identifier = _; table } -> begin
        1 + List.sum
          (module Int)
          (Ast.Identifier.Map.data table)
          ~f:(fun (_, _, subtree) -> count_nodes subtree)
      end

    | Sum { when_left; when_right; _ } -> 1 + count_nodes when_left.subtree + count_nodes when_right.subtree
    | Binder { subtree; _ }          -> 1 + count_nodes subtree
    | Bool { when_true; when_false } -> 1 + count_nodes when_true + count_nodes when_false
    | Leaf _                         -> 1


  let rename
      (renamer : Ast.Identifier.t -> Ast.Identifier.t)
      (tree    : t                                   ) : t
    =
    let rec rename (tree : t) : t =
      match (tree : t) with
      | Enum { enum_identifier; table } -> begin
          Enum {
            enum_identifier;
            table = Ast.Identifier.Map.map_values ~f:(fun (id, subtree) -> (id, rename subtree)) table
          }
        end

      | Variant { variant_identifier; table } -> begin
          Variant {
            variant_identifier;
            table = Ast.Identifier.Map.map_values ~f:(fun (binder, binders, subtree) -> (binder, binders, rename subtree)) table
          }
        end

      | Sum { left_type; right_type; when_left; when_right } -> begin
          let rename_branch (branch : sum_branch) : sum_branch =
            { branch with subtree = rename branch.subtree }
          in
          Sum {
            left_type;
            right_type;
            when_left  = rename_branch when_left;
            when_right = rename_branch when_right;
          }
        end

      | Bool { when_true; when_false } -> begin
          Bool {
            when_true  = rename when_true;
            when_false = rename when_false
          }
        end

      | Binder { matched_type; binder; subtree } -> begin
          Binder {
            matched_type;
            binder;
            subtree = rename subtree
          }
        end

      | Leaf None -> tree

      | Leaf (Some statement) -> begin
          Leaf (Some (Ast.Renaming.rename_in_statement renamer statement))
        end
    in
    rename tree
end


(*
   A node with one branch per case of the enum, each with the subtree.
   With ~binder, each branch binds the matched value to the binder's name, as a binder node
   that a clause names (x in (x, A1) => x) does once it is expanded into the enum's cases.
*)
let build_enum_node
    ?(binder         : Binder.t option  )
    (enum_identifier : Ast.Identifier.t)
    (subtree         : PatternTree.t   ) : PatternTree.t TC.t
  =
  let* enum_definition =
    TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_enum_named enum_identifier)
  in
  let* table : (Binder.t * PatternTree.t) Ast.Identifier.Map.t =
    let add_to_table
        (table                : (Binder.t * PatternTree.t) Ast.Identifier.Map.t)
        (enum_case_identifier : Ast.Identifier.t                               ) : (Binder.t * PatternTree.t) Ast.Identifier.Map.t TC.t
      =
      let* case_binder : Binder.t =
        match binder with
        | Some binder -> TC.return binder
        | None        -> Binder.generate_wildcard
      in
      TC.return begin
        Ast.Identifier.Map.add_exn
          table
          ~key:enum_case_identifier
          ~data:(case_binder, subtree)
      end
    in
    TC.fold_left
      enum_definition.cases
      ~init:Ast.Identifier.Map.empty
      ~f:add_to_table
  in
  TC.return begin
    PatternTree.Enum {
      enum_identifier;
      table;
    }
  end


let build_bool_node (subtree : PatternTree.t) : PatternTree.t TC.t =
  TC.return begin
    PatternTree.Bool { when_true = subtree; when_false = subtree }
  end


let build_variant_node
    (variant_identifier : Ast.Identifier.t)
    (subtree            : PatternTree.t   ) : PatternTree.t TC.t
  =
  let* variant_definition =
    TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
  in
  let* table : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t =
    let add_to_table
        (table                                 : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t)
        ((constructor_identifier, field_types) : Ast.Identifier.t * Ast.Type.t list                                           ) : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t TC.t
      =
      let* data : Binder.t * PatternTree.variant_binders * PatternTree.t =
        match List.length field_types with
        | 0 -> begin
            let* binder       = Binder.generate_wildcard
            and* field_binder = Binder.generate_wildcard
            in
            TC.return (binder, PatternTree.NullaryConstructor field_binder, subtree)
          end
        | 1 -> begin
            let* binder       = Binder.generate_wildcard
            and* field_binder = Binder.generate_wildcard
            in
            TC.return (binder, PatternTree.UnaryConstructor field_binder, subtree)
          end
        | _ -> begin
            let field_count    = List.length field_types
            in
            let* binder        = Binder.generate_wildcard
            and* field_binders = TC.repeat field_count ~f:Binder.generate_wildcard
            and* tuple_binder  = Binder.generate_wildcard
            in
            TC.return (binder, PatternTree.NAryConstructor { field_binders; tuple_binder }, subtree)
          end
      in
      TC.return begin
        Ast.Identifier.Map.add_exn table ~key:constructor_identifier ~data
      end
    in
    TC.fold_left
      variant_definition.constructors
      ~init:Ast.Identifier.Map.empty
      ~f:add_to_table
  in
  TC.return begin
    PatternTree.Variant {
      variant_identifier;
      table
    }
  end


let build_sum_node
    (left_type  : Ast.Type.t   )
    (right_type : Ast.Type.t   )
    (subtree    : PatternTree.t) : PatternTree.t TC.t
  =
  let build_branch : PatternTree.sum_branch TC.t =
    let* binder       = Binder.generate_wildcard
    and* field_binder = Binder.generate_wildcard
    in
    TC.return ({ binder; field_binder; subtree } : PatternTree.sum_branch)
  in
  let* when_left  = build_branch
  and* when_right = build_branch
  in
  TC.return @@ PatternTree.Sum { left_type; right_type; when_left; when_right }


let build_binder_node
    (element_type : Ast.Type.t   )
    (subtree      : PatternTree.t) : PatternTree.t TC.t
  =
  let* binder =
    Binder.generate_wildcard
  in
  TC.return @@ PatternTree.Binder { matched_type = element_type; binder; subtree }


let rec build_empty_pattern_tree
    (location      : S.l            )
    (element_types : Ast.Type.t list) : PatternTree.t TC.t
  =
  match element_types with
  | []           -> TC.return @@ PatternTree.Leaf None
  | head :: tail -> begin
      let* subtree =
        build_empty_pattern_tree location tail
      in
      let* tree =
        build_binder_node head subtree
      in
      let* () =
        let node_count = PatternTree.count_nodes tree
        in
        if
          node_count > 100
        then
          let message : PP.t Lazy.t = lazy begin
            PP.format "Constructed pattern tree with %d nodes" node_count
          end
          in
          TC.log [%here] Logging.warning message
        else
          TC.return ()
      in
      TC.return tree
    end


(*
   Checks if there are "leaves" in the tree that have no associated statement yet,
   i.e., answers the question "are there any unhandled cases left in the given tree?"
*)
let rec contains_gap (pattern_tree : PatternTree.t) : bool =
  match pattern_tree with
  | Enum { table; _ } -> begin
      let values : (Binder.t * PatternTree.t) list =
        Ast.Identifier.Map.data table
      in
      let subtrees : PatternTree.t list =
        List.map ~f:snd values
      in
      List.exists subtrees ~f:contains_gap
    end

  | Variant { table; _ } -> begin
      let values : (Binder.t * PatternTree.variant_binders * PatternTree.t) list =
        Ast.Identifier.Map.data table
      in
      let subtrees : PatternTree.t list =
        List.map ~f:Tuple.Triple.third values
      in
      List.exists subtrees ~f:contains_gap
    end

  | Sum { when_left; when_right; _ } -> begin
      contains_gap when_left.subtree || contains_gap when_right.subtree
    end

  | Bool { when_true; when_false } -> begin
      contains_gap when_true || contains_gap when_false
    end

  | Binder { subtree; _ } -> contains_gap subtree
  | Leaf statement        -> Option.is_none statement


let rec adorn_pattern_tree
    (location          : S.l                    )
    (pattern_tree      : PatternTree.t          )
    (tuple_subpatterns : Pattern.t list         )
    ?(gap_filling      : bool           = false )
    (body              : Ast.Statement.t        ) : PatternTree.t TC.t
  =
  let invalid_number_of_subpatterns (location : Lexing.position) =
    TC.fail location "the tree should be as deep as there are tuple subpatterns"
  and invalid_pattern (location : Lexing.position) =
    TC.fail location "pattern is incompatible with type of value being matched"
  in
  let rec adorn
      (pattern_tree      : PatternTree.t )
      (tuple_subpatterns : Pattern.t list)
      (gap_filling       : bool          ) : PatternTree.t TC.t
    =
    match pattern_tree, tuple_subpatterns with
    | Leaf statement, []   -> adorn_leaf statement gap_filling
    | Leaf _        , _::_ -> invalid_number_of_subpatterns [%here]   (* Leaf nodes expect there to be no more patterns *)
    | _             , []   -> invalid_number_of_subpatterns [%here]   (* only Leaf nodes can deal with zero remaining patterns *)
    | Bool { when_true; when_false }          , first_subpattern :: remaining_subpatterns -> adorn_bool_node when_true when_false first_subpattern remaining_subpatterns gap_filling
    | Enum { enum_identifier; table }         , first_subpattern :: remaining_subpatterns -> adorn_enum_node enum_identifier table first_subpattern remaining_subpatterns gap_filling
    | Variant { variant_identifier; table }   , first_subpattern :: remaining_subpatterns -> adorn_variant_node variant_identifier table first_subpattern remaining_subpatterns gap_filling
    | Sum { left_type; right_type; when_left; when_right }, first_subpattern :: remaining_subpatterns -> adorn_sum_node left_type right_type when_left when_right first_subpattern remaining_subpatterns gap_filling
    | Binder { matched_type; binder; subtree }, first_subpattern :: remaining_subpatterns -> begin
        match first_subpattern with
        | EnumCase _ -> begin
            (*
               An earlier clause bound this value to a name, or ignored it (a wildcard): the node is expanded
               into one branch per case. For a name, each branch binds the value to it, as the earlier clause's
               statements may refer to it. In

                 match (op, payload) {
                   (o, Data)     => f(o),
                   (Add, Shadow) => 3,
                   ...
                 }

               each case of op binds o.
            *)
            match matched_type with
            | Enum enum_identifier -> begin
                let* expanded_node =
                  build_enum_node
                    ?binder:(if binder.wildcard then None else Some binder)
                    enum_identifier
                    subtree
                in
                adorn
                  expanded_node
                  tuple_subpatterns
                  gap_filling
              end
            | _ -> TC.fail [%here] "expected enum type"
          end
        | VariantCase (_, _) -> begin
            if
              not binder.wildcard
            then
              TC.not_yet_implemented [%here] location
            else begin
              match Ast.Type.strip_family matched_type with
              | Variant variant_identifier -> begin
                  let* expanded_node =
                    build_variant_node
                      variant_identifier
                      subtree
                  in
                  adorn
                    expanded_node
                    tuple_subpatterns
                    gap_filling
                end
              | _ -> TC.fail [%here] "expected enum type"
            end
          end
        | SumCase (_, _) -> begin
            if
              not binder.wildcard
            then
              TC.not_yet_implemented [%here] location
            else begin
              match matched_type with
              | Sum (left_type, right_type) -> begin
                  let* expanded_node =
                    build_sum_node
                      left_type
                      right_type
                      subtree
                  in
                  adorn
                    expanded_node
                    tuple_subpatterns
                    gap_filling
                end
              | _ -> TC.fail [%here] "expected sum type"
            end
          end
        | BoolCase _ -> begin
            if
              not binder.wildcard
            then
              TC.not_yet_implemented [%here] location
            else begin
              let* expanded_node =
                build_bool_node subtree
              in
              adorn
                expanded_node
                tuple_subpatterns
                gap_filling
            end
          end
        | ListCons (_, _) -> TC.not_yet_implemented [%here] location
        | ListNil -> TC.not_yet_implemented [%here] location
        | Tuple _ -> TC.not_yet_implemented [%here] location
        | Binder pattern_binder -> begin
            let* updated_binder =
              Binder.unify' binder pattern_binder
            in
            let* () =
              let message = lazy begin
                PP.format "Unifying %s %s" (FExpr.to_string @@ Binder.to_fexpr binder) (FExpr.to_string @@ Binder.to_fexpr pattern_binder)
              end
              in
              TC.log [%here] Logging.debug message
            in
            match updated_binder with
            | Some updated_binder -> begin
                let* updated_subtree =
                  adorn
                    subtree
                    remaining_subpatterns
                    true
                in
                TC.return begin
                  PatternTree.Binder {
                    matched_type;
                    binder  = updated_binder;
                    subtree = updated_subtree;
                  }
                end
              end
            | None -> begin
                let* generated_identifier =
                  let suffix =
                    Printf.sprintf
                      "-%s-%s"
                      (Ast.Identifier.to_string binder.identifier)
                      (Ast.Identifier.to_string pattern_binder.identifier)
                  in
                  TC.generate_unique_identifier ~suffix ()
                in
                let* () =
                  let message = lazy begin
                    PP.format
                      "Clashing identifiers at Sail location %s! Renaming %s and %s to %s"
                      (StringOf.Sail.location location)
                      (Ast.Identifier.to_string binder.identifier)
                      (Ast.Identifier.to_string pattern_binder.identifier)
                      (Ast.Identifier.to_string generated_identifier)
                  end
                  in
                  TC.log [%here] Logging.warning message
                in
                let renamed_subtree =
                  let renamer =
                    Ast.Renaming.create_renamer binder.identifier generated_identifier
                  in
                  PatternTree.rename renamer subtree
                in
                let renamed_body =
                  let renamer =
                    Ast.Renaming.create_renamer pattern_binder.identifier generated_identifier
                  in
                  Ast.Renaming.rename_in_statement renamer body
                in
                let* updated_renamed_subtree =
                  adorn_pattern_tree
                    location
                    renamed_subtree
                    remaining_subpatterns
                    ~gap_filling:true
                    renamed_body
                in
                TC.return begin
                  PatternTree.Binder {
                    matched_type;
                    binder  = { identifier = generated_identifier; wildcard = false };
                    subtree = updated_renamed_subtree
                  }
                end
              end
          end
        | Unit -> TC.not_yet_implemented [%here] location
      end

  and adorn_leaf
      (leaf_statement : Ast.Statement.t option)
      (gap_filling    : bool                  ) : PatternTree.t TC.t
    =
    match leaf_statement with
    | Some _ -> begin
        if
          gap_filling
        then
          (* We're in gap-filling mode, but there is no gap, so keep things as they are *)
          TC.return (PatternTree.Leaf leaf_statement)
        else
          (*
             We're not in gap-filling mode, and we expect a gap.
             However, there is none, which means we're dealing with the same case twice,
             which should never occur.
          *)
          TC.fail [%here] "clashing patterns"
      end
    | None -> TC.return @@ PatternTree.Leaf (Some body)

  and adorn_bool_node
      (when_true          : PatternTree.t )
      (when_false         : PatternTree.t )
      (pattern            : Pattern.t     )
      (remaining_patterns : Pattern.t list)
      (gap_filling        : bool          ) : PatternTree.t TC.t
    =
    match pattern with
    | Binder pattern_binder -> begin
        (*
           Example context

             // if pattern_binder.wildcard = false
             match boolean_value {
               false => ...,
               x = > ...
             }

           or

             // if pattern_binder.wildcard = true
             match boolean_value {
               false => ...,
               _ => ...
             }

           In other words, the Bool pattern tree node has been expanded by a first clause,
           and a second clause uses a binder/wildcard to match the boolean value.
        *)
        let* () =
          if
            not pattern_binder.wildcard
          then begin
            (*
               We have

                 match bool_value {
                   false => ...,
                   x => ...
                 }

               The current implementation translates this to

                 match bool_value {
                   false => ...,
                   true => ...
                 }

               whereas it should be

                 match bool_value {
                   false => ...,
                   true => let x = true in ...,
                 }

               todo fix this
            *)
            TC.log [%here] Logging.warning @@ lazy (PP.string "ignoring binder while matching bool")
          end
          else TC.return ()
        in
        let* new_when_true =
          adorn when_true remaining_patterns true
        and* new_when_false =
          adorn when_false remaining_patterns true
        in
        TC.return begin
          PatternTree.Bool {
            when_true  = new_when_true;
            when_false = new_when_false
          }
        end
      end
    | BoolCase b -> begin
        if
          b
        then
          let* new_when_true =
            adorn when_true remaining_patterns gap_filling
          in
          TC.return begin
            PatternTree.Bool { when_true = new_when_true; when_false }
          end
        else
          let* new_when_false =
            adorn when_false remaining_patterns gap_filling
          in
          TC.return begin
            PatternTree.Bool { when_true; when_false = new_when_false }
          end
      end
    | ListCons (_, _)    -> invalid_pattern [%here]
    | ListNil            -> invalid_pattern [%here]
    | Tuple _            -> invalid_pattern [%here]
    | EnumCase _         -> invalid_pattern [%here]
    | VariantCase (_, _) -> invalid_pattern [%here]
    | SumCase (_, _)     -> invalid_pattern [%here]
    | Unit               -> invalid_pattern [%here]

  and adorn_enum_node
      (enum_identifier    : Ast.Identifier.t                               )
      (table              : (Binder.t * PatternTree.t) Ast.Identifier.Map.t)
      (pattern            : Pattern.t                                      )
      (remaining_patterns : Pattern.t list                                 )
      (gap_filling        : bool                                           ) : PatternTree.t TC.t
    =
    match pattern with
    | EnumCase case_identifier -> begin
        let* updated_table =
          let binder_identifier, subtree =
            Ast.Identifier.Map.find_exn table case_identifier
          in
          let* updated_subtree =
            adorn subtree remaining_patterns gap_filling
          in
          TC.return begin
            Ast.Identifier.Map.overwrite
              table
              ~key:case_identifier
              ~data:(binder_identifier, updated_subtree)
          end
        in
        TC.return begin
          PatternTree.Enum { enum_identifier; table = updated_table }
        end
      end
    | Binder pattern_binder -> begin
        let* enum_definition =
          TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_enum_named enum_identifier)
        in
        let enum_cases =
          enum_definition.cases
        in
        let update_table
            (table     : (Binder.t * PatternTree.t) Ast.Identifier.Map.t)
            (enum_case : Ast.Identifier.t                               ) : (Binder.t * PatternTree.t) Ast.Identifier.Map.t TC.t
          =
          let binder, subtree =
            Ast.Identifier.Map.find_exn table enum_case
          in
          if
            contains_gap subtree
          then begin
            let* updated_subtree : PatternTree.t =
              adorn
                subtree
                remaining_patterns
                true
            in
            let* updated_binder_identifier : Binder.t =
              Binder.unify binder pattern_binder
            in
            TC.return begin
              Ast.Identifier.Map.overwrite
                table
                ~key:enum_case
                ~data:(updated_binder_identifier, updated_subtree)
            end
          end
          else
            TC.return table
        in
        let* updated_table =
          TC.fold_left ~f:update_table ~init:table enum_cases
        in
        TC.return begin
          PatternTree.Enum { enum_identifier; table = updated_table }
        end
      end
    | Unit               -> invalid_pattern [%here]
    | ListCons (_, _)    -> invalid_pattern [%here]
    | ListNil            -> invalid_pattern [%here]
    | Tuple _            -> invalid_pattern [%here]
    | VariantCase (_, _) -> invalid_pattern [%here]
    | SumCase (_, _)     -> invalid_pattern [%here]
    | BoolCase _         -> invalid_pattern [%here]

  and adorn_variant_node
      (variant_identifier : Ast.Identifier.t                                                             )
      (table              : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t)
      (pattern            : Pattern.t                                                                    )
      (remaining_patterns : Pattern.t list                                                               )
      (gap_filling        : bool                                                                         ) : PatternTree.t TC.t
    =
    match pattern with
    | VariantCase (constructor_identifier, field_pattern) -> begin
        (*
           Example context:

              match ??? {
               <constructor_identifier>(<field_pattern>) => ...
             }
        *)
        let* updated_table : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t =
          let old_binder, old_field_binders, old_subtree = Ast.Identifier.Map.find_exn table constructor_identifier
          in
          let* new_binder =
            TC.return old_binder
          and* new_subtree =
            adorn old_subtree remaining_patterns gap_filling
          and* new_field_binders =
            match old_field_binders with
            | NullaryConstructor old_field_binder -> begin
                let* new_field_binder =
                  match field_pattern with
                  | Binder pattern_binder -> Binder.unify old_field_binder pattern_binder
                  | Unit                  -> TC.return old_field_binder
                  | ListCons (_, _)       -> invalid_pattern [%here]
                  | ListNil               -> invalid_pattern [%here]
                  | Tuple _               -> invalid_pattern [%here]
                  | EnumCase _            -> invalid_pattern [%here]
                  | VariantCase (_, _)    -> invalid_pattern [%here]
                  | SumCase (_, _)        -> invalid_pattern [%here]
                  | BoolCase _            -> invalid_pattern [%here]
                in
                TC.return @@ PatternTree.NullaryConstructor new_field_binder
              end
            | UnaryConstructor old_field_binder -> begin
                let* new_field_binder : Binder.t =
                  match field_pattern with
                  | Binder pattern_binder -> Binder.unify old_field_binder pattern_binder
                  | Unit                  -> invalid_pattern [%here]
                  | ListCons (_, _)       -> invalid_pattern [%here]
                  | ListNil               -> invalid_pattern [%here]
                  | Tuple _               -> invalid_pattern [%here]
                  | EnumCase _            -> invalid_pattern [%here]
                  | VariantCase (_, _)    -> invalid_pattern [%here]
                  | SumCase (_, _)        -> invalid_pattern [%here]
                  | BoolCase _            -> invalid_pattern [%here]
                in
                TC.return @@ PatternTree.UnaryConstructor new_field_binder
              end
            | NAryConstructor { field_binders = old_field_binders; tuple_binder = old_tuple_binder } -> begin
                match field_pattern with
                | Tuple subpatterns  -> begin
                    (* We expect all subpatterns to be binders *)
                    let extract_identifier_from_binder (pattern : Pattern.t) : Binder.t TC.t =
                      match pattern with
                      | Binder binder -> TC.return binder
                      | _             -> TC.not_yet_implemented ~message:"only binder patterns supported; no nesting of patterns allowed for now" [%here] location
                    in
                    let* pattern_field_binders : Binder.t list =
                      TC.map subpatterns ~f:extract_identifier_from_binder
                    in
                    let* unified_field_binders : Binder.t list =
                      TC.map ~f:(Fn.uncurry Binder.unify) (List.zip_exn old_field_binders pattern_field_binders)
                    in
                    TC.return @@ PatternTree.NAryConstructor { field_binders = unified_field_binders; tuple_binder = old_tuple_binder }
                  end
                | Binder pattern_binder -> begin
                    (*
                       Example context

                         union A = { A1 : (int, int) }

                         match A_value {
                           A1(ns) => ...
                         }

                       All fields are bound to a single binder: ns is bound to the (int, int) pair.
                       The fields keep their binders (fresh ones, unless another pattern named them),
                       and ns is bound to the tuple rebuilt from them, as in

                         match A_value {
                           A1(x, y) => let ns = (x, y) in ...
                         }

                       The match always names every field (wildcards get generated names), so the rebuilt tuple can refer to
                       the field binders even if they are wildcards; they are left as they are, so that a later pattern C(x, y)
                       can still name them.
                    *)
                    let* new_tuple_binder : Binder.t =
                      Binder.unify old_tuple_binder pattern_binder
                    in
                    TC.return @@ PatternTree.NAryConstructor { field_binders = old_field_binders; tuple_binder = new_tuple_binder }
                  end
                | ListCons (_, _)    -> invalid_pattern [%here]
                | ListNil            -> invalid_pattern [%here]
                | EnumCase _         -> invalid_pattern [%here]
                | VariantCase (_, _) -> invalid_pattern [%here]
                | SumCase (_, _)     -> invalid_pattern [%here]
                | Unit               -> invalid_pattern [%here]
                | BoolCase _         -> invalid_pattern [%here]
              end
          in
          let data =
            (
              new_binder,
              new_field_binders,
              new_subtree
            )
          in
          TC.return begin
            Ast.Identifier.Map.overwrite
              table
              ~key:constructor_identifier
              ~data
          end
        in
        TC.return begin
          PatternTree.Variant {
            variant_identifier;
            table = updated_table
          }
        end
      end
    | Binder pattern_binder -> begin
        (*
           Example context:

             match ??? {
               x => ...      // if pattern_binder_wildcard == false
             }

           or

             match ??? {
               _ => ...      // if pattern_binder_wildcard == true
             }

           where x is not a constructor name.
        *)
        let* variant_definition =
          TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
        in
        let* updated_table : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t =
          let update_table
              (table                                  : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t)
              ((constructor_identifier, _field_types) : Ast.Identifier.t * Ast.Type.t list                                           ) : (Binder.t * PatternTree.variant_binders * PatternTree.t) Ast.Identifier.Map.t TC.t
            =
            let (old_binder, old_field_binders, old_subtree) : Binder.t * PatternTree.variant_binders * PatternTree.t =
              Ast.Identifier.Map.find_exn table constructor_identifier
            in
            let* new_binder =
              Binder.unify old_binder pattern_binder
            and* new_subtree =
              adorn old_subtree remaining_patterns true
            in
            let new_field_binders =
              old_field_binders
            in
            TC.return begin
              Ast.Identifier.Map.overwrite
                table
                ~key:constructor_identifier
                ~data:(new_binder, new_field_binders, new_subtree)
            end
          in
          TC.fold_left
            ~f:update_table
            ~init:table
            variant_definition.constructors
        in
        TC.return begin
          PatternTree.Variant {
            variant_identifier;
            table = updated_table
          }
        end
      end
    | EnumCase _         -> invalid_pattern [%here]
    | BoolCase _         -> invalid_pattern [%here]
    | Unit               -> invalid_pattern [%here]
    | ListCons (_, _)    -> invalid_pattern [%here]
    | ListNil            -> invalid_pattern [%here]
    | Tuple _            -> invalid_pattern [%here]
    | SumCase (_, _)     -> invalid_pattern [%here]

  and adorn_sum_node
      (left_type          : Ast.Type.t            )
      (right_type         : Ast.Type.t            )
      (when_left          : PatternTree.sum_branch)
      (when_right         : PatternTree.sum_branch)
      (pattern            : Pattern.t             )
      (remaining_patterns : Pattern.t list        )
      (gap_filling        : bool                  ) : PatternTree.t TC.t
    =
    match pattern with
    | SumCase (side, field_pattern) -> begin
        (*
           Example context:

             match ??? {
               Some(<field_pattern>) => ...
             }

           Only the branch for the given side is updated.
        *)
        let update_branch (branch : PatternTree.sum_branch) : PatternTree.sum_branch TC.t =
          let nested_pattern_not_supported (ocaml_location : Lexing.position) =
            TC.not_yet_implemented ~message:"only binder patterns supported in sum constructors" ocaml_location location
          in
          let* field_binder =
            match field_pattern with
            | Binder pattern_binder -> Binder.unify branch.field_binder pattern_binder
            | Unit                  -> TC.return branch.field_binder
            | ListCons (_, _)       -> nested_pattern_not_supported [%here]
            | ListNil               -> nested_pattern_not_supported [%here]
            | Tuple _               -> nested_pattern_not_supported [%here]
            | EnumCase _            -> nested_pattern_not_supported [%here]
            | VariantCase (_, _)    -> nested_pattern_not_supported [%here]
            | SumCase (_, _)        -> nested_pattern_not_supported [%here]
            | BoolCase _            -> nested_pattern_not_supported [%here]
          and* subtree =
            adorn branch.subtree remaining_patterns gap_filling
          in
          TC.return ({ branch with field_binder; subtree } : PatternTree.sum_branch)
        in
        let* when_left, when_right =
          match side with
          | Left  -> let* when_left  = update_branch when_left  in TC.return (when_left, when_right)
          | Right -> let* when_right = update_branch when_right in TC.return (when_left, when_right)
        in
        TC.return @@ PatternTree.Sum { left_type; right_type; when_left; when_right }
      end
    | Binder pattern_binder -> begin
        (*
           Example context:

             match ??? {
               x => ...
             }

           Both branches are affected.
        *)
        let update_branch (branch : PatternTree.sum_branch) : PatternTree.sum_branch TC.t =
          let* binder  = Binder.unify branch.binder pattern_binder
          and* subtree = adorn branch.subtree remaining_patterns true
          in
          TC.return ({ branch with binder; subtree } : PatternTree.sum_branch)
        in
        let* when_left  = update_branch when_left
        and* when_right = update_branch when_right
        in
        TC.return @@ PatternTree.Sum { left_type; right_type; when_left; when_right }
      end
    | EnumCase _         -> invalid_pattern [%here]
    | BoolCase _         -> invalid_pattern [%here]
    | Unit               -> invalid_pattern [%here]
    | ListCons (_, _)    -> invalid_pattern [%here]
    | ListNil            -> invalid_pattern [%here]
    | Tuple _            -> invalid_pattern [%here]
    | VariantCase (_, _) -> invalid_pattern [%here]

  in
  adorn pattern_tree tuple_subpatterns gap_filling


let rec build_leveled_match_statements
    (matched_identifiers : Ast.Identifier.t list)
    (pattern_tree        : PatternTree.t        )
    (output_type         : Ast.Type.t           ) : Ast.Statement.t TC.t
  =
  let invalid_number_of_tuple_elements (location : Lexing.position) =
    TC.fail location "invalid number of tuple elements"
  in
  let fail_due_to_unhandled_cases =
    (* should actually never be used given that Sail itself should fill in missing cases *)
    TC.return @@ Ast.Statement.Fail (output_type, "incomplete matching")
  in
  match pattern_tree with
  | Bool { when_true; when_false } -> begin
      match matched_identifiers with
      | [] -> invalid_number_of_tuple_elements [%here]
      | first_matched_identifier :: remaining_matched_identifiers -> begin
          let* when_true  = build_leveled_match_statements remaining_matched_identifiers when_true output_type
          and* when_false = build_leveled_match_statements remaining_matched_identifiers when_false output_type
          in
          TC.return begin
            Ast.Statement.Match begin
              MatchBool {
                condition = first_matched_identifier;
                when_true;
                when_false;
              }
            end
          end
        end
    end

  | Enum { enum_identifier; table } -> begin
      let enum_type = Ast.Type.Enum enum_identifier
      in
      match matched_identifiers with
      | [] -> invalid_number_of_tuple_elements [%here]
      | first_matched_identifier :: remaining_matched_identifiers -> begin
            (*
               The decorator adds an extra let if necessary.

                 match enum_value {
                   x => ...
                 }

               becomes

                 match enum_value {
                   Foo => let x = enum_value in ...,
                   Bar => let x = enum_value in ...,
                   ...
                 }

            *)
          let decorate_statement
              (binder    : Binder.t       )
              (statement : Ast.Statement.t) : Ast.Statement.t
            =
            if
              not binder.wildcard
            then
              Ast.Statement.Let {
                binder                 = binder.identifier;
                binding_statement_type = enum_type;
                binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (first_matched_identifier, enum_type));
                body_statement         = statement;
              }
            else
              statement
          in
          let* cases : Ast.Statement.t Ast.Identifier.Map.t =
            let table_pairs : (Ast.Identifier.t * (Binder.t * PatternTree.t)) list =
              Ast.Identifier.Map.to_alist table
            in
            let* statement_pairs : (Ast.Identifier.t * Ast.Statement.t) list =
              let update_pair
                  (enum_case         : Ast.Identifier.t        )
                  ((binder, subtree) : Binder.t * PatternTree.t) : (Ast.Identifier.t * Ast.Statement.t) TC.t
                =
                let* statement : Ast.Statement.t =
                  let* subtree_statement =
                    build_leveled_match_statements remaining_matched_identifiers subtree output_type
                  in
                  TC.return @@ decorate_statement binder subtree_statement
                in
                TC.return (enum_case, statement)
              in
              TC.map ~f:(Fn.uncurry update_pair) table_pairs
            in
            TC.return @@ Ast.Identifier.Map.of_alist_exn statement_pairs
          in
          TC.return begin
            Ast.Statement.Match begin
              MatchEnum {
                matched      = first_matched_identifier;
                matched_type = enum_identifier;
                cases;
              }
            end
          end
        end
    end

  | Variant { variant_identifier; table } -> begin
      match matched_identifiers with
      | [] -> invalid_number_of_tuple_elements [%here]
      | first_matched_identifier :: remaining_matched_identifiers -> begin
          let* cases : (Ast.Identifier.t list * Ast.Statement.t) Ast.Identifier.Map.t =
            let table_pairs : (Ast.Identifier.t * (Binder.t * PatternTree.variant_binders * PatternTree.t)) list =
              Ast.Identifier.Map.to_alist table
            in
            let* statement_pairs : (Ast.Identifier.t * (Ast.Identifier.t list * Ast.Statement.t)) list =
              let build_statement_pair
                  (constructor_identifier           : Ast.Identifier.t                                      )
                  ((binder, field_binders, subtree) : Binder.t * PatternTree.variant_binders * PatternTree.t) : (Ast.Identifier.t * (Ast.Identifier.t list * Ast.Statement.t)) TC.t
                =
                let* substatement =
                  let* substatement =
                    build_leveled_match_statements remaining_matched_identifiers subtree output_type
                  in
                  if
                    binder.wildcard
                  then
                    TC.return substatement
                  else
                    let variant_type =
                      Ast.Type.Variant variant_identifier
                    in
                    TC.return begin
                      Ast.Statement.Let {
                        binder                 = binder.identifier;
                        binding_statement_type = variant_type;
                        binding_statement      = Expression (Variable (first_matched_identifier, variant_type));
                        body_statement         = substatement
                      }
                    end
                in
                match field_binders with
                | NullaryConstructor field_binder -> begin
                    let statement =
                      if
                        field_binder.wildcard
                      then
                        substatement
                      else
                        (*
                           Sail rewrites sometimes produce

                             union A = {
                               A : unit
                             }

                             match A_value {
                               A(var) => func(var)
                             }

                           where var is bound to unit.
                           In other words, Sail wants to "recycle" the same unit value found in the variant value.
                        *)
                        Ast.Statement.Let {
                          binder                 = field_binder.identifier;
                          binding_statement_type = Unit;
                          binding_statement      = Expression (Value Unit);
                          body_statement         = substatement;
                        }
                    in
                    let* binder_for_unit =
                      TC.generate_unique_identifier ()
                    in
                    TC.return (constructor_identifier, ([binder_for_unit], statement))
                  end
                | UnaryConstructor field_binder -> begin
                    TC.return (constructor_identifier, ([field_binder.identifier], substatement))
                  end
                | NAryConstructor { field_binders; tuple_binder } -> begin
                    let field_binder_identifiers : Ast.Identifier.t list =
                      List.map ~f:(fun (binder : Binder.t) -> binder.identifier) field_binders
                    in
                    let* statement : Ast.Statement.t =
                      if
                        tuple_binder.wildcard
                      then
                        TC.return substatement
                      else begin
                        (*
                           C(e) => body becomes C(x1, ..., xn) => let e := (x1, ..., xn) in body.
                           As in Function.expression_of_tuple, a pair is bop.pair and a longer tuple is exp_tuple.
                        *)
                        let* field_types : Ast.Type.t list =
                          let* variant_definition =
                            TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
                          in
                          match List.find variant_definition.constructors ~f:(fun (id, _) -> Ast.Identifier.equal id constructor_identifier) with
                          | Some (_, field_types) -> TC.return field_types
                          | None                  -> TC.fail [%here] "constructor not found in its variant"
                        in
                        let* field_expressions : Ast.Expression.t list =
                          match List.zip field_binder_identifiers field_types with
                          | Ok pairs -> TC.return @@ List.map pairs ~f:(fun (identifier, typ) -> Ast.Expression.Variable (identifier, typ))
                          | Unequal_lengths -> TC.fail [%here] "number of field binders differs from number of fields"
                        in
                        let* tuple_expression : Ast.Expression.t =
                          match field_expressions with
                          | []       -> TC.fail [%here] "n-ary constructor without fields"
                          | [ _ ]    -> TC.fail [%here] "n-ary constructor with one field"
                          | [ x; y ] -> TC.return @@ Ast.Expression.BinaryOperation (Pair, x, y)
                          | elements -> TC.return @@ Ast.Expression.Tuple elements
                        in
                        TC.return begin
                          Ast.Statement.Let {
                            binder                 = tuple_binder.identifier;
                            binding_statement_type = Ast.Type.Tuple field_types;
                            binding_statement      = Expression tuple_expression;
                            body_statement         = substatement;
                          }
                        end
                      end
                    in
                    TC.return (constructor_identifier, (field_binder_identifiers, statement))
                  end
              in
              TC.map table_pairs ~f:(Fn.uncurry build_statement_pair)
            in
            TC.return @@ Ast.Identifier.Map.of_alist_exn statement_pairs
          in
          TC.return begin
            Ast.Statement.Match begin
              MatchVariant {
                matched      = first_matched_identifier;
                matched_type = variant_identifier;
                cases
              }
            end
          end
        end
    end

  | Sum { left_type; right_type; when_left; when_right } -> begin
      match matched_identifiers with
      | [] -> invalid_number_of_tuple_elements [%here]
      | first_matched_identifier :: remaining_matched_identifiers -> begin
          let sum_type = Ast.Type.Sum (left_type, right_type)
          in
          let build_case (branch : PatternTree.sum_branch) : (Ast.Identifier.t * Ast.Statement.t) TC.t =
            let* substatement =
              build_leveled_match_statements remaining_matched_identifiers branch.subtree output_type
            in
            let statement =
              if
                branch.binder.wildcard
              then
                substatement
              else
                Ast.Statement.Let {
                  binder                 = branch.binder.identifier;
                  binding_statement_type = sum_type;
                  binding_statement      = Expression (Variable (first_matched_identifier, sum_type));
                  body_statement         = substatement
                }
            in
            TC.return (branch.field_binder.identifier, statement)
          in
          let* when_left  = build_case when_left
          and* when_right = build_case when_right
          in
          TC.return begin
            Ast.Statement.Match begin
              MatchSum {
                matched = first_matched_identifier;
                left_type;
                right_type;
                when_left;
                when_right;
              }
            end
          end
        end
    end

  | Binder { matched_type = element_type; binder; subtree } -> begin
      match matched_identifiers with
      | [] -> invalid_number_of_tuple_elements [%here]
      | first_matched_identifier :: remaining_matched_identifiers -> begin
          let* substatement = build_leveled_match_statements remaining_matched_identifiers subtree output_type
          in
          if
            binder.wildcard
          then
            TC.return substatement
          else
            TC.return begin
              Ast.Statement.Let {
                binder                 = binder.identifier;
                binding_statement_type = element_type;
                binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (first_matched_identifier, element_type));
                body_statement         = substatement;
              }
          end
        end
    end

  | Leaf statement -> begin
      match matched_identifiers with
      | [] -> begin
          match statement with
          | None           -> fail_due_to_unhandled_cases
          | Some statement -> TC.return @@ statement
        end
      | _::_ -> invalid_number_of_tuple_elements [%here]
    end


(*
   Translates a Sail pattern (type S.typ S.apat) into our own pattern (type Pattern.t).
*)
let rec translate_pattern
    (matched_type : Ast.Type.t  )
    (sail_pattern : S.typ S.apat) : Pattern.t TC.t
  =
  let S.AP_aux (unwrapped_sail_pattern, _annotation) = sail_pattern
  in
  let matched_type = Ast.Type.strip_family matched_type
  in

  let translate_variable_pattern (sail_name : S.Jib.name) : Pattern.t TC.t =
    let* identifier = Identifier.translate_identifier [%here] @@ Sail.id_of_name sail_name
    in
    TC.return @@ Pattern.Binder { identifier; wildcard = false }

  and translate_wildcard_pattern () : Pattern.t TC.t =
    let* binder = Binder.generate_wildcard
    in
    TC.return @@ Pattern.Binder binder

  and unexpected_pattern (location : Lexing.position) =
    let error_message =
      Printf.sprintf
        "expected pattern %s while matching type %s"
        (StringOf.Sail.apat sail_pattern)
        (FExpr.to_string @@ Ast.Type.to_fexpr matched_type)
    in
    TC.fail location error_message

  and translate_tuple_pattern
      (subpatterns : S.typ S.apat list)
      (subtypes    : Ast.Type.t list  ) : Pattern.t TC.t
    =
    match List.zip subtypes subpatterns with
    | Ok pairs -> begin
        let* translated_subpatterns =
          TC.map ~f:(Fn.uncurry translate_pattern) pairs
        in
        TC.return @@ Pattern.Tuple translated_subpatterns
      end
    | Unequal_lengths -> TC.fail [%here] "expected as many types as patterns in tuple"

  in
  let translate_pattern_for_atomic_type () =
    match unwrapped_sail_pattern with
    | AP_id (sail_identifier, _sail_type) -> translate_variable_pattern sail_identifier
    | AP_wild _sail_type                  -> translate_wildcard_pattern ()
    | _                                   -> unexpected_pattern [%here]

  in
  match matched_type with
  | List element_type -> begin
      match unwrapped_sail_pattern with
      | AP_cons (head_pattern, tail_pattern) -> begin
          let* head_pattern = translate_pattern element_type head_pattern
          and* tail_pattern = translate_pattern matched_type tail_pattern
          in
          TC.return @@ Pattern.ListCons (head_pattern, tail_pattern)
        end
      | AP_nil _typ                   -> TC.return @@ Pattern.ListNil
      | AP_id (identifier, _sail_typ) -> translate_variable_pattern identifier
      | AP_wild _type                 -> translate_wildcard_pattern ()
      | _                             -> unexpected_pattern [%here]
    end

  | Enum enum_identifier -> begin
      match unwrapped_sail_pattern with
      | AP_id (sail_identifier, _sail_type) -> begin
          let* identifier =
            Identifier.translate_identifier [%here] @@ Sail.id_of_name sail_identifier
          in
          let* enum_definition =
            TC.lookup_definition @@ Ast.Definition.Select.(type_definition @@ of_enum_named enum_identifier)
          in
          if
            List.mem enum_definition.cases identifier ~equal:Ast.Identifier.equal
          then
            TC.return @@ Pattern.EnumCase identifier
          else
            TC.return @@ Pattern.Binder { identifier; wildcard = false }
        end
      | AP_wild _type -> translate_wildcard_pattern ()
      | _ -> unexpected_pattern [%here]
    end

  | Unit -> begin
      match unwrapped_sail_pattern with
      | AP_id (sail_identifier, _sail_type) -> translate_variable_pattern sail_identifier
      | AP_wild _type                       -> translate_wildcard_pattern ()
      | _                                   -> unexpected_pattern [%here]
    end

  | Tuple subtypes -> begin
      match unwrapped_sail_pattern with
      | AP_tuple sail_subpatterns           -> translate_tuple_pattern sail_subpatterns subtypes
      | AP_id (sail_identifier, _sail_type) -> translate_variable_pattern sail_identifier
      | AP_wild _type                       -> translate_wildcard_pattern ()
      | _                                   -> unexpected_pattern [%here]
    end

  | Variant variant_identifier -> begin
      match unwrapped_sail_pattern with
      | AP_app (head_sail_identifier, sail_subpattern, _sail_type) -> begin
          let* head_identifier =
            Identifier.translate_identifier [%here] @@ Sail.id_of_constructor_id head_sail_identifier
          in
          (* In a monomorphic copy of a union with type parameters, the constructor can have another name (see UnionInstances) *)
          let* head_identifier =
            let* union_instances = TC.union_instances
            in
            TC.return @@ UnionInstances.constructor_in union_instances variant_identifier head_identifier
          in
          let* variant_definition =
            TC.lookup_definition @@ Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
          in
          match List.find variant_definition.constructors ~f:(Ast.Identifier.equal head_identifier <. fst) with (* todo create separate function *)
          | Some (constructor_identifier, field_types) -> begin
              let field_type : Ast.Type.t =
                match field_types with
                | []  -> Ast.Type.Unit
                | [t] -> t
                | ts  -> Ast.Type.Tuple ts
              in
              let* subpattern =
                translate_pattern field_type sail_subpattern
              in
              TC.return @@ Pattern.VariantCase (constructor_identifier, subpattern)
            end
          | None -> begin
              (* This really should never occur *)
              let error_message =
                Printf.sprintf
                  "variant %s has no constructor %s"
                  (Ast.Identifier.to_string variant_identifier)
                  (Ast.Identifier.to_string head_identifier)
              in
              TC.fail [%here] error_message
            end
        end
      | AP_id (sail_identifier, _sail_type) -> translate_variable_pattern sail_identifier
      | AP_wild _sail_type                  -> translate_wildcard_pattern ()
      | _                                   -> unexpected_pattern [%here]
    end

  | Sum (left_type, right_type) -> begin
      match unwrapped_sail_pattern with
      | AP_app (head_sail_identifier, sail_subpattern, _sail_type) -> begin
          let* head_identifier =
            Identifier.translate_identifier [%here] @@ Sail.id_of_constructor_id head_sail_identifier
          in
          let* sum_constructor =
            TC.lookup_sum_by_constructor head_identifier
          in
          match sum_constructor with
          | Some (_sum_definition, side) -> begin
              let field_type : Ast.Type.t =
                match side with
                | Left  -> left_type
                | Right -> right_type
              in
              let* subpattern =
                translate_pattern field_type sail_subpattern
              in
              TC.return @@ Pattern.SumCase (side, subpattern)
            end
          | None -> begin
              let error_message =
                Printf.sprintf
                  "%s is not a constructor of a union translated to a sum"
                  (Ast.Identifier.to_string head_identifier)
              in
              TC.fail [%here] error_message
            end
        end
      | AP_id (sail_identifier, _sail_type) -> translate_variable_pattern sail_identifier
      | AP_wild _sail_type                  -> translate_wildcard_pattern ()
      | _                                   -> unexpected_pattern [%here]
    end

  | Int _              -> translate_pattern_for_atomic_type ()
  | Bool               -> translate_pattern_for_atomic_type ()
  | String             -> translate_pattern_for_atomic_type ()
  | Bit                -> translate_pattern_for_atomic_type ()
  | Bitvector _        -> translate_pattern_for_atomic_type ()
  | Record _           -> translate_pattern_for_atomic_type ()
  | Application (_, _) -> translate_pattern_for_atomic_type ()
  | Alias (_, aliased) -> translate_pattern aliased sail_pattern  (* type ext_data_addr_error = (CapEx, capreg_idx) *)
  | Range (_, _)       -> translate_pattern_for_atomic_type ()
  | Function _         -> translate_pattern_for_atomic_type ()
  | TypeVariable _     -> translate_pattern_for_atomic_type ()
  | Nat                -> translate_pattern_for_atomic_type ()
  | Vector _           -> translate_pattern_for_atomic_type ()
  | Implicit _         -> TC.fail [%here] "should not occur"


let translate_case
    (location       : S.l            )
    (matched_type   : Ast.Type.t     )
    (sail_pattern   : S.typ S.apat   )
    (sail_condition : S.typ S.aexp   )
    (body           : Ast.Statement.t) : (Pattern.t * Ast.Statement.t) TC.t
  =
  let* pattern =
    let* pattern =
      translate_pattern matched_type sail_pattern
    in
    let free_variables =
      Ast.Statement.free_variables body
    in
    TC.return @@ Pattern.upgrade_unused_binders_to_wildcards pattern free_variables
  in
  let S.AE_aux (unwrapped_sail_condition, _) = sail_condition
  in
  (*
     Check that the condition is simply true; we expect this to be the case if the correct rewrites have been activated
     We match each case explicitly so that in case of failure, we know immediately which exact case caused it.
  *)
  let* () =
    match unwrapped_sail_condition with
    | AE_val value -> begin
        match value with
        | AV_lit (literal, _) -> begin
            let S.L_aux (unwrapped_literal, _) = literal
            in
            match unwrapped_literal with
            | L_unit             -> TC.not_yet_implemented [%here] location
            | L_true             -> TC.return ()
            | L_false            -> TC.not_yet_implemented [%here] location
            | L_num _            -> TC.not_yet_implemented [%here] location
            | L_hex _            -> TC.not_yet_implemented [%here] location
            | L_bin _            -> TC.not_yet_implemented [%here] location
            | L_string _         -> TC.not_yet_implemented [%here] location
            | L_real _           -> TC.not_yet_implemented [%here] location
          end
        | AV_id (_, _)           -> TC.not_yet_implemented [%here] location
        | AV_ref (_, _)          -> TC.not_yet_implemented [%here] location
        | AV_tuple _             -> TC.not_yet_implemented [%here] location
        | AV_list (_, _)         -> TC.not_yet_implemented [%here] location
        | AV_vector (_, _)       -> TC.not_yet_implemented [%here] location
        | AV_record (_, _)       -> TC.not_yet_implemented [%here] location
        | AV_cval (_, _)         -> TC.not_yet_implemented [%here] location
        | AV_abstract (_, _)     -> TC.not_yet_implemented [%here] location
        | AV_undef _             -> TC.not_yet_implemented [%here] location
      end
    | AE_app (_, _, _)           -> TC.not_yet_implemented [%here] location
    | AE_typ (_, _)              -> TC.not_yet_implemented [%here] location
    | AE_assign (_, _)           -> TC.not_yet_implemented [%here] location
    | AE_let (_, _, _, _, _, _)  -> TC.not_yet_implemented [%here] location
    | AE_block (_, _, _)         -> TC.not_yet_implemented [%here] location
    | AE_return (_, _)           -> TC.not_yet_implemented [%here] location
    | AE_exit (_, _)             -> TC.not_yet_implemented [%here] location
    | AE_throw (_, _)            -> TC.not_yet_implemented [%here] location
    | AE_if (_, _, _, _)         -> TC.not_yet_implemented [%here] location
    | AE_field (_, _, _)         -> TC.not_yet_implemented [%here] location
    | AE_match (_, _, _)         -> TC.not_yet_implemented [%here] location
    | AE_try (_, _, _)           -> TC.not_yet_implemented [%here] location
    | AE_struct_update (_, _, _) -> TC.not_yet_implemented [%here] location
    | AE_for (_, _, _, _, _, _)  -> TC.not_yet_implemented [%here] location
    | AE_loop (_, _, _)          -> TC.not_yet_implemented [%here] location
    | AE_short_circuit (_, _, _) -> TC.not_yet_implemented [%here] location
  in
  TC.return (pattern, body)


(*
   Matching lists currently only supports very specific patterns.

   * Empty and nonempty list:

       match list {
         [| |] => ...,
         x :: xs => ...
       }

   * Empty, singleton and 2+ list:

       match list {
         [| |] => ...,
         [| x |] => ...,
         x :: y :: rest => ...
       }

   The match cases can be in any order.
   Subpatterns are not allowed in the current implementation.
*)
let translate_list_match
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (element_type       : Ast.Type.t                        )
    (cases              : (Pattern.t * Ast.Statement.t) list) : Ast.Statement.t TC.t
  =
  let translate
      (matched_identifier : Ast.Identifier.t)
      (head_identifier    : Ast.Identifier.t)
      (tail_identifier    : Ast.Identifier.t)
      (cons_body          : Ast.Statement.t )
      (nil_body           : Ast.Statement.t ) : Ast.Statement.t TC.t
    =
    TC.return begin
      Ast.Statement.Match begin
        MatchList {
          matched      = matched_identifier                           ;
          element_type                                                ;
          when_cons    = (head_identifier, tail_identifier, cons_body);
          when_nil     = nil_body                                     ;
        }
      end
    end
  in
  let cases_sorted_by_pattern_depth =
    let rec pattern_depth (pattern : Pattern.t) : int =
      let fail () =
        failwith "unexpected pattern; only patterns applicable on lists should appear"
      in
      match pattern with
      | ListCons (_, tail) -> 1 + pattern_depth tail
      | ListNil            -> 0
      | Binder _           -> 0
      | Tuple _            -> fail ()
      | EnumCase _         -> fail ()
      | BoolCase _         -> fail ()
      | VariantCase (_, _) -> fail ()
      | SumCase (_, _)     -> fail ()
      | Unit               -> fail ()

    in
    let compare (p1, _) (p2, _) =
      pattern_depth p1 - pattern_depth p2
    in
    List.sort cases ~compare
  in
  match cases_sorted_by_pattern_depth with
  | [ (Pattern.Binder { identifier = binder_identifier; _ }, body) ] -> begin
      (*
         We're dealing with

           match lst {
             xs => body
           }

         which we translate to

           let xs = lst in body
      *)
      let matched_type = Ast.Type.List element_type
      in
      TC.return @@ Ast.Statement.Let {
        binder                 = binder_identifier;
        binding_statement_type = matched_type;
        binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (matched_identifier, matched_type));
        body_statement         = body
      }
    end
  | [ (Pattern.ListNil, nil_body);
      (Pattern.ListCons (Pattern.Binder { identifier = head_identifier; _ }, Pattern.Binder { identifier = tail_identifier; _ }), cons_body) ] -> begin
      translate matched_identifier head_identifier tail_identifier cons_body nil_body
    end
  | [ (Pattern.ListNil, if_empty_list);
      (Pattern.ListCons (Pattern.Binder { identifier = first_identifier_1; wildcard = wildcard_1 },
                         Pattern.ListNil),
       if_singleton_list);
      (Pattern.ListCons (Pattern.Binder { identifier = first_identifier_2; wildcard = wildcard_2 },
                         Pattern.ListCons (Pattern.Binder { identifier = second_identifier; _ },
                                           Pattern.Binder { identifier = rest_identifier; _ })),
       if_two_or_more_elements) ] -> begin
      (*
         We're dealing with

           match lst {
             [| |] => if_empty_list,
             [| first_identifier_1 |] => if_singleton_list,
             first_identifier_2 :: second_identifier :: rest_identifier => if_two_or_more_elements
           }

         Note that this implementation expects that, in case neither is a wildcard, first_identifier_1 equals first_identifier_2,.
      *)
      let are_first_element_binders_consistent =
        if
          wildcard_1 || wildcard_2
        then
          true
        else
          Ast.Identifier.equal first_identifier_1 first_identifier_2
      in
      if
        not are_first_element_binders_consistent
      then
        TC.not_yet_implemented ~message:"differently named first elements in list matching patterns" [%here] location
      else begin
        let first_identifier = first_identifier_1
        in
        let* tail_identifier =
          TC.generate_unique_identifier ()
        in
        let* inner_match =
          translate tail_identifier second_identifier rest_identifier if_two_or_more_elements if_singleton_list
        in
        translate matched_identifier first_identifier tail_identifier inner_match if_empty_list
      end
    end
  | _ -> TC.not_yet_implemented [%here] location


(* Replaces the first of the cases selected by is_merged by merged_case and drops the others *)
let replace_merged_cases
    (cases        : (Pattern.t * Ast.Statement.t) list )
    ~(is_merged   : Pattern.t * Ast.Statement.t -> bool)
    ~(merged_case : Pattern.t * Ast.Statement.t        ) : (Pattern.t * Ast.Statement.t) list
  =
  let rec replace (cases : (Pattern.t * Ast.Statement.t) list) (replaced : bool) : (Pattern.t * Ast.Statement.t) list =
    match cases with
    | []           -> []
    | case :: rest -> begin
        if
          is_merged case
        then
          if
            replaced
          then
            replace rest true
          else
            merged_case :: replace rest true
        else
          case :: replace rest replaced
      end
  in
  replace cases false


(* Does every value that pattern_2 matches also match pattern_1? (A sufficient test, on the patterns' structure.) *)
let rec subsumes (pattern_1 : Pattern.t) (pattern_2 : Pattern.t) : bool =
  match pattern_1, pattern_2 with
  | Binder _, _                                        -> true
  | Unit, Unit                                         -> true
  | ListNil, ListNil                                   -> true
  | ListCons (head_1, tail_1), ListCons (head_2, tail_2) -> subsumes head_1 head_2 && subsumes tail_1 tail_2
  | Tuple subpatterns_1, Tuple subpatterns_2           -> begin
      match List.zip subpatterns_1 subpatterns_2 with
      | Ok pairs        -> List.for_all pairs ~f:(fun (x, y) -> subsumes x y)
      | Unequal_lengths -> false
    end
  | EnumCase identifier_1, EnumCase identifier_2       -> Ast.Identifier.equal identifier_1 identifier_2
  | VariantCase (constructor_1, field_1), VariantCase (constructor_2, field_2) -> Ast.Identifier.equal constructor_1 constructor_2 && subsumes field_1 field_2
  | SumCase (side_1, value_1), SumCase (side_2, value_2) -> Ast.SumSide.equal side_1 side_2 && subsumes value_1 value_2
  | BoolCase value_1, BoolCase value_2                 -> Bool.equal value_1 value_2
  | (Unit | ListNil | ListCons (_, _) | Tuple _ | EnumCase _ | VariantCase (_, _) | SumCase (_, _) | BoolCase _), _ -> false


(* Is the pattern nested, i.e., something else than a binder or unit? *)
let is_nested_pattern (pattern : Pattern.t) : bool =
  match pattern with
  | Binder _           -> false
  | Unit               -> false
  | ListCons (_, _)    -> true
  | ListNil            -> true
  | Tuple _            -> true
  | EnumCase _         -> true
  | VariantCase (_, _) -> true
  | SumCase (_, _)     -> true
  | BoolCase _         -> true


(*
   Patterns nested inside the fields of a constructor, e.g.,

     match v {
       C(E(_), _) => b1,
       C(e, _)    => b2,
       D(x)       => b3,
       w          => b4
     }

   The pattern tree of a variant match only supports binders for the fields.
   All cases for such a constructor C are therefore merged into one case that binds the fields to fresh variables
   and matches them as a tuple, using the cases for C and the catch-all cases, in their order:

     match v {
       C(f1, f2) => match (f1, f2) {
                      (E(_), _) => b1,
                      (e, _)    => b2,
                      (_, _)    => let w = v in b4
                    },
       D(x)      => b3,
       w         => b4
     }

   The merged case takes the place of the first case for C. Constructors whose cases only bind their fields are left alone.
   The match on a single field is translated by translate_field_match (translate_cases), so that patterns nested
   deeper (C1(B1(A1(a, b)))) are merged at that level in turn.
*)
let merge_nested_constructor_patterns
    ~(translate_field_match : S.l -> Ast.Identifier.t -> Ast.Type.t -> (Pattern.t * Ast.Statement.t) list -> Ast.Type.t -> Ast.Statement.t TC.t)
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (variant_identifier : Ast.Identifier.t                  )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : (Pattern.t * Ast.Statement.t) list TC.t
  =
  let* variant_definition =
    TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
  in
  let variant_type : Ast.Type.t =
    Ast.Type.Variant variant_identifier
  in
  let is_nested = is_nested_pattern
  in
  (* The subpatterns of the fields of constructor C, given the pattern in C(pattern), if that pattern is a list of subpatterns *)
  let field_subpatterns
      (field_count : int      )
      (pattern     : Pattern.t) : Pattern.t list option
    =
    match field_count, pattern with
    | 0, _                -> None
    | 1, _                -> Some [ pattern ]
    | _, Tuple subpatterns -> Some subpatterns
    | _, _                -> None
  in
  let has_nested_case
      ((constructor_identifier, field_types) : Ast.Identifier.t * Ast.Type.t list) : bool
    =
    List.exists cases ~f:(fun ((pattern, _) : Pattern.t * Ast.Statement.t) ->
        match pattern with
        | VariantCase (case_constructor, field_pattern) when Ast.Identifier.equal case_constructor constructor_identifier -> begin
            match field_subpatterns (List.length field_types) field_pattern with
            | Some subpatterns -> List.exists subpatterns ~f:is_nested
            | None             -> false
          end
        | VariantCase (_, _) -> false
        | Binder _           -> false
        | Unit               -> false
        | ListCons (_, _)    -> false
        | ListNil            -> false
        | Tuple _            -> false
        | EnumCase _         -> false
        | SumCase (_, _)     -> false
        | BoolCase _         -> false
      )
  in
  let merge_constructor
      (cases                                 : (Pattern.t * Ast.Statement.t) list)
      ((constructor_identifier, field_types) : Ast.Identifier.t * Ast.Type.t list ) : (Pattern.t * Ast.Statement.t) list TC.t
    =
    let field_count = List.length field_types
    in
    let* field_identifiers : Ast.Identifier.t list =
      TC.repeat field_count ~f:(TC.generate_unique_identifier ())
    in
    let wildcards () : Pattern.t list TC.t =
      TC.repeat field_count ~f:(let* binder = Binder.generate_wildcard in TC.return @@ Pattern.Binder binder)
    in
    let tuple_of_fields : Ast.Expression.t option =
      match List.map (List.zip_exn field_identifiers field_types) ~f:(fun (identifier, typ) -> Ast.Expression.Variable (identifier, typ)) with
      | []       -> None
      | [ x ]    -> Some x
      | [ x; y ] -> Some (Ast.Expression.BinaryOperation (Pair, x, y))
      | elements -> Some (Ast.Expression.Tuple elements)
    in
    let field_type : Ast.Type.t =
      match field_types with
      | [ typ ] -> typ
      | _       -> Ast.Type.Tuple field_types
    in
    let is_case_for_constructor ((pattern, _) : Pattern.t * Ast.Statement.t) : bool =
      match pattern with
      | VariantCase (case_constructor, _) -> Ast.Identifier.equal case_constructor constructor_identifier
      | Binder _           -> false
      | Unit               -> false
      | ListCons (_, _)    -> false
      | ListNil            -> false
      | Tuple _            -> false
      | EnumCase _         -> false
      | SumCase (_, _)     -> false
      | BoolCase _         -> false
    in
    (* The cases of the match on the fields *)
    let* inner_cases : (Pattern.t list * Ast.Statement.t) list =
      let inner_case ((pattern, body) : Pattern.t * Ast.Statement.t) : (Pattern.t list * Ast.Statement.t) option TC.t =
        match pattern with
        | VariantCase (case_constructor, field_pattern) -> begin
            if
              not (Ast.Identifier.equal case_constructor constructor_identifier)
            then
              TC.return None
            else begin
              match field_subpatterns field_count field_pattern, field_pattern with
              | Some subpatterns, _ -> TC.return @@ Some (subpatterns, body)
              | None, Binder binder -> begin
                  (* C(e) binds e to the tuple of all fields *)
                  let* subpatterns = wildcards ()
                  in
                  match binder.wildcard, tuple_of_fields with
                  | true , _                     -> TC.return @@ Some (subpatterns, body)
                  | false, Some tuple_of_fields -> begin
                      let body : Ast.Statement.t =
                        Let {
                          binder                 = binder.identifier;
                          binding_statement_type = field_type;
                          binding_statement      = Expression tuple_of_fields;
                          body_statement         = body;
                        }
                      in
                      TC.return @@ Some (subpatterns, body)
                    end
                  | false, None -> TC.fail [%here] "constructor without fields"
                end
              | None, _ -> TC.fail [%here] "pattern is incompatible with the fields of the constructor"
            end
          end
        | Binder binder -> begin
            (* A catch-all case also covers C *)
            let* subpatterns = wildcards ()
            in
            let body : Ast.Statement.t =
              if
                binder.wildcard
              then
                body
              else
                Let {
                  binder                 = binder.identifier;
                  binding_statement_type = variant_type;
                  binding_statement      = Expression (Variable (matched_identifier, variant_type));
                  body_statement         = body;
                }
            in
            TC.return @@ Some (subpatterns, body)
          end
        | Unit               -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | ListCons (_, _)    -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | ListNil            -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | Tuple _            -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | EnumCase _         -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | SumCase (_, _)     -> TC.fail [%here] "pattern is incompatible with type of value being matched"
        | BoolCase _         -> TC.fail [%here] "pattern is incompatible with type of value being matched"
      in
      let* inner_cases = TC.map cases ~f:inner_case
      in
      TC.return @@ List.filter_opt inner_cases
    in
    let* inner_match : Ast.Statement.t =
      match field_identifiers, field_types with
      | [ field_identifier ], [ single_field_type ] -> begin
          let single_field_cases =
            List.map inner_cases ~f:(fun (subpatterns, statement) ->
                match subpatterns with
                | [ subpattern ] -> (subpattern, statement)
                | _              -> failwith "bug: a constructor with one field has one subpattern per case"
              )
          in
          translate_field_match location field_identifier single_field_type single_field_cases output_type
        end
      | _, _ -> begin
          let* empty_pattern_tree =
            build_empty_pattern_tree location field_types
          in
          let* pattern_tree =
            TC.fold_left
              inner_cases
              ~f:(fun tree (subpatterns, statement) -> adorn_pattern_tree location tree subpatterns statement)
              ~init:empty_pattern_tree
          in
          build_leveled_match_statements field_identifiers pattern_tree output_type
        end
    in
    let merged_case : Pattern.t * Ast.Statement.t =
      let field_binders : Pattern.t list =
        List.map field_identifiers ~f:(fun identifier -> Pattern.Binder { identifier; wildcard = false })
      in
      let field_pattern : Pattern.t =
        match field_binders with
        | [ binder ] -> binder
        | binders    -> Tuple binders
      in
      (VariantCase (constructor_identifier, field_pattern), inner_match)
    in
    TC.return @@ replace_merged_cases cases ~is_merged:is_case_for_constructor ~merged_case
  in
  TC.fold_left
    (List.filter variant_definition.constructors ~f:has_nested_case)
    ~init:cases
    ~f:merge_constructor


let translate_variant_match
    ~(translate_field_match : S.l -> Ast.Identifier.t -> Ast.Type.t -> (Pattern.t * Ast.Statement.t) list -> Ast.Type.t -> Ast.Statement.t TC.t)
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (variant_identifier : Ast.Identifier.t                  )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let* cases =
    merge_nested_constructor_patterns ~translate_field_match location matched_identifier variant_identifier cases output_type
  in
  let* empty_pattern_tree =
    build_empty_pattern_tree
      location
      [ Ast.Type.Variant variant_identifier ]
  in
  let* pattern_tree =
    TC.fold_left
      cases
      ~f:(fun tree (pattern, statement) -> adorn_pattern_tree location tree [ pattern ] statement)
      ~init:empty_pattern_tree
  in
  let* result = build_leveled_match_statements [ matched_identifier ] pattern_tree output_type
  in
  TC.return result


(*
   Creates a match-statement of the form

     match matched {
       (x1, x2, ..., xn) => body
     }

   where
   - matched is a variable containing a tuple with elements of types element_types
   - x1, x2, ..., xn are generated binders
   - body is produced by calling body_builder with x1, x2, ..., xn
*)
let create_tuple_match
    (matched       : Ast.Identifier.t                             )
    (element_types : Ast.Type.t list                              )
    (body_builder  : Ast.Identifier.t list -> Ast.Statement.t TC.t) : Ast.Statement.t TC.t
  =
  let tuple_size =
    List.length element_types
  in
  let* binder_identifiers =
    TC.generate_unique_identifiers tuple_size
  in
  let* body =
    body_builder binder_identifiers
  in
  let binders =
    List.zip_exn binder_identifiers element_types
  in
  match binders with
  | []  -> TC.fail [%here] "empty tuple should not occur"
  | [_] -> TC.fail [%here] "singleton tuple should not occur"
  | [ (id_fst, type_fst); (id_snd, type_snd) ] -> begin
      TC.return begin
        Ast.Statement.Match begin
          MatchProduct {
            matched;
            type_fst;
            type_snd;
            id_fst;
            id_snd;
            body;
          }
        end
      end
    end
  | _ -> begin
      TC.return begin
        Ast.Statement.Match begin
          MatchTuple {
            matched;
            binders;
            body;
          }
        end
      end
    end


let translate_tuple_match
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (element_types      : Ast.Type.t list                   )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let* cases : (Pattern.t list * Ast.Statement.t) list =
    let retrieve_tuple_subpatterns (pattern : Pattern.t) : Pattern.t list TC.t =
      match pattern with
      | Tuple subpatterns -> TC.return subpatterns
      | _                 -> TC.fail [%here] "expected a tuple pattern"
    in
    let process_case ((pattern, statement) : Pattern.t * Ast.Statement.t) : (Pattern.t list * Ast.Statement.t) TC.t =
      let* subpatterns = retrieve_tuple_subpatterns pattern
      in
      TC.return (subpatterns, statement)
    in
    TC.map ~f:process_case cases
  in
  let* optimal_tree, optimal_permuter =
    let build_pattern_tree_using_permuter (permuter : <permute : 'a. 'a list -> 'a list>) : PatternTree.t TC.t
      =
      let* initial_tree =
        build_empty_pattern_tree
          location
          (permuter#permute element_types)
      in
      let* adorned_tree =
        TC.fold_left
          ~init:initial_tree
          ~f:(fun tree (subpatterns, statement) -> adorn_pattern_tree location tree (permuter#permute subpatterns) statement)
          cases
      in
      let* () = TC.log [%here] Logging.debug @@ lazy (PP.format "Built pattern tree with %d nodes" (PatternTree.count_nodes adorned_tree))
      in
      TC.return adorned_tree
    in
    let permuters : <permute : 'a. 'a list -> 'a list> list =
      let permutations : int list list =
        Sequence.to_list @@ Sequence.take (Sequence.permutations @@ List.indices element_types) (Configuration.(get pattern_tree_maximum_permutations))
      in
      List.map ~f:List.create_permuter permutations
    in
    let* triples_of_tree_size_permuter =
      let build permuter =
        let format_error (error : TC.Error.t) =
          PP.vertical [
            PP.string "Error occurred while optimizing tree; ignoring it";
            PP.string @@ TC.Error.to_string error
          ]
        in
        TC.recover begin
          let* tree =
            build_pattern_tree_using_permuter permuter
          in
          TC.return @@ Some (tree, PatternTree.count_nodes tree, permuter)
        end (fun error -> let* () = TC.log [%here] Logging.warning (lazy (format_error error))  in TC.return None)
      in
      TC.filter_map ~f:build permuters
    in
    let optimal_result =
      List.min_elt
        ~compare:(fun (_, size1, _) (_, size2, _) -> Int.compare size1 size2)
        triples_of_tree_size_permuter
    in
    match optimal_result with
    | Some (smallest_tree, smallest_size, optimal_permuter) -> begin
        let* () =
          let message = lazy begin
            let tree_sizes =
              String.concat ~sep:", " @@ List.map ~f:(Int.to_string <. Tuple.Triple.second) triples_of_tree_size_permuter
            in
            PP.format "Pattern tree sizes: [%s], smallest is %d" tree_sizes smallest_size
          end
          in
          TC.log [%here] Logging.info message
        in
        TC.return (smallest_tree, optimal_permuter)
      end
    | None -> TC.fail [%here] "Failed to produce single pattern tree"
  in
  let builder (binder_identifiers : Ast.Identifier.t list) : Ast.Statement.t TC.t =
    build_leveled_match_statements (optimal_permuter#permute binder_identifiers) optimal_tree output_type
  in
  let* result =
    create_tuple_match
      matched_identifier
      element_types
      builder
  in
  TC.return result


let translate_unit_match
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  match cases with
  | [ (pattern, statement) ] -> begin
      let* pattern_tree =
        let* tree =
          build_empty_pattern_tree
            location
            [ Ast.Type.Unit ]
        in
        adorn_pattern_tree
          location
          tree
          [ pattern ]
          statement
      in
      build_leveled_match_statements
        [ matched_identifier ]
        pattern_tree
        output_type
    end
  | _ -> TC.fail [%here] "invalid number of cases"


let translate_enum_match
    (location          : S.l                                )
    (matched_identifier : Ast.Identifier.t                  )
    (enum_identifier    : Ast.Identifier.t                  )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let* empty_pattern_tree =
    build_empty_pattern_tree
      location
      [ Ast.Type.Enum enum_identifier ]
  in
  let* pattern_tree =
    TC.fold_left
      cases
      ~f:(fun tree (pattern, statement) -> adorn_pattern_tree location tree [ pattern ] statement)
      ~init:empty_pattern_tree
  in
  build_leveled_match_statements [ matched_identifier ] pattern_tree output_type


(*
   A match on a bool, such as the one Sail's mapping rewrites make for bool_not_bits in sail-riscv's decoder:

     match bool_not_bits_backwards(b) { s => Some(DIV(rs2, rs1, rd, s)) }

   The Bool pattern tree node keeps no binders, so a case with a binder becomes a case with a wildcard
   whose body binds the matched value first:

     match v { _ => let s = v in Some(DIV(rs2, rs1, rd, s)) }
*)
let translate_bool_match
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let bind_binder ((pattern, statement) : Pattern.t * Ast.Statement.t) : Pattern.t * Ast.Statement.t =
    match pattern with
    | Binder { identifier; wildcard = false } -> begin
        let statement =
          Ast.Statement.Let {
            binder                 = identifier;
            binding_statement_type = Ast.Type.Bool;
            binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (matched_identifier, Ast.Type.Bool));
            body_statement         = statement;
          }
        in
        (Pattern.Binder { identifier; wildcard = true }, statement)
      end
    | Binder { wildcard = true; _ } -> (pattern, statement)
    | BoolCase _                    -> (pattern, statement)
    | ListCons (_, _)               -> (pattern, statement)
    | ListNil                       -> (pattern, statement)
    | Tuple _                       -> (pattern, statement)
    | EnumCase _                    -> (pattern, statement)
    | VariantCase (_, _)            -> (pattern, statement)
    | SumCase (_, _)                -> (pattern, statement)
    | Unit                          -> (pattern, statement)
  in
  let* empty_pattern_tree =
    build_empty_pattern_tree
      location
      [ Ast.Type.Bool ]
  in
  let* pattern_tree =
    TC.fold_left
      (List.map ~f:bind_binder cases)
      ~f:(fun tree (pattern, statement) -> adorn_pattern_tree location tree [ pattern ] statement)
      ~init:empty_pattern_tree
  in
  build_leveled_match_statements [ matched_identifier ] pattern_tree output_type


(*
   The cases of a match on a tuple, with each case that matches the whole tuple at once (a wildcard or a variable)
   replaced by a tuple of wildcards, as the tuple match expects a tuple pattern in every case.
   The tuple is matched through the variable v that holds it (matched_identifier); a variable case binds v itself,
   so the tuple is not computed again:

     match v { (red, y) => y, _ => 0 }       becomes   match v { (red, y) => y, (_, _) => 0 }
     match v { (red, y) => y, t => f(t) }    becomes   match v { (red, y) => y, (_, _) => let t = v in f(t) }
*)
let expand_whole_tuple_cases
    (matched_identifier : Ast.Identifier.t                  )
    (matched_type       : Ast.Type.t                        )
    (element_types      : Ast.Type.t list                   )
    (cases              : (Pattern.t * Ast.Statement.t) list) : (Pattern.t * Ast.Statement.t) list TC.t
  =
  let wildcards : Pattern.t list TC.t =
    TC.map element_types ~f:(fun (_ : Ast.Type.t) ->
        let* binder = Binder.generate_wildcard
        in
        TC.return @@ Pattern.Binder binder)
  in
  let expand ((pattern, statement) : Pattern.t * Ast.Statement.t) : (Pattern.t * Ast.Statement.t) TC.t =
    match pattern with
    | Binder { identifier = _; wildcard = true } -> begin
        let* subpatterns = wildcards
        in
        TC.return (Pattern.Tuple subpatterns, statement)
      end
    | Binder { identifier; wildcard = false } -> begin
        let* subpatterns = wildcards
        in
        let statement =
          Ast.Statement.Let {
            binder                 = identifier;
            binding_statement_type = matched_type;
            binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (matched_identifier, matched_type));
            body_statement         = statement;
          }
        in
        TC.return (Pattern.Tuple subpatterns, statement)
      end
    | Tuple _            -> TC.return (pattern, statement)
    | ListCons (_, _)    -> TC.return (pattern, statement)
    | ListNil            -> TC.return (pattern, statement)
    | EnumCase _         -> TC.return (pattern, statement)
    | VariantCase (_, _) -> TC.return (pattern, statement)
    | SumCase (_, _)     -> TC.return (pattern, statement)
    | BoolCase _         -> TC.return (pattern, statement)
    | Unit               -> TC.return (pattern, statement)
  in
  TC.map cases ~f:expand


(*
   Translates a match on matched_identifier, whose cases have been translated to our own patterns.

   A match whose first case is a variable or a wildcard, whatever the type, is that case: it always applies,
   and the cases after it are never reached.

     match v { s => Wrap(s), ... }   becomes   let s = v in Wrap(s)
     match v { _ => false, ... }     becomes   false
*)
let rec translate_cases
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (matched_type       : Ast.Type.t                        )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  match cases with
  | (Binder { identifier; wildcard = false }, statement) :: _ -> begin
      TC.return @@ Ast.Statement.Let {
        binder                 = identifier;
        binding_statement_type = matched_type;
        binding_statement      = Ast.Statement.Expression (Ast.Expression.Variable (matched_identifier, matched_type));
        body_statement         = statement;
      }
    end
  | (Binder { identifier = _; wildcard = true }, statement) :: _ -> TC.return statement
  | (ListCons (_, _)   , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (ListNil           , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (Tuple _           , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (EnumCase _        , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (VariantCase (_, _), _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (SumCase (_, _)    , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (BoolCase _        , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | (Unit              , _) :: _ -> translate_cases_by_type location matched_identifier matched_type cases output_type
  | []                           -> translate_cases_by_type location matched_identifier matched_type cases output_type

(* A match whose first case can fail, translated according to the type of the matched value *)
and translate_cases_by_type
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (matched_type       : Ast.Type.t                        )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  (* a match on a value of an abbreviated type is a match on the type it abbreviates (type ext_data_addr_error = (CapEx, capreg_idx)) *)
  match Ast.Type.strip_family @@ Ast.Type.strip_aliases matched_type with
  | List element_type            -> translate_list_match location matched_identifier element_type cases
  | Unit                         -> translate_unit_match location matched_identifier cases output_type
  | Enum enum_identifier         -> translate_enum_match location matched_identifier enum_identifier cases output_type
  | Variant variant_identifier   -> translate_variant_match ~translate_field_match:translate_cases location matched_identifier variant_identifier cases output_type
  | Tuple element_types          -> begin
      let* cases = expand_whole_tuple_cases matched_identifier matched_type element_types cases
      in
      translate_tuple_match_splitting_unions location matched_identifier element_types cases output_type
    end
  | Sum (left_type, right_type)  -> translate_sum_match location matched_identifier left_type right_type cases output_type
  | Int _                        -> TC.not_yet_implemented [%here] location
  | Bool                         -> translate_bool_match location matched_identifier cases output_type
  | String                       -> TC.not_yet_implemented [%here] location
  | Bit                          -> TC.not_yet_implemented [%here] location
  | Bitvector _                  -> TC.not_yet_implemented [%here] location
  | Record _                     -> TC.not_yet_implemented [%here] location
  | Application (_, _)           -> TC.not_yet_implemented [%here] location
  | Alias (_, _)                 -> TC.fail [%here] "aliases are stripped above"
  | Range (_, _)                 -> TC.not_yet_implemented [%here] location
  | Function _                   -> TC.not_yet_implemented [%here] location
  | TypeVariable _               -> TC.not_yet_implemented [%here] location
  | Nat                          -> TC.not_yet_implemented [%here] location
  | Vector _                     -> TC.not_yet_implemented [%here] location
  | Implicit _                   -> TC.not_yet_implemented [%here] location


(*
   A tuple match with a pattern nested inside a constructor of a union in one of its columns, e.g.,

     match (t, r) {
       (Execute(_), None()) => b1,
       (Read(Data), None()) => b2,       // Data nested inside Read
       (_, None())          => b3,
       (_, Some((v, m)))    => b4
     }

   The pattern tree of a tuple match only supports binders for the fields of a constructor. The union's column is
   matched first, one case per constructor, and in each the constructor's fields together with the other columns
   are matched as a tuple, with the rows for that constructor and the catch-all rows, in their order:

     match t {
       Read(f) => match (f, r) { (Data, None()) => b2, (_, None()) => b3, (_, Some((v, m))) => b4 },
       ...
     }

   Bodies of catch-all rows are copied into each constructor's case. Tuple matches without such a column are left alone.
*)
and translate_tuple_match_splitting_unions
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (element_types      : Ast.Type.t list                   )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let rows : (Pattern.t list * Ast.Statement.t) list option =
    List.fold_right cases ~init:(Some []) ~f:(fun (pattern, body) rows ->
        match pattern, rows with
        | Tuple subpatterns, Some rows when List.length subpatterns = List.length element_types -> Some ((subpatterns, body) :: rows)
        | _                                                                                   -> None
      )
  in
  (* the field pattern of a constructor or sum side, if the pattern is one *)
  let constructor_field_pattern (pattern : Pattern.t) : Pattern.t option =
    match pattern with
    | VariantCase (_, field_pattern) -> Some field_pattern
    | SumCase (_, field_pattern)     -> Some field_pattern
    | Binder _ | Unit | ListCons (_, _) | ListNil | Tuple _ | EnumCase _ | BoolCase _ -> None
  in
  let has_nested_constructor_pattern (column : int) : bool =
    match rows with
    | None      -> false
    | Some rows -> begin
        List.exists rows ~f:(fun (subpatterns, _) ->
            let pattern = List.nth_exn subpatterns column
            in
            match constructor_field_pattern pattern with
            | Some (Tuple subpatterns) -> begin
                (* the fields of a constructor, but the one value of a sum's side *)
                match pattern with
                | SumCase (_, _) -> true
                | VariantCase (_, _) | Binder _ | Unit | ListCons (_, _) | ListNil | Tuple _ | EnumCase _ | BoolCase _ -> List.exists subpatterns ~f:is_nested_pattern
              end
            | Some (Binder _ | Unit)   -> false
            | Some (ListCons (_, _) | ListNil | EnumCase _ | VariantCase (_, _) | SumCase (_, _) | BoolCase _) -> true
            | None                     -> false
          )
      end
  in
  (*
     A column to split: its constructors (how a pattern for each is recognised and built, and its field types),
     and the match on the column once each constructor's case is built.
  *)
  let split_column : (int * Ast.Type.t * ((Pattern.t -> Pattern.t option) * (Pattern.t -> Pattern.t) * Ast.Type.t list) list TC.t * (Ast.Identifier.t -> (Pattern.t * Ast.Statement.t) list -> Ast.Statement.t TC.t)) option =
    List.find_mapi element_types ~f:(fun column element_type ->
        if not (has_nested_constructor_pattern column) then None
        else
        match Ast.Type.strip_family @@ Ast.Type.strip_aliases element_type with
        | Variant variant_identifier -> begin
            let constructors =
              let* variant_definition =
                TC.lookup_definition Ast.Definition.Select.(type_definition @@ of_variant_named variant_identifier)
              in
              (* the field types of a width family at the width of the column *)
              let instantiate (typ : Ast.Type.t) : Ast.Type.t =
                let Ast.TypeQuantifier.TypeQuantifier parameters = variant_definition.type_quantifier
                in
                match parameters, Ast.Type.strip_aliases element_type with
                | [ (index, _) ], Application (_, [ NumericExpression width ]) -> begin
                    Ast.Type.substitute_numeric_expression_identifier
                      (fun identifier -> if Ast.Identifier.equal identifier index then Some width else None)
                      typ
                  end
                | _ -> typ
              in
              TC.return @@ List.map variant_definition.constructors ~f:(fun (constructor_identifier, field_types) ->
                  let recognise (pattern : Pattern.t) : Pattern.t option =
                    match pattern with
                    | VariantCase (case_constructor, field_pattern) when Ast.Identifier.equal case_constructor constructor_identifier -> Some field_pattern
                    | VariantCase (_, _) | SumCase (_, _) | Binder _ | Unit | ListCons (_, _) | ListNil | Tuple _ | EnumCase _ | BoolCase _ -> None
                  and build (field_pattern : Pattern.t) : Pattern.t = VariantCase (constructor_identifier, field_pattern)
                  in
                  (recognise, build, List.map ~f:instantiate field_types))
            in
            Some (column, element_type, constructors, fun column_identifier cases -> translate_variant_match ~translate_field_match:translate_cases location column_identifier variant_identifier cases output_type)
          end
        | Sum (left_type, right_type) -> begin
            let side (side : Ast.SumSide.t) (typ : Ast.Type.t) =
              let recognise (pattern : Pattern.t) : Pattern.t option =
                match pattern with
                | SumCase (case_side, field_pattern) when Ast.SumSide.equal case_side side -> Some field_pattern
                | VariantCase (_, _) | SumCase (_, _) | Binder _ | Unit | ListCons (_, _) | ListNil | Tuple _ | EnumCase _ | BoolCase _ -> None
              and build (field_pattern : Pattern.t) : Pattern.t = SumCase (side, field_pattern)
              in
              (* a side holding a tuple has its components as fields, as a constructor with several fields *)
              let field_types =
                match Ast.Type.strip_aliases typ with
                | Tuple types -> types
                | _           -> [ typ ]
              in
              (recognise, build, field_types)
            in
            Some (column, element_type, TC.return [ side Left left_type; side Right right_type ], fun column_identifier cases -> translate_sum_match location column_identifier left_type right_type cases output_type)
          end
        | _ -> None
      )
  in
  match split_column, rows with
  | None, _ | _, None -> translate_tuple_match location matched_identifier element_types cases output_type
  | Some (column, element_type, constructors, match_column), Some rows -> begin
      let* constructors = constructors
      in
      create_tuple_match matched_identifier element_types begin fun column_identifiers ->
        let column_identifier = List.nth_exn column_identifiers column
        and other_columns = List.filteri (List.zip_exn column_identifiers element_types) ~f:(fun index _ -> index <> column)
        in
        let case_for_constructor ((recognise, build, field_types) : (Pattern.t -> Pattern.t option) * (Pattern.t -> Pattern.t) * Ast.Type.t list) : (Pattern.t * Ast.Statement.t) TC.t =
          let field_count = List.length field_types
          in
          let* field_identifiers = TC.repeat field_count ~f:(TC.generate_unique_identifier ())
          in
          let wildcards () : Pattern.t list TC.t =
            TC.repeat field_count ~f:(let* binder = Binder.generate_wildcard in TC.return @@ Pattern.Binder binder)
          in
          let tuple_of (variables : (Ast.Identifier.t * Ast.Type.t) list) : Ast.Expression.t option =
            match List.map variables ~f:(fun (identifier, typ) -> Ast.Expression.Variable (identifier, typ)) with
            | []       -> None
            | [ x ]    -> Some x
            | [ x; y ] -> Some (Ast.Expression.BinaryOperation (Pair, x, y))
            | elements -> Some (Ast.Expression.Tuple elements)
          and type_of (types : Ast.Type.t list) : Ast.Type.t =
            match types with
            | [ typ ] -> typ
            | _       -> Ast.Type.Tuple types
          in
          let fields = List.zip_exn field_identifiers field_types
          in
          (* the rows for this constructor: its fields' patterns and the other columns' *)
          let* specialised_rows : (Pattern.t list * Ast.Statement.t) list =
            TC.filter_map rows ~f:(fun (subpatterns, body) ->
                let others = List.filteri subpatterns ~f:(fun index _ -> index <> column)
                in
                let pattern = List.nth_exn subpatterns column
                in
                match recognise pattern, pattern with
                | Some field_pattern, _ -> begin
                    match field_count, field_pattern with
                    | 0, _                 -> TC.return @@ Some (others, body)
                    | 1, _                 -> TC.return @@ Some (field_pattern :: others, body)
                    | _, Tuple subpatterns -> TC.return @@ Some (subpatterns @ others, body)
                    | _, Binder binder     -> begin
                        let* field_wildcards = wildcards ()
                        in
                        let body : Ast.Statement.t =
                          match binder.wildcard, tuple_of fields with
                          | false, Some tuple -> Let { binder = binder.identifier; binding_statement_type = type_of field_types; binding_statement = Expression tuple; body_statement = body }
                          | _                 -> body
                        in
                        TC.return @@ Some (field_wildcards @ others, body)
                      end
                    | _, _ -> TC.fail [%here] "pattern is incompatible with the fields of the constructor"
                  end
                | None, (VariantCase (_, _) | SumCase (_, _)) -> TC.return None
                | None, Binder binder -> begin
                    let* field_wildcards = wildcards ()
                    in
                    let body : Ast.Statement.t =
                      if binder.wildcard
                      then body
                      else Let { binder = binder.identifier; binding_statement_type = element_type; binding_statement = Expression (Variable (column_identifier, element_type)); body_statement = body }
                    in
                    TC.return @@ Some (field_wildcards @ others, body)
                  end
                | None, (Unit | ListCons (_, _) | ListNil | Tuple _ | EnumCase _ | BoolCase _) -> TC.fail [%here] "pattern is incompatible with type of value being matched"
              )
          in
          (* a row that an earlier row subsumes is unreachable (Sail takes the first match), and would clash in the pattern tree *)
          let specialised_rows =
            List.filteri specialised_rows ~f:(fun index (subpatterns, _) ->
                not (List.existsi specialised_rows ~f:(fun index' (subpatterns', _) -> index' < index && subsumes (Tuple subpatterns') (Tuple subpatterns)))
              )
          in
          let inner_variables = fields @ other_columns
          in
          let* inner_match : Ast.Statement.t =
            match specialised_rows, inner_variables with
            | [], _ -> TC.return @@ Ast.Statement.Fail (output_type, "unreachable: no case for this constructor")
            | _, [ (identifier, typ) ] -> begin
                translate_cases location identifier typ (List.map specialised_rows ~f:(fun (subpatterns, body) -> (List.hd_exn subpatterns, body))) output_type
              end
            | _, _ -> begin
                let* tuple_identifier = TC.generate_unique_identifier ()
                in
                let tuple_type = Ast.Type.Tuple (List.map ~f:snd inner_variables)
                in
                let* inner = translate_cases location tuple_identifier tuple_type (List.map specialised_rows ~f:(fun (subpatterns, body) -> (Pattern.Tuple subpatterns, body))) output_type
                in
                match tuple_of inner_variables with
                | Some tuple -> TC.return @@ Ast.Statement.Let { binder = tuple_identifier; binding_statement_type = tuple_type; binding_statement = Expression tuple; body_statement = inner }
                | None       -> TC.fail [%here] "empty tuple"
              end
          in
          let field_pattern : Pattern.t =
            match List.map field_identifiers ~f:(fun identifier -> Pattern.Binder { identifier; wildcard = false }) with
            | []         -> Pattern.Unit
            | [ binder ] -> binder
            | binders    -> Tuple binders
          in
          TC.return (build field_pattern, inner_match)
        in
        let* outer_cases = TC.map ~f:case_for_constructor constructors
        in
        match_column column_identifier outer_cases
      end
    end


and translate_sum_match
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (left_type          : Ast.Type.t                        )
    (right_type         : Ast.Type.t                        )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : Ast.Statement.t TC.t
  =
  let* cases =
    merge_nested_sum_patterns location matched_identifier left_type right_type cases output_type
  in
  let* empty_pattern_tree =
    build_empty_pattern_tree
      location
      [ Ast.Type.Sum (left_type, right_type) ]
  in
  let* pattern_tree =
    TC.fold_left
      cases
      ~f:(fun tree (pattern, statement) -> adorn_pattern_tree location tree [ pattern ] statement)
      ~init:empty_pattern_tree
  in
  build_leveled_match_statements [ matched_identifier ] pattern_tree output_type


(*
   Patterns nested inside a constructor of a union translated to a sum, e.g., with option as a sum,

     match v {
       Some(A32)    => b1,
       Some(a, n)   => b2,      // a tuple
       Some(x)      => b3,
       w            => b4
     }

   As with merge_nested_constructor_patterns, the pattern tree of a sum match only supports a binder for the value of a side.
   All cases for such a side are merged into one case that binds the value to a fresh variable
   and matches it, using the cases for that side and the catch-all cases, in their order:

     match v {
       Some(y) => match y { ... A32 => b1, ..., x => b3, _ => let w = v in b4 },
       w       => b4
     }

   The match on the value is translated by its type, so it can contain further nested patterns.
   A binder for a tuple value becomes a tuple of wildcards and a let, as a tuple match needs tuple patterns.
   Sides whose cases only bind their value are left alone.
*)
and merge_nested_sum_patterns
    (location           : S.l                               )
    (matched_identifier : Ast.Identifier.t                  )
    (left_type          : Ast.Type.t                        )
    (right_type         : Ast.Type.t                        )
    (cases              : (Pattern.t * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                        ) : (Pattern.t * Ast.Statement.t) list TC.t
  =
  let sum_type : Ast.Type.t =
    Ast.Type.Sum (left_type, right_type)
  in
  let is_case_for_side
      (side         : Ast.SumSide.t              )
      ((pattern, _) : Pattern.t * Ast.Statement.t) : bool
    =
    match pattern with
    | SumCase (case_side, _) -> Ast.SumSide.equal case_side side
    | Binder _               -> false
    | Unit                   -> false
    | ListCons (_, _)        -> false
    | ListNil                -> false
    | Tuple _                -> false
    | EnumCase _             -> false
    | VariantCase (_, _)     -> false
    | BoolCase _             -> false
  in
  let has_nested_case (side : Ast.SumSide.t) : bool =
    List.exists cases ~f:(fun ((pattern, _) as case : Pattern.t * Ast.Statement.t) ->
        match pattern with
        | SumCase (_, value_pattern) -> is_case_for_side side case && is_nested_pattern value_pattern
        | Binder _                   -> false
        | Unit                       -> false
        | ListCons (_, _)            -> false
        | ListNil                    -> false
        | Tuple _                    -> false
        | EnumCase _                 -> false
        | VariantCase (_, _)         -> false
        | BoolCase _                 -> false
      )
  in
  let merge_side
      (cases : (Pattern.t * Ast.Statement.t) list)
      (side  : Ast.SumSide.t                      ) : (Pattern.t * Ast.Statement.t) list TC.t
    =
    let value_type : Ast.Type.t =
      match side with
      | Left  -> left_type
      | Right -> right_type
    in
    let* value_identifier : Ast.Identifier.t =
      TC.generate_unique_identifier ()
    in
    (* A pattern that matches every value of the side, in the form the match on its type expects *)
    let catch_all_pattern : Pattern.t TC.t =
      let wildcard : Pattern.t TC.t =
        let* binder = Binder.generate_wildcard in TC.return @@ Pattern.Binder binder
      in
      match value_type with
      | Tuple element_types -> let* wildcards = TC.repeat (List.length element_types) ~f:wildcard in TC.return @@ Pattern.Tuple wildcards
      | List _              -> wildcard
      | Unit                -> wildcard
      | Enum _              -> wildcard
      | Variant _           -> wildcard
      | Sum (_, _)          -> wildcard
      | Int _               -> wildcard
      | Bool                -> wildcard
      | String              -> wildcard
      | Bit                 -> wildcard
      | Bitvector _         -> wildcard
      | Record _            -> wildcard
      | Application (_, _)  -> wildcard
      | Alias (_, _)        -> wildcard
      | Range (_, _)        -> wildcard
      | Function _          -> wildcard
      | TypeVariable _      -> wildcard
      | Nat                 -> wildcard
      | Vector _            -> wildcard
      | Implicit _          -> wildcard
    in
    (* A case that binds the whole value of the given type: a catch-all case with a let for the binder *)
    let catch_all_case
        (binder : Binder.t        )
        (typ    : Ast.Type.t      )
        (value  : Ast.Identifier.t)
        (body   : Ast.Statement.t ) : (Pattern.t * Ast.Statement.t) TC.t
      =
      let* pattern = catch_all_pattern
      in
      let body : Ast.Statement.t =
        if
          binder.wildcard
        then
          body
        else
          Let {
            binder                 = binder.identifier;
            binding_statement_type = typ;
            binding_statement      = Expression (Variable (value, typ));
            body_statement         = body;
          }
      in
      TC.return (pattern, body)
    in
    (* The cases of the match on the value *)
    let* inner_cases : (Pattern.t * Ast.Statement.t) list =
      let inner_case ((pattern, body) as case : Pattern.t * Ast.Statement.t) : (Pattern.t * Ast.Statement.t) option TC.t =
        let incompatible (ocaml_location : Lexing.position) =
          TC.fail ocaml_location "pattern is incompatible with type of value being matched"
        in
        match pattern with
        | SumCase (_, value_pattern) -> begin
            if
              not (is_case_for_side side case)
            then
              TC.return None
            else begin
              match value_pattern with
              | Binder binder -> let* case = catch_all_case binder value_type value_identifier body in TC.return @@ Some case
              | Unit               -> TC.return @@ Some (value_pattern, body)
              | ListCons (_, _)    -> TC.return @@ Some (value_pattern, body)
              | ListNil            -> TC.return @@ Some (value_pattern, body)
              | Tuple _            -> TC.return @@ Some (value_pattern, body)
              | EnumCase _         -> TC.return @@ Some (value_pattern, body)
              | VariantCase (_, _) -> TC.return @@ Some (value_pattern, body)
              | SumCase (_, _)     -> TC.return @@ Some (value_pattern, body)
              | BoolCase _         -> TC.return @@ Some (value_pattern, body)
            end
          end
        | Binder binder      -> let* case = catch_all_case binder sum_type matched_identifier body in TC.return @@ Some case
        | Unit               -> incompatible [%here]
        | ListCons (_, _)    -> incompatible [%here]
        | ListNil            -> incompatible [%here]
        | Tuple _            -> incompatible [%here]
        | EnumCase _         -> incompatible [%here]
        | VariantCase (_, _) -> incompatible [%here]
        | BoolCase _         -> incompatible [%here]
      in
      TC.filter_map cases ~f:inner_case
    in
    let* inner_match : Ast.Statement.t =
      translate_cases location value_identifier value_type inner_cases output_type
    in
    let merged_case : Pattern.t * Ast.Statement.t =
      (SumCase (side, Binder { identifier = value_identifier; wildcard = false }), inner_match)
    in
    TC.return @@ replace_merged_cases cases ~is_merged:(is_case_for_side side) ~merged_case
  in
  TC.fold_left
    (List.filter [ Ast.SumSide.Left; Ast.SumSide.Right ] ~f:has_nested_case)
    ~init:cases
    ~f:merge_side


let translate
    (location           : S.l                                                 )
    (matched_identifier : Ast.Identifier.t                                    )
    (matched_type       : Ast.Type.t                                          )
    (cases              : (S.typ S.apat * S.typ S.aexp * Ast.Statement.t) list)
    (output_type        : Ast.Type.t                                          ) : Ast.Statement.t TC.t
  =
  let* translated_cases =
    let f (pattern, condition, clause) =
      translate_case location matched_type pattern condition clause
    in
    TC.map ~f cases
  in
  translate_cases location matched_identifier matched_type translated_cases output_type

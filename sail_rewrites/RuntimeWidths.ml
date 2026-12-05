(*
   A Sail-to-Sail rewrite that removes bitvectors whose width is known only at run time,
   where the result's width is known, with identities on shifts and masks.
*)
open ExtBase

module S = struct
  include Libsail.Ast
  include Libsail.Ast_util
end

open SailExpressions


(*
   Truncation of a bitvector padded with zeros of run-time length.

     truncate(X @ zeros(n), w)

   has an intermediate bitvector of width |X| + n, which is only known at run time when n is,
   and muSail bitvector types need widths known in Rocq. Decoding a floating-point-like encoding does this:

     truncate(mantissa @ zeros(E), 32)     with E = unsigned(exponent)

   The low w bits of X * 2^n are those of resize(X, w) * 2^n, so this is rewritten to

     sail_shiftleft(resize(X, w), n)

   where resize is truncate if w <= |X| and sail_zero_extend otherwise.
   It requires |X| and w to be known; the concatenation may be nested either way.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_truncated_zero_padding (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  (* The operands of a (nested) concatenation, most significant first *)
  let rec concatenated (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp list =
    match sail_application_of expression with
    | Some ("bitvector_concat", [ left; right ]) -> concatenated left @ concatenated right
    | Some _                                     -> [ expression ]
    | None                                       -> [ expression ]
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? concatenation, target_width_expression =
        match sail_application_of original with
        | Some ("truncate", [ concatenation; target_width_expression ]) -> Some (concatenation, target_width_expression)
        | Some _ -> None
        | None   -> None
      in
      let=? prefix, padding_length =
        match List.rev (concatenated concatenation) with
        | last :: (_ :: _ as reversed_prefix) -> begin
            match sail_application_of last with
            | Some (("sail_zeros" | "zeros_implicit"), [ padding_length ]) -> begin
                match sail_integer_value padding_length with
                | None   -> Some (List.rev reversed_prefix, padding_length)  (* only when the length is not known *)
                | Some _ -> None
              end
            | Some _ -> None
            | None   -> None
          end
        | [ _ ] -> None
        | []    -> None
      in
      let=? prefix_width =
        Option.map ~f:(List.fold ~init:Z.zero ~f:Z.add) @@ Option.all @@ List.map ~f:sail_bitvector_width prefix
      in
      let=? target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      in
      let=? untyped_prefix =
        let rec concatenate (elements : Libsail.Ast_util.uannot S.exp list) : Libsail.Ast_util.uannot S.exp option =
          match elements with
          | []                  -> None
          | [ element ]         -> Some element
          | element :: rest     -> Option.map (concatenate rest) ~f:(fun rest -> call "bitvector_concat" [ element; rest ])
        in
        concatenate (List.map ~f:untyped prefix)
      in
      let resized =
        let resize = if Z.leq target_width prefix_width then "truncate" else "sail_zero_extend"
        in
        call resize [ untyped_prefix; untyped target_width_expression ]
      in
      let replacement = call "sail_shiftleft" [ resized; untyped padding_length ]
      in
      try Some (TypeCheck.check_exp (TypeCheck.env_of_annot annotation) replacement (TypeCheck.typ_of_annot annotation))
      with _ -> None
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   A mask of the n low bits of a bitvector, with n known only at run time.

     zero_extend(m, ones(n))          (a model's own zero_extend may take the width first)
     sail_zero_extend(ones(n), m)

   has the intermediate bitvector ones(n), whose width n is only known at run time,
   and muSail bitvector types need widths known in Rocq. A mask computed from a run-time length does this:

     mask : bits(32) = zero_extend(ones(e))     with e : range(0, 24)

   For 0 <= n <= m, the n low bits are set and the others clear in not(ones(m) << n), so this is rewritten to

     not_vec(sail_shiftleft(sail_ones(m), n))

   (n <= m is a constraint of the zero extension; for sail_ones(m), see untyped_sail_ones_calls). It requires m to be known.
   ones(n) is ones or sail_ones; zero_extend is a model's zero_extend (width first) or sail_zero_extend.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_zero_extended_ones (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? ones, target_width_expression =
        match sail_application_of original with
        | Some ("zero_extend", [ target_width_expression; ones ])      -> Some (ones, target_width_expression)
        | Some ("sail_zero_extend", [ ones; target_width_expression ]) -> Some (ones, target_width_expression)
        | Some _                                                      -> None
        | None                                                        -> None
      in
      (* after atoms_to_singletons, sail_ones takes its length as make_the_value(n) : itself('n); the length is then n *)
      let rec integer_of_itself (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
        let S.E_aux (unwrapped_expression, _) = expression
        in
        match unwrapped_expression with
        | E_typ (_, inner_expression)   -> integer_of_itself inner_expression
        | E_app (identifier, arguments) -> begin
            match Libsail.Ast_util.string_of_id identifier, arguments with
            | "make_the_value", [ integer ] -> integer
            | _, _                          -> expression
          end
        | E_lit _                       -> expression
        | E_vector _                    -> expression
        | E_block _                     -> expression
        | E_id _                        -> expression
        | E_tuple _                     -> expression
        | E_if (_, _, _)                -> expression
        | E_loop (_, _, _, _)           -> expression
        | E_for (_, _, _, _, _, _)      -> expression
        | E_vector_append (_, _)        -> expression
        | E_list _                      -> expression
        | E_cons (_, _)                 -> expression
        | E_struct (_, _)               -> expression
        | E_struct_update (_, _)        -> expression
        | E_field (_, _)                -> expression
        | E_match (_, _)                -> expression
        | E_let (_, _, _)               -> expression
        | E_assign (_, _)               -> expression
        | E_sizeof _                    -> expression
        | E_return _                    -> expression
        | E_exit _                      -> expression
        | E_config _                    -> expression
        | E_ref _                       -> expression
        | E_throw _                     -> expression
        | E_try (_, _)                  -> expression
        | E_assert (_, _)               -> expression
        | E_var (_, _, _)               -> expression
        | E_undef                       -> expression
        | E_internal_plet (_, _, _)     -> expression
        | E_internal_return _           -> expression
        | E_internal_value _            -> expression
        | E_internal_assume (_, _)      -> expression
        | E_constraint _                -> expression
      in
      let=? mask_length =
        match sail_application_of ones with
        | Some (("ones" | "sail_ones"), [ mask_length ]) -> begin
            let mask_length = integer_of_itself mask_length
            in
            match sail_integer_value mask_length with
            | None   -> Some mask_length  (* only when the length is not known *)
            | Some _ -> None
          end
        | Some _ -> None
        | None   -> None
      in
      let=? _target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      in
      let replacement (ones : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp =
        call "not_vec" [
          call "sail_shiftleft" [
            ones;
            untyped mask_length
          ]
        ]
      in
      first_well_typed annotation (List.map (untyped_sail_ones_calls (untyped target_width_expression)) ~f:replacement)
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(*
   The low bits of a bitvector, zero-extended, with the number of bits known only at run time.

     zero_extend(m, v[hi .. 0])          (a model's own zero_extend may take the width first)
     sail_zero_extend(v[hi .. 0], m)

   has the intermediate bitvector v[hi .. 0], whose width hi + 1 is only known at run time,
   and muSail bitvector types need widths known in Rocq. Writing a register field of run-time length does this:

     field = zero_extend(16, value[length - 1 .. 0])     with value : bits(32)

   The hi + 1 low bits of v are kept and the others cleared by v & not(ones(w) << (hi + 1)), w = |v|, so this is rewritten to

     resize(and_vec(v, not_vec(sail_shiftleft(sail_ones(w), hi + 1))), m)

   where resize is truncate if m <= w and sail_zero_extend otherwise (hi + 1 <= m is a constraint
   of the zero extension, so truncating keeps every kept bit). It requires w and m to be known.
   v[hi .. 0] is subrange_bits(v, hi, 0); zero_extend is a model's zero_extend (width first) or sail_zero_extend.
   The rewritten expression is type checked again in the environment of the original; if that fails,
   the original is kept.
*)
let rewrite_zero_extended_low_slice (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  let module TypeCheck = Libsail.Type_check
  in
  let rewrite
      (unwrapped_expression : Sail.type_annotation S.exp_aux)
      (annotation           : S.l * Sail.type_annotation   ) : Sail.type_annotation S.exp
    =
    let original = S.E_aux (unwrapped_expression, annotation)
    in
    let rewritten : Sail.type_annotation S.exp option =
      let open Monads.OptionNotation
      in
      let=? slice, target_width_expression =
        match sail_application_of original with
        | Some ("zero_extend", [ target_width_expression; slice ])      -> Some (slice, target_width_expression)
        | Some ("sail_zero_extend", [ slice; target_width_expression ]) -> Some (slice, target_width_expression)
        | Some _                                                       -> None
        | None                                                         -> None
      in
      let=? bitvector, high_index =
        match sail_application_of slice with
        | Some ("subrange_bits", [ bitvector; high_index; low_index ]) -> begin
            match sail_integer_value high_index, sail_integer_value low_index with
            | None  , Some low when Z.equal low Z.zero -> Some (bitvector, high_index)  (* only when the high index is not known *)
            | None  , Some _                           -> None
            | None  , None                             -> None
            | Some _, _                                -> None
          end
        | Some _ -> None
        | None   -> None
      in
      let=? bitvector_width = sail_bitvector_width bitvector
      in
      let=? target_width = sail_integer_value target_width_expression
      in
      let untyped (expression : Sail.type_annotation S.exp) : Libsail.Ast_util.uannot S.exp =
        TypeCheck.strip_exp expression
      and call = untyped_sail_call
      and integer (value : Z.t) : Libsail.Ast_util.uannot S.exp =
        Libsail.Ast_util.mk_lit_exp (S.L_num value)
      in
      let replacement (ones : Libsail.Ast_util.uannot S.exp) : Libsail.Ast_util.uannot S.exp =
        let masked =
          call "and_vec" [
            untyped bitvector;
            call "not_vec" [
              call "sail_shiftleft" [
                ones;
                call "add_atom" [ untyped high_index; integer Z.one ]
              ]
            ]
          ]
        and resize = if Z.leq target_width bitvector_width then "truncate" else "sail_zero_extend"
        in
        call resize [ masked; untyped target_width_expression ]
      in
      first_well_typed annotation (List.map (untyped_sail_ones_calls (integer bitvector_width)) ~f:replacement)
    in
    Option.value rewritten ~default:original
  in
  Libsail.Rewriter.fold_exp { Libsail.Rewriter.id_exp_alg with e_aux = (fun (unwrapped_expression, annotation) -> rewrite unwrapped_expression annotation) } expression


(* The three rewrites, in this order *)
let rewrite_expression (expression : Sail.type_annotation S.exp) : Sail.type_annotation S.exp =
  rewrite_zero_extended_low_slice @@ rewrite_zero_extended_ones @@ rewrite_truncated_zero_padding @@ expression


let rewrite
    (context     : Libsail.Initial_check.ctx         )
    (effect_info : Libsail.Effects.side_effect_info  )
    (env         : Libsail.Type_check.Env.t          )
    (ast         : Libsail.Type_check.typed_ast      ) : Libsail.Initial_check.ctx * Libsail.Type_check.typed_ast * Libsail.Effects.side_effect_info * Libsail.Type_check.Env.t
  =
  FunctionClauses.rewrite_bodies rewrite_expression context effect_info env ast

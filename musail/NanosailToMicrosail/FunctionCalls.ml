open ExtBase
open Monads.Notations.Star(GenerationContext)

module GC = struct
  include GenerationContext
  include Monads.Util.Make(GenerationContext)
end


(* The callee of a call to a function of the program, as the translation decides it (see MuSailIR.Stm.callee) *)
type callee = MuSailIR.Stm.callee = {
  name                 : Ast.Identifier.t;
  named_size_arguments : MuSailIR.Stm.named_size_argument list;
}


(*
   The callee as a Rocq term: its name, or the application of its name to the named size arguments.
   A size is decided by the translation (see MuSailIR.Ty.size), so it can be a hole.
*)
let pp_callee (callee : callee) : PP.t GC.t =
  let pp_name = Identifier.pp callee.name
  in
  let pp_named_size_argument (named_size_argument : MuSailIR.Stm.named_size_argument) : PP.t GC.t =
    let* pp_size = Numeric.Expression.pp_size named_size_argument.size
    in
    let pp_size =
      match named_size_argument.divided_by with
      | None         -> pp_size
      | Some divisor -> PP.horizontal [ PP.string "("; pp_size; PP.string " / "; PP.string (Z.to_string divisor); PP.string ")" ]
    in
    GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space [ Identifier.pp named_size_argument.parameter; PP.string ":="; pp_size ]
  in
  match callee.named_size_arguments with
  | []     -> GC.return pp_name
  | _ :: _ -> begin
      let* pp_named_size_arguments = GC.map callee.named_size_arguments ~f:pp_named_size_argument
      in
      GC.return @@ PP.(surround parens) @@ PP.separate_horizontally ~separator:PP.space (pp_name :: pp_named_size_arguments)
    end


(*
   Generates function call using the syntax specified in the configuration (pretty-print-function-calls):

     (call f arg1 arg2)%exp                         if on
     stm_call f (env.snoc (env.snoc ...))           if off

   A callee with named size arguments, such as (f (kid__n := 4)), is always printed with stm_call,
   since Katamaran's call notation only accepts a name. The callee is printed after the arguments.
*)
let pp_function_call_using_configured_syntax
    (callee    : callee   )
    (arguments : PP.t list) : PP.t GC.t
  =
  let* pp_callee = pp_callee callee
  in
  match callee.named_size_arguments with
  | [] when Configuration.(get pretty_print_function_calls) -> GC.return @@ MuSail.Statement.pp_call_using_notation pp_callee arguments
  | []
  | _ :: _                                                  -> GC.return @@ MuSail.Statement.pp_call pp_callee arguments


(*
   Generates foreign call using the syntax specified in the configuration (pretty-print-function-calls):

     (foreign f arg1 arg2)%exp                      if on
     stm_foreign f (env.snoc (env.snoc ...))        if off
*)
let pp_foreign_call_using_configured_syntax
    (function_name : PP.t     )
    (arguments     : PP.t list) : PP.t
  =
  if
    Configuration.(get pretty_print_function_calls)
  then
    MuSail.Statement.pp_foreign_call_using_notation function_name arguments
  else
    MuSail.Statement.pp_foreign_call function_name arguments


(* Prints a list of arguments, each in parentheses *)
let pp_arguments (arguments : MuSailIR.Exp.t list) : PP.t list GC.t =
  GC.map ~f:(fun argument -> GC.lift ~f:PP.(surround parens) @@ Expressions.pp_exp argument) arguments


(* A call: stm_call f args, or (call f args)%exp (see pp_function_call_using_configured_syntax) *)
let pp_call
    (callee    : callee              )
    (arguments : MuSailIR.Exp.t list ) : PP.t GC.t
  =
  let* pp_arguments = pp_arguments arguments
  in
  GC.pp_annotate [%here] @@ pp_function_call_using_configured_syntax callee pp_arguments


(* A foreign call: stm_foreign f args, or (foreign f args)%exp (see pp_foreign_call_using_configured_syntax) *)
let pp_foreign_call
    (foreign_function : Ast.Identifier.t   )
    (arguments        : MuSailIR.Exp.t list) : PP.t GC.t
  =
  let* pp_arguments = pp_arguments arguments
  in
  GC.return @@ PP.annotate [%here] @@ pp_foreign_call_using_configured_syntax (Identifier.pp foreign_function) pp_arguments


(*
   A call to a builtin with the wrong number of arguments, such as not_bool(x, y): an ordinary call,
   with an annotation that says what was expected.
*)
let pp_call_with_wrong_argument_count
    (callee    : callee             )
    (arguments : MuSailIR.Exp.t list)
    (expected  : int                ) : PP.t GC.t
  =
  let* pp_arguments = pp_arguments arguments
  in
  let message =
    PP.string @@ Printf.sprintf
      "%s should receive %d argument(s) but instead received %d; falling back on default translation for function calls"
      (Ast.Identifier.to_string callee.name)
      expected
      (List.length arguments)
  in
  let* annotation_index =
    GC.add_annotation message
  in
  let* pp_call =
    pp_function_call_using_configured_syntax callee pp_arguments
  in
  GC.return begin
    PP.annotate [%here] begin
      PP.(separate_horizontally ~separator:space [
          pp_call;
          Coq.pp_inline_comment (string @@ Int.to_string annotation_index)
        ])
    end
  end

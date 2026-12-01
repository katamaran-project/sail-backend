open Base
open OUnit2

module Exceptions = Nanosail.SailToNanosail.Exceptions
module Ast        = Nanosail.Ast
module Statement  = Nanosail.Ast.Statement
module Expression = Nanosail.Ast.Expression
module Type       = Nanosail.Ast.Type
module Identifier = Nanosail.Ast.Identifier
module FExpr      = Nanosail.FExpr


(*
   Exceptions.resolve_early_returns: the returns that Sail's rewrites leave in a function f, such as

     function first_index_of(x) = {
       foreach (i from 0 to 7) { if x[i] == bitone then return i };
       -1
     }

   are Throws of the channel EarlyReturn f (Early_Return_Loop_first_index_of). The pass makes the loop helper
   return ty.sum τ T and stop at a return, and catches the return around f's body, so f keeps its type.
   It must leave the Throws and Trys of Sail's exceptions (SailException) to the exception pass.

   The functions below are built by hand in the shape the translation gives them:

     f_loop (i : int) (bound : int) : unit :=
       if i <= bound then ((if i == 3 then <return i * 2> else ()); f_loop (i + 1) bound) else ()

     f : int :=
       f_loop 0 7; -1
*)

let id = Identifier.mk

let int_type : Type.t = Int None

let variable (name : string) (typ : Type.t) : Expression.t = Variable (id name, typ)

let enclosing_name = id "f"

let return_channel : Statement.Channel.t = EarlyReturn enclosing_name


let early_return (value : Expression.t) : Statement.t =
  Throw { value; typ = Unit; exception_type = int_type; channel = return_channel }


let sail_throw (value : Expression.t) : Statement.t =
  Throw { value; typ = Unit; exception_type = Variant (id "exception"); channel = SailException }


let if_statement
    (condition  : Expression.t)
    (when_true  : Statement.t )
    (when_false : Statement.t ) : Statement.t
  =
  Let {
    binder                 = id "condition";
    binding_statement_type = Bool;
    binding_statement      = Expression condition;
    body_statement         = Match (MatchBool { condition = id "condition"; when_true; when_false });
  }


let mk_function
    ~(name        : string                          )
    ~(parameters  : (Identifier.t * Type.t) list    )
    ~(return_type : Type.t                          )
    (body         : Statement.t                     ) : Ast.Definition.Function.t
  =
  {
    function_name    = id name;
    function_type    = { parameters; return_type };
    function_body    = body;
    polymorphic      = false;
    monomorphs       = [];
    type_constraints = [];
  }


(* A foreach helper whose body is the given statement, followed by the recursive call *)
let loop_helper
    ~(name : string     )
    (body  : Statement.t) : Ast.Definition.Function.t
  =
  let i = variable "i" int_type
  and bound = variable "bound" int_type
  in
  mk_function ~name ~parameters:[ (id "i", int_type); (id "bound", int_type) ] ~return_type:Unit begin
    if_statement
      (BinaryOperation (StandardComparison LessThanOrEqualTo, i, bound))
      (Seq (body, Call (id name, [ BinaryOperation (Plus, i, Value (Int Z.one)); bound ])))
      (Expression (Value Unit))
  end


let call_loop (name : string) : Statement.t =
  Call (id name, [ Value (Int Z.zero); Value (Int (Z.of_int 7)) ])


(* f calls the loop helper, then returns -1 *)
let enclosing ?(around_loop : Statement.t -> Statement.t = Fn.id) (helper_name : string) : Ast.Definition.Function.t =
  mk_function ~name:"f" ~parameters:[] ~return_type:int_type begin
    Seq (around_loop (call_loop helper_name), Expression (Value (Int Z.minus_one)))
  end


let return_in_loop : Statement.t =
  if_statement
    (BinaryOperation (EqualTo, variable "i" int_type, Value (Int (Z.of_int 3))))
    (early_return (BinaryOperation (Times, variable "i" int_type, Value (Int (Z.of_int 2)))))
    (Expression (Value Unit))


let text (statement : Statement.t) : string =
  FExpr.to_string @@ Statement.to_fexpr statement


let contains (statement : Statement.t) (fragment : string) : bool =
  String.is_substring (text statement) ~substring:fragment


let resolve
    ~(enclosing : Ast.Definition.Function.t     )
    ~(helpers   : Ast.Definition.Function.t list) : Ast.Definition.Function.t * Ast.Definition.Function.t list
  =
  match Exceptions.resolve_early_returns ~enclosing ~helpers with
  | Ok result     -> result
  | Error message -> assert_failure @@ "resolve_early_returns failed: " ^ message


let assert_type (expected : Type.t) (actual : Type.t) : unit =
  assert_equal ~cmp:Type.equal ~printer:(fun typ -> FExpr.to_string @@ Type.to_fexpr typ) expected actual


(* Without an early return, the functions are returned as they are *)
let test_no_early_return =
  "no early return" >:: fun _ -> begin
    let helper = loop_helper ~name:"f_loop" (Expression (Value Unit))
    in
    let f = enclosing "f_loop"
    in
    let f', helpers' = resolve ~enclosing:f ~helpers:[ helper ]
    in
    assert_bool "f unchanged" (Statement.equal f.function_body f'.function_body);
    assert_type int_type f'.function_type.return_type;
    match helpers' with
    | [ helper' ] -> begin
        assert_bool "helper unchanged" (Statement.equal helper.function_body helper'.function_body);
        assert_type Unit helper'.function_type.return_type
      end
    | _ -> assert_failure "one helper expected"
  end


(* The helper returns ty.sum unit int and calls itself only on inl; f keeps its type *)
let test_return_in_loop =
  "return in a loop" >:: fun _ -> begin
    let f', helpers' = resolve ~enclosing:(enclosing "f_loop") ~helpers:[ loop_helper ~name:"f_loop" return_in_loop ]
    in
    assert_type int_type f'.function_type.return_type;
    assert_bool "no Throw or Try left in f" (not (contains f'.function_body "Stm:Throw" || contains f'.function_body "Stm:Try"));
    match helpers' with
    | [ helper' ] -> begin
        assert_type (Sum (Unit, int_type)) helper'.function_type.return_type;
        assert_bool "no Throw left in the helper" (not (contains helper'.function_body "Stm:Throw"));
        (* the return's value is injected right (inr), the recursive call is in a case of a match on the body's result *)
        assert_bool "the helper matches on a sum" (contains helper'.function_body "MatchSum");
        assert_bool "the return is no failure" (not (contains helper'.function_body "Stm:Fail"))
      end
    | _ -> assert_failure "one helper expected"
  end


(* Generated names say which function's return they belong to *)
let test_generated_names =
  "generated names" >:: fun _ -> begin
    let f', helpers' = resolve ~enclosing:(enclosing "f_loop") ~helpers:[ loop_helper ~name:"f_loop" return_in_loop ]
    in
    assert_bool "f's names" (contains f'.function_body "Early_Return_Loop_f_");
    List.iter helpers' ~f:(fun helper -> assert_bool "the helper's names" (contains helper.function_body "Early_Return_Loop_f_"))
  end


(*
   The value of a return is caught whatever constructor it is built with (the channel catches everything);
   for Sail's exceptions, a constructor no try catches would become a failure
*)
let test_constructor_value_is_caught =
  "a constructor value is caught" >:: fun _ -> begin
    let value : Expression.t = Variant { type_identifier = id "option"; constructor_identifier = id "Some"; fields = [ variable "i" int_type ] }
    in
    let helper = loop_helper ~name:"f_loop" (early_return value)
    in
    let _, helpers' = resolve ~enclosing:(enclosing "f_loop") ~helpers:[ helper ]
    in
    match helpers' with
    | [ helper' ] -> begin
        assert_type (Sum (Unit, int_type)) helper'.function_type.return_type;
        assert_bool "no Throw left" (not (contains helper'.function_body "Stm:Throw"));
        assert_bool "no failure" (not (contains helper'.function_body "Stm:Fail"))
      end
    | _ -> assert_failure "one helper expected"
  end


(* An outer loop whose body only calls the inner loop also returns ty.sum: the return passes through it *)
let test_nested_loops =
  "nested loops" >:: fun _ -> begin
    let inner = loop_helper ~name:"f_loop2" return_in_loop
    and outer = loop_helper ~name:"f_loop1" (call_loop "f_loop2")
    in
    let _, helpers' = resolve ~enclosing:(enclosing "f_loop1") ~helpers:[ outer; inner ]
    in
    match helpers' with
    | [ outer'; inner' ] -> begin
        assert_type (Sum (Unit, int_type)) outer'.function_type.return_type;
        assert_type (Sum (Unit, int_type)) inner'.function_type.return_type
      end
    | _ -> assert_failure "two helpers expected"
  end


(* A throw of a Sail exception is left to the exception pass: not turned into a failure, not raised as a return *)
let test_sail_throw_is_left =
  "a Sail throw is left as it is" >:: fun _ -> begin
    let exception_value : Expression.t = Variant { type_identifier = id "exception"; constructor_identifier = id "Error"; fields = [] }
    in
    let helper = loop_helper ~name:"f_loop" (Seq (sail_throw exception_value, return_in_loop))
    in
    let _, helpers' = resolve ~enclosing:(enclosing "f_loop") ~helpers:[ helper ]
    in
    match helpers' with
    | [ helper' ] -> begin
        assert_bool "the Sail throw is still there" (contains helper'.function_body "Stm:Throw");
        assert_bool "it keeps its channel" (contains helper'.function_body "SailException");
        assert_bool "no return channel throw is left" (not (contains helper'.function_body "channel=\"Early_Return_Loop_f\""));
        assert_bool "no failure" (not (contains helper'.function_body "Stm:Fail"))
      end
    | _ -> assert_failure "one helper expected"
  end


(*
   A return inside a Sail try (sail-riscv's main: try { ...; return () } catch { ... }):
   the try stays, for the exception pass, with its body and handler lifted to ty.sum τ T
*)
let test_return_inside_sail_try =
  "a return inside a Sail try" >:: fun _ -> begin
    let around_loop (loop_call : Statement.t) : Statement.t =
      Try {
        body             = loop_call;
        result_type      = Unit;
        exception_binder = id "e";
        exception_type   = Variant (id "exception");
        handler          = Expression (Value Unit);
        caught           = [ id "Error" ];
        channel          = SailException;
      }
    in
    let f', _ = resolve ~enclosing:(enclosing ~around_loop "f_loop") ~helpers:[ loop_helper ~name:"f_loop" return_in_loop ]
    in
    assert_type int_type f'.function_type.return_type;
    assert_bool "the Sail try is still there" (contains f'.function_body "Stm:Try");
    assert_bool "its result type is lifted" (contains f'.function_body "result_type=Type:Sum[Type:Unit,");
    assert_bool "the return's try is gone" (not (contains f'.function_body "channel=\"Early_Return_Loop_f\""))
  end


(* What the pass cannot handle is reported with the channel's name *)
let test_unsupported =
  "unsupported" >:: fun _ -> begin
    (* an assignment of a returning call to a variable whose type the pass does not know *)
    let f =
      mk_function ~name:"f" ~parameters:[] ~return_type:int_type begin
        Seq (AssignVariable { variable_identifier = id "unknown"; assigned_value = call_loop "f_loop" }, Expression (Value (Int Z.minus_one)))
      end
    in
    match Exceptions.resolve_early_returns ~enclosing:f ~helpers:[ loop_helper ~name:"f_loop" return_in_loop ] with
    | Ok _          -> assert_failure "expected an error"
    | Error message -> assert_bool message (String.is_prefix message ~prefix:"Early_Return_Loop_f: ")
  end


let test_suite =
  "early returns as exceptions" >::: [
    test_no_early_return;
    test_return_in_loop;
    test_generated_names;
    test_constructor_value_is_caught;
    test_nested_loops;
    test_sail_throw_is_left;
    test_return_inside_sail_try;
    test_unsupported;
  ]

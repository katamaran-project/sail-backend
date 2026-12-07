open Base
open OUnit2

module RegisterSetters = Sail_katamaran_rewrites.RegisterSetters


(*
   Each test runs a function f through Sail's type checker and RegisterSetters.rewrite,
   and compares f's body with that of the expected function (see RewriteTesting).

   Sail turns an assignment to a field of a bitfield register, status->IE() = v, into a call
   of the setter _set_Status_IE(ref status, v), which takes a register reference
   (status[IE] = v becomes an assignment to the bits of the field instead).
   muSail has no register references, so the call becomes status = _update_Status_IE(status, v).
*)

let prelude : string list = [
  {| default Order dec |};
  {| type bits('n) = bitvector('n) |};
  {| val vector_subrange : forall 'n 'm 'o, 0 <= 'o <= 'm < 'n. (bits('n), int('m), int('o)) -> bits('m - 'o + 1) |};
  {| val vector_update_subrange : forall 'n 'm 'o, 0 <= 'o <= 'm < 'n. (bits('n), int('m), int('o), bits('m - 'o + 1)) -> bits('n) |};
  {| val sub_atom : forall 'n 'm. (int('n), int('m)) -> int('n - 'm) |};
  {| val __deref : forall ('a : Type). register('a) -> 'a |};
  {| bitfield Status : bits(8) = { IE : 3, PRV : 1 .. 0 } |};
  {| register status : Status |};
  (* a function of the model's own that takes a register reference *)
  {| val clear : register(Status) -> unit |};
]

let rewrites = [ ("inline_register_setters", RegisterSetters.rewrite) ]

let test (signature : string) (name : string) ~(source : string) ~(expected : string) : test =
  RewriteTesting.test_rewrite rewrites ~prelude:(prelude @ [ signature ]) name ~source ~expected

let test_unchanged (signature : string) (name : string) ~(source : string) : test =
  RewriteTesting.test_unchanged rewrites ~prelude:(prelude @ [ signature ]) name ~source


let test_suite =
  "register setters" >::: [
    "inlined" >::: [
      test {| val f : bits(1) -> unit |} "field call syntax"
        ~source:  {| function f(v) = status->IE() = v |}
        ~expected:{| function f(v) = status = _update_Status_IE(status, v) |};

      test {| val f : bits(2) -> unit |} "a field of several bits, in a block"
        ~source:  {| function f(p) = { status->PRV() = p; status->IE() = 0b1 } |}
        ~expected:{| function f(p) = { status = _update_Status_PRV(status, p); status = _update_Status_IE(status, 0b1) } |};
    ];

    "left as they are" >::: [
      test_unchanged {| val f : unit -> bits(1) |} "a read of a field"
        ~source:{| function f() = status[IE] |};

      (* Sail makes an assignment to the field's bits of this, not a call to the setter *)
      test_unchanged {| val f : bits(1) -> unit |} "an assignment with the index syntax"
        ~source:{| function f(v) = status[IE] = v |};

      (* the translation reports the call: the inlined call would call a function that is not translated *)
      "the update function is ignored" >:: (fun _ ->
          let excluded = Map.of_alist_exn (module String) [ ("_update_Status_IE", Configuration.FunctionExclusion.NoOp) ]
          and source   = {| function f(v) = status->IE() = v |}
          in
          RewriteTesting.with_setting Configuration.excluded_functions excluded (fun () ->
              RewriteTesting.assert_rewritten rewrites ~prelude:(prelude @ [ {| val f : bits(1) -> unit |} ]) ~source ~expected:source));

      (* a function of its own that takes a register reference: not a setter *)
      test_unchanged {| val f : unit -> unit |} "another function with a register reference"
        ~source:{| function f() = clear(ref status) |};
    ];
  ]

type t = {
  (*
     List of all translated definitions.
     The definitions appear in the same order as their corresponding Sail-definitions were provided by Sail.
  *)
  definitions : (Sail.sail_definition * Definition.t) list;

  (*
     This map keeps track of the types of the arguments passed in calls to polymorphic functions.

     For example, take the polymorphic function

       val xor : forall 'n. bits('n) -> bits('n) -> bits('n)

     and it is called with the following arguments:

       xor(0b0, 0b0)
       xor(0b00, 0b00)

     then this map would contain

       xor -> [ [ Bitvector(1); Bitvector(1) ];
                [ Bitvector(2); Bitvector(2) ] ]
  *)
  polymorphic_argtypes : Type.t list list Identifier.Map.t;
}


let empty =
  {
    definitions          = [];
    polymorphic_argtypes = Identifier.Map.empty;
  }


(*
   The program's top-level values by name: let width = 32 maps width to 32. A name with two value
   definitions (Sail rejects that) is left out: which value it has is not known.
*)
let unique_values (program : t) : Value.t Identifier.Map.t =
  let value_definitions : Definition.Value.t list =
    Definition.Select.(select (without_sail_definition @@ value_definition) program.definitions)
  in
  let definition_counts : int Identifier.Map.t =
    Base.List.fold value_definitions ~init:Identifier.Map.empty ~f:(fun counts (value_definition : Definition.Value.t) ->
        Identifier.Map.update counts value_definition.identifier ~f:(fun count -> 1 + Base.Option.value count ~default:0)
      )
  in
  Base.List.fold value_definitions ~init:Identifier.Map.empty ~f:(fun values (value_definition : Definition.Value.t) ->
      if Base.Int.equal (Identifier.Map.find_exn definition_counts value_definition.identifier) 1
      then Identifier.Map.set values ~key:value_definition.identifier ~data:value_definition.value
      else values
    )

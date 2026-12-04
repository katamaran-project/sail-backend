(*
   The value of a string expression, if it is known at compile time: a literal, or a top-level value.
   sail_assert(c, message) needs its message known: in

     let unaligned = "unaligned access"
     ...
     assert(is_aligned(address), unaligned)

   the message is "unaligned access".

   Local variables are not looked at: a variable is known if a top-level value has its name, even when
   a local variable of that name hides it.
*)

module Expression = Nanosail.Ast.Expression
module Program    = Nanosail.Ast.Program
module Value      = Nanosail.Ast.Value

(* The program's top-level string values: let unaligned = "unaligned access" *)
type top_level = string Identifier.Map.t


(* The top-level values whose value is a string (see Program.unique_values) *)
let top_level_of_program (program : Program.t) : top_level =
  Identifier.Map.filter_map (Program.unique_values program) ~f:(fun (value : Value.t) ->
      match value with
      | String value -> Some value
      | Unit
      | Bool _
      | Int _
      | Bit _
      | Bitvector _
      | Prod _
      | Record _
      | Enum _
      | Union _
      | Sum _        -> None
    )


let of_expression
    ~(top_level : top_level  )
    (expression : Expression.t) : string option
  =
  match expression with
  | Value (String value)            -> Some value
  | Value (Unit | Bool _ | Int _ | Bit _ | Bitvector _ | Prod _ | Record _ | Enum _ | Union _ | Sum _) -> None
  | Variable (identifier, _typ)      -> Identifier.Map.find top_level identifier
  | TopLevelValue (identifier, _typ) -> Identifier.Map.find top_level identifier
  | List _
  | UnaryOperation _
  | BinaryOperation _
  | Record _
  | Enum _
  | Variant _
  | Injection _
  | Tuple _
  | Bitvector _                     -> None

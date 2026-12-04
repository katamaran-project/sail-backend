(*
   What a size becomes before it is printed. A size is any type-level numeric expression the printer
   prints: a bitvector width, a vector length, the index of a width family or record, a named size
   argument (f (kid__n := 4)), the body of a numeric type abbreviation (Definition xlen := 32).

   With inline-definitions-in-notations, the numeric type abbreviations it names are replaced by their
   definitions (inline); inside a function definition, a size Rocq cannot express is a hole (check).
   Translation.decide_size decides with these; Rocq.Numeric prints the result.
*)
open ExtBase

module Definition          = Nanosail.Ast.Definition
module Numeric             = Nanosail.Ast.Numeric
module Program             = Nanosail.Ast.Program
module TypeLevelParameters = Nanosail.Ast.TypeLevelParameters
module TypeQuantifier      = Nanosail.Ast.TypeQuantifier


(*
   The numeric type abbreviations of a program by name, such as type xlen : Int = 32, with their type
   quantifiers. A name normally has one; the list keeps them all, so that a lookup can tell an ambiguous name.
*)
type abbreviations = (TypeQuantifier.t * Numeric.Expression.t) list Identifier.Map.t


let abbreviations_of_program (program : Program.t) : abbreviations =
  let selected : (Identifier.t * (TypeQuantifier.t * Numeric.Expression.t)) list =
    Definition.Select.(select (without_sail_definition @@ type_definition @@ of_abbreviation of_numeric_expression) program.definitions)
  in
  List.fold (List.rev selected) ~init:Identifier.Map.empty ~f:(fun abbreviations (identifier, definition) ->
      Identifier.Map.update abbreviations identifier ~f:(fun definitions ->
          definition :: Option.value definitions ~default:[]
        )
    )


(* Why an abbreviation cannot be inlined *)
type inline_error =
  | Quantified of Identifier.t   (* type xlen('n) : Int = ...: inlining does not instantiate type quantifiers *)
  | Ambiguous  of Identifier.t   (* two numeric abbreviations of the same name *)


let equal_inline_error (error : inline_error) (error' : inline_error) : bool =
  match error, error' with
  | Quantified identifier, Quantified identifier' -> Identifier.equal identifier identifier'
  | Ambiguous identifier , Ambiguous identifier'  -> Identifier.equal identifier identifier'
  | Quantified _, Ambiguous _
  | Ambiguous _ , Quantified _                    -> false


(*
   The expression with each abbreviation it names (as Id; a size variable 'n is a Var and never one) replaced
   by its definition: xlen * 2 becomes 32 * 2. The identifiers are looked up in the expression as given, so an
   abbreviation defined in terms of another one is inlined one level only. The first identifier (in the order
   of Numeric.Expression.identifiers) that cannot be inlined is the error.
*)
let inline
    (abbreviations      : abbreviations          )
    (numeric_expression : Numeric.Expression.t   ) : (Numeric.Expression.t, inline_error) Result.t
  =
  let substitution (identifier : Identifier.t) : ((Identifier.t * Numeric.Expression.t) option, inline_error) Result.t =
    match Identifier.Map.find abbreviations identifier with
    | None | Some []                                 -> Ok None
    | Some [ (TypeQuantifier [], definition) ]       -> Ok (Some (identifier, definition))
    | Some [ (TypeQuantifier (_ :: _), _) ]          -> Error (Quantified identifier)
    | Some (_ :: _ :: _)                             -> Error (Ambiguous identifier)
  in
  let rec substitutions (identifiers : Identifier.t list) : ((Identifier.t * Numeric.Expression.t) list, inline_error) Result.t =
    match identifiers with
    | []                        -> Ok []
    | identifier :: identifiers -> begin
        match substitution identifier with
        | Error error  -> Error error
        | Ok found     -> begin
            match substitutions identifiers with
            | Error error -> Error error
            | Ok rest     -> Ok (Option.to_list found @ rest)
          end
      end
  in
  match substitutions (Numeric.Expression.identifiers numeric_expression) with
  | Error error        -> Error error
  | Ok substitutions   -> begin
      Ok begin
        List.fold substitutions ~init:numeric_expression ~f:(fun numeric_expression (identifier, definition) ->
            Numeric.Expression.substitute_identifier identifier definition numeric_expression
          )
      end
    end


(* Why a size cannot be printed inside a function definition *)
type problem =
  | Unbound         of Identifier.t (* a size variable the function's signature does not bind *)
  | DividesVariable                 (* a division or modulus of a size variable *)


let equal_problem (problem : problem) (problem' : problem) : bool =
  match problem, problem' with
  | Unbound identifier, Unbound identifier' -> Identifier.equal identifier identifier'
  | DividesVariable   , DividesVariable     -> true
  | Unbound _         , DividesVariable
  | DividesVariable   , Unbound _           -> false


(*
   Whether Rocq can print the size, given the size variables in scope (bound: those of the enclosing
   function's signature; None outside function definitions, where every size can be printed).

   - A size variable (kid__n) that the signature does not bind is unknown to Rocq. This happens when a size
     depends on the value of a parameter (val f : forall 'n. (int('n), ...) with bits('n) in the body), which
     muSail types cannot express, and for Sail's existential variables. The first such variable is the problem.
   - A division or modulus of a size variable, as in Sail's bits(8 * ('p / 8)) for a 'p that its constraints
     make a multiple of 8, would need those constraints to identify the size with 'p; they are not translated.
*)
let check
    ~(bound             : Identifier.Set.t option)
    (numeric_expression : Numeric.Expression.t   ) : (unit, problem) Result.t
  =
  let rec divides_a_variable (numeric_expression : Numeric.Expression.t) : bool =
    match numeric_expression with
    | Constant _                                        -> false
    | Id _                                              -> false
    | Var _                                             -> false
    | Neg operand                                       -> divides_a_variable operand
    | PowerOf2 operand                                  -> divides_a_variable operand
    | BinaryOperation ((Div | Mod), left, right)        -> not (List.is_empty (TypeLevelParameters.numeric_identifiers left @ TypeLevelParameters.numeric_identifiers right))
    | BinaryOperation ((Add | Sub | Mul), left, right)  -> divides_a_variable left || divides_a_variable right
  in
  match bound with
  | None       -> Ok ()
  | Some bound -> begin
      let unbound =
        List.filter (TypeLevelParameters.numeric_variables numeric_expression) ~f:(fun identifier ->
            not (Identifier.Set.mem bound identifier)
          )
      in
      match unbound with
      | identifier :: _                                 -> Error (Unbound identifier)
      | [] when divides_a_variable numeric_expression   -> Error DividesVariable
      | []                                              -> Ok ()
    end

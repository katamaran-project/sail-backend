(*
   In a first phase, Sail code is translated into an intermediate language called nanosail.
   During a second phase, nanosail is translated into muSail.

   This module (and its submodules) contain all data types and functionality
   related to this intermediate language.

   Design-wise, nanosail is supposed to be a distilled version of Sail, i.e.,
   it contains only those bits of information that are relevant to
   the translation in muSail.
*)

module Identifier           = Identifier   (* outside the AST, since the configuration names identifiers too *)
module Numeric              = Numeric
module Kind                 = Kind
module UnaryOperator        = UnaryOperator
module BinaryOperator       = BinaryOperator
module Type                 = Type
module TypeArgument         = TypeArgument
module Value                = Value
module Statement            = Statement
module Expression           = Expression
module Definition           = Definition
module TypeQuantifier       = TypeQuantifier
module SumSide              = SumSide
module Renaming             = Renaming
module Program              = Program
module TypeLevelParameters  = TypeLevelParameters
module TypeFamily           = TypeFamily
module ConstructorFields    = ConstructorFields
module NamedSizeArguments   = NamedSizeArguments
module Signatures           = Signatures
module Specialization       = Specialization
module Extern               = Extern
module Sizes                = Sizes
module Bitvector            = Bitvector
module ValueNames           = ValueNames
module InlinedScrutinee     = InlinedScrutinee
module CompileTimeIntegers  = CompileTimeIntegers
module CompileTimeStrings   = CompileTimeStrings
module BuiltinCalls         = BuiltinCalls
module ForeignCalls         = ForeignCalls

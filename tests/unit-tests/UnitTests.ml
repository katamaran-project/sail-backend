open OUnit2

module Shared = Shared

let tests =
  "all tests" >::: [
    ConversionTests.test_suite;
    PrecedenceFormatterTests.test_suite;
    ExtendedIntegerTests.test_suite;
    ConvertBitsToZTests.test_suite;
    NumericExpressionPrettyPrintingTests.test_suite;
    PatternMatchingTests.test_suite;
    NormalizationTests.test_suite;
    SimplificationTests.test_suite;
    ListTests.test_suite;
    DocumentTests.test_suite;
    DocumentSpanTests.test_suite;
    RocqOriginsTests.test_suite;
    SourceMapTests.test_suite;
    SequenceTests.test_suite;
    RenamingTests.test_suite;
    BlockTests.test_suite;
    MakeSequenceTests.test_suite;
    ConfigurationTests.test_suite;
    ConstantTypeConditionalsTests.test_suite;
    ParameterPatternsTests.test_suite;
    TupleParametersTests.test_suite;
    RegisterSettersTests.test_suite;
    VectorRegistersTests.test_suite;
    AssertMessagesTests.test_suite;
    ExcludedCallsTests.test_suite;
    ReachableDefinitionsTests.test_suite;
    SolvedIndicesTests.test_suite;
    ConstantConditionsTests.test_suite;
    RuntimeWidthsTests.test_suite;
    FunctionClausesTests.test_suite;
    BranchConstraintsTests.test_suite;
    UnionValueTests.test_suite;
    TopLevelValueScopeTests.test_suite;
    EarlyReturnsTests.test_suite;
    FileStructureTests.test_suite;
    SourcePathsTests.test_suite;
    SourceLocationTests.test_suite;
    LocationCoverageTests.test_suite;
    AdditionalFilesTests.test_suite;
    TemplateOutputsTests.test_suite;
    FunctionCallPrettyPrintingTests.test_suite;
    StatementEqualityTests.test_suite;
    FExprTests.test_suite;
    UnionPolymorphicFunctionsTests.test_suite;
    ExceptionsTests.test_suite;
    RuntimeSizesTests.test_suite;
    TypeLevelParametersTests.test_suite;
    NamedSizeArgumentsTests.test_suite;
    SignaturesTests.test_suite;
    SpecializationTests.test_suite;
    NumericSubstitutionTests.test_suite;
    ExternTests.test_suite;
    SizesTests.test_suite;
    BitvectorTests.test_suite;
    ValueNamesTests.test_suite;
    InlinedScrutineeTests.test_suite;
    CompileTimeIntegersTests.test_suite;
    LinearNormalisationTests.test_suite;
    BuiltinCallsTests.test_suite;
    NanosailToMicrosailTests.test_suite;
    RocqPrintingTests.test_suite;
    EqDecPlanTests.test_suite;
    ConcreteInstancesTests.test_suite;
    TypeFamilyTests.test_suite;
    ConstructorFieldsTests.test_suite;
  ]


(* Set verbosity level to quiet unless user explicitly specified it using an environment variable *)
let _ =
  match Sys.getenv_opt Configuration.verbosity_level_environment_variable with
  | None   -> Configuration.(set verbosity_level) LogLib.VerbosityLevel.quiet
  | Some _ -> ()


let _ = run_test_tt_main tests

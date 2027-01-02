//! Typed, storage-neutral executable Solve vocabulary.

mod algorithm_block;
mod call;
mod compact_placement;
mod demand;
mod entry;
mod host_forks;
mod integer_interval;
mod pass_independence;
mod program;
mod runtime_tensor;
mod target_admission;
mod target_specialization;
mod types;

pub use compact_placement::{CompactJacobianPlacement, CompactJacobianPlacementReceipt};
pub use target_admission::{
    SolveAdmittedFunctionDomain, SolveFunctionTarget, SolveFunctionTargetRefusal,
};

pub use algorithm_block::{
    SolveAlgorithmBlock, SolveAlgorithmBlockConstructionError, SolveAlgorithmBlockDigest,
    SolveAlgorithmBlockDigestError, SolveAlgorithmCodeEntityKind, SolveAlgorithmCodeRef,
    SolveBlockCallLevels, SolveBlockFunctions, SolveBlockMethod, SolveBlockMethodKind,
    SolveBlockSlotDeclaration, SolveBlockWorkspace, SolveStatusBinding,
};
pub(crate) use call::dependency::CheckedCallDependencyProjection;
pub use call::dependency::SolveCallDependency;
pub use call::{
    ArticulatedJointReduction, AssertionRegionKind, AssertionRegionStep, AssertionSource,
    BodyQuaternionKinematics, BoundSolvePureCallBody, CheckedAssertionFlow, SOLVE_OPERATION_KINDS,
    ScopedSolvePureCallTable, SolveAssertionLevel, SolveCallSiteCount, SolveCallValueRole,
    SolveLaneFaultSite, SolveLaneStaging, SolveLaneWorkspace, SolveLoopCallee,
    SolvePureCallDirectionalOwner, SolvePureCallDirectionalSite, SolvePureCallForms,
    SolvePureCallIdentity, SolvePureCallInputCoordinate, SolvePureCallOutput,
    SolvePureCallOutputKind, SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallProvenance,
    SolvePureCallSite, SolvePureCallTable, SolvePureCallTableBuilder, SolvePureCallTableWire,
    SolvePureCallWireError, SolvePureCallWireScope, SolveRecursionProfile, SolveRecursiveGroup,
    SolveRecursiveMember, SolveScalarBoundary, SolveScalarBoundaryError, SolveScalarCrossing,
    SolveScalarInput, SolveScalarOutput, SolveTrialFaultClear, SolveTrialFaultCode,
    SpecializedFrames, solve_operation_kind,
};
pub use demand::{SolveLiveness, SolveOutputDemand, visit_demanded_calls, visit_demanded_reads};
pub use entry::{
    EntryCallCatalog, EntryCallOccurrence, EntryCallOccurrenceId, EntryCallOccurrences,
    EntryCallPartition, EntryCallTarget, EntryPartitionCall, SharedEntryCallPlan,
    SharedHelperProgramEntry, TypedProgramEntry,
};
pub use integer_interval::{
    SolveIntegerInterval, fold_integer_compare, fold_scalar_binary, fold_scalar_unary,
};
pub use pass_independence::{IndependentPasses, LaneExactness, SolveIndexForm};
pub use program::parameter_stage::{
    SolveParameterCallStep, SolveParameterStageCandidate, SolveParameterStageError,
    SolveParameterStageValue,
};
pub use program::print_plan::{
    FoldEdit as SolveFoldEdit, SolveElementAxis, SolveForkCarries, SolvePassCells, SolveSerialFold,
    SolveTensorKernel, SolveTensorPart, fold_rows_through_capture,
};
pub use program::{
    MAX_UNROLLED_OPERATIONS, MAX_UNROLLED_PASSES, ProgramAssertion, ProgramAssignedState,
    ProgramCall, ProgramRegister, ProgramRuntimeTensor, ProgramSlot, ProgramTensorViewAxis,
    SOLVE_STATIC_MATRIX_WORK, SolveAggregateBinaryDirectionalSource,
    SolveAggregateDirectionalColumns, SolveAggregateUnaryDirectionalSource, SolveAliasPlan,
    SolveArmHome, SolveArmHomes, SolveAssertionForwarding, SolveAssertionMessage,
    SolveAssignedConditional, SolveAssignedStateId, SolveAssignedStateOperation,
    SolveBinaryDirectionalSource, SolveBinaryOperator, SolveBinaryToken, SolveBodyItem,
    SolveBooleanInput, SolveChainSource, SolveCheckedToken, SolveCompareOperator,
    SolveConditionalArm, SolveConversionOperator, SolveConversionToken, SolveDomainCheck,
    SolveElementOperand, SolveElementToken, SolveFiniteCheck, SolveFoldHome, SolveFrameCells,
    SolveFrameItem, SolveFusedRegister, SolveFusionPlan, SolveGuardOutputs, SolveHostPrintView,
    SolveIntegerDeployment, SolveIntegerFloorShift, SolveIntegerFrame, SolveIntegerIntervals,
    SolveIntegerLiteral, SolveIntegerWidth, SolveKernel, SolveLiteral, SolveLiteralInitialization,
    SolveName, SolveNameSpace, SolveOperation, SolveOutputCopy, SolvePrintFacts, SolvePrintPlan,
    SolveProgramConstructionError, SolveProgramRegion, SolvePureCallReverseOwner, SolveRealFact,
    SolveRealFlow, SolveReductionOperator, SolveRegisterFrame, SolveRegisterHome, SolveRegisterId,
    SolveRegisterPlacement, SolveRowContraction, SolveScalarLifetime, SolveSlot, SolveSlotAccess,
    SolveSlotId, SolveSlotPlacement, SolveSpannedOperation, SolveStorageClass, SolveStoragePlan,
    SolveTensorViewAxis, SolveUnaryDirectionalSource, SolveUnaryOperator, SolveUnaryToken,
    TypedProgram, TypedProgramBuilder, conditional_regions, index_forms, invariant_guard,
    promoted_concatenate_dimensions,
};
pub use program::{
    SolveFrameCellsRequest, SolveFrameLayout, SolveFrameMember, SolveFrameMemberKind,
    SolveFramePool, SolvePooledProgram, SolveRegionField, SolveRegionStep,
};
pub use runtime_tensor::{
    SolveRuntimeTensorId, SolveRuntimeTensorOperation, SolveRuntimeTensorType,
};
pub use types::{
    SolveArithmeticProfile, SolveConstantOverflow, SolveIntegerDomain, SolveRealFormat,
    SolveRealLiteralFacts, SolveScalarType, SolveSubnormals, SolveTypeConstructionError,
    SolveValue, SolveValueKind, SolveValueType,
};

pub use host_forks::SolveHostForks;
pub use target_specialization::{
    SolveDeviceArithmetic, SolveMaterializedJacobian, SolveSpecializationIdentity,
    SolveTargetLayout, SolveTargetProfile, SolveTargetProfileError, SolveTargetSelection,
};

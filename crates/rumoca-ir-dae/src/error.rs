#[cfg(test)]
mod tests;

use std::fmt;

use rumoca_core::{
    ClockLatticeErrorKind, DefId, Span, StructuredIndexDomainError, TypeId, VarName,
};

use crate::{DaeProvenanceOrigin, ScalarType, ValueType, VariableRole};

/// Failure to construct or decode the DAE.
#[derive(Debug, Clone, PartialEq, thiserror::Error)]
pub enum DaeConstructionError {
    #[error("invalid or duplicate external table descriptor {table_id}")]
    InvalidExternalTableMetadata { table_id: u64 },
    #[error("model expression escaped its construction-issued conditional arm")]
    InvalidModelActivationScope { span: Span },
    #[error("missing source provenance for {origin}")]
    MissingProvenance {
        origin: DaeProvenanceOrigin,
        attempted_span: Option<Span>,
    },
    #[error("DAE provenance references an unknown source: {span:?}")]
    UnknownSource { span: Span },
    #[error("DAE provenance range {span:?} is invalid for source length {source_len}")]
    InvalidSourceRange { span: Span, source_len: usize },
    #[error("invalid effective Flat type identity {type_id}")]
    InvalidEffectiveTypeId { type_id: TypeId, span: Span },
    #[error(
        "effective Flat type identity {type_id} has conflicting DAE layouts: \
         established {established_type:?}, attempted {attempted_type:?}"
    )]
    ConflictingEffectiveType {
        type_id: TypeId,
        established_type: Box<ValueType>,
        attempted_type: Box<ValueType>,
        established: crate::DaeProvenance,
        attempted: crate::DaeProvenance,
    },
    #[error("invalid structured DAE domain: {source}")]
    InvalidDomain {
        #[source]
        source: StructuredIndexDomainError,
        span: Span,
    },
    #[error("invalid exact DAE clock value: {source}")]
    InvalidClockLattice {
        #[source]
        source: ClockLatticeErrorKind,
        span: Span,
    },
    #[error("`previous` expression has no exact owning clock")]
    MissingPreviousClockOwner { span: Span },
    #[error("clocked builtin `{operator}` does not have its required checked operand")]
    InvalidClockedOperand { operator: &'static str, span: Span },
    #[error("expression form is outside the checked DAE lowering grammar")]
    InvalidExpressionForm { span: Span },
    #[error(
        "event-generating relation in a structured equation requires a compact structured event owner"
    )]
    UnsupportedStructuredEvent { span: Span },
    #[error("a delay read more than one conditional arm deep has no replayable operand owner")]
    UnsupportedNestedArmDelay { span: Span },
    #[error(
        "an assertion level must name a predefined `AssertionLevel` literal; another evaluable level expression has no checked lowering"
    )]
    UnsupportedAssertionLevel { span: Span },
    #[error("clock-domain analysis did not construct the required exact clock owner")]
    MissingClockDomainOwner { span: Span },
    #[error("{arena} exceeded its u32 identity capacity at {attempted_index}")]
    CapacityExceeded {
        arena: &'static str,
        attempted_index: usize,
        span: Span,
    },
    #[error("unknown {kind} identity {index}")]
    UnknownId {
        kind: &'static str,
        index: u64,
        span: Span,
    },
    #[error("expression type mismatch: expected {expected:?}, found {found:?}")]
    TypeMismatch {
        expected: ScalarType,
        found: ScalarType,
        span: Span,
    },
    #[error("predefined String declaration identity mismatch: expected {expected}, found {found}")]
    ConflictingPredefinedString {
        expected: DefId,
        found: DefId,
        span: Span,
    },
    #[error("predefined String registration mismatch: expected {expected}, found {found}")]
    ConflictingPredefinedStringRegistration { expected: DefId, found: DefId },
    #[error("predefined String declaration was not registered by semantic analysis")]
    MissingPredefinedString { span: Span },
    #[error(
        "String conversion currently requires a scalar Real, Integer, or Boolean value, found {found:?}"
    )]
    InvalidStringConversionSource { found: ScalarType, span: Span },
    #[error("String significantDigits requires a Real value, found {found:?}")]
    InvalidSignificantDigitsSource { found: ScalarType, span: Span },
    #[error("String explicit format requires a Real or Integer value, found {found:?}")]
    InvalidStringFormatSource { found: ScalarType, span: Span },
    #[error("expression shape mismatch")]
    ShapeMismatch { span: Span },
    #[error("function call `{function}` has no checked call-shape certificate")]
    MissingFunctionCallCertificate { function: VarName, span: Span },
    #[error("history operator `{operator}` has no matching checked occurrence certificate")]
    MissingHistoryOperatorCertificate { operator: &'static str, span: Span },
    #[error("function result projection does not match its issued call owner")]
    InvalidCallProjectionOwner { span: Span },
    #[error("event invocation requires its own function call and a when trigger")]
    InvalidEventInvocation { span: Span },
    #[error("dynamic quotient expression {expression} already has a runtime owner")]
    DuplicateRuntimeQuotientOwner { expression: u32, span: Span },
    #[error("runtime quotient replay stage `{stage}` violates the owner protocol")]
    InvalidQuotientReplayStage { stage: &'static str, span: Span },
    #[error("a begun runtime quotient replay was never completed")]
    UnconsumedQuotientReplay { span: Span },
    #[error("expected a scalar expression")]
    ExpectedScalar { span: Span },
    #[error("expected a numeric expression, found {found:?}")]
    ExpectedNumeric { found: ScalarType, span: Span },
    #[error("expected a primitive relational expression")]
    ExpectedPrimitiveRelation { span: Span },
    #[error("invalid expression arity: expected {expected}, found {found}")]
    InvalidArity {
        expected: usize,
        found: usize,
        span: Span,
    },
    #[error("empty array needs an explicit type")]
    EmptyArray { span: Span },
    #[error("range step cannot be zero")]
    ZeroRangeStep { span: Span },
    #[error("range bounds must be literal Integer expressions")]
    InvalidRangeBound { span: Span },
    #[error("range extent exceeds the DAE u32 domain")]
    RangeExtentOverflow { span: Span },
    #[error("array extent must be a nonnegative literal Integer")]
    InvalidArrayExtent { span: Span },
    #[error("expected a finite, strictly-positive parameter expression")]
    InvalidPositiveParameter { span: Span },
    #[error(
        "dynamic time-event deadline must be a closed scalar Real expression with at-most-discrete variability"
    )]
    InvalidDynamicTimeEventDeadline { span: Span },
    #[error(
        "discontinuous builtin `{operator}` requires statically computable operands until it has a checked event owner"
    )]
    NonStaticDiscontinuity { operator: &'static str, span: Span },
    #[error("builtin `{operator}` operands are outside the defined numeric domain")]
    UndefinedBuiltinDomain { operator: &'static str, span: Span },
    #[error("invalid array subscript")]
    InvalidSubscript { span: Span },
    #[error("invalid one-based enumeration ordinal {ordinal}")]
    InvalidEnumerationOrdinal { ordinal: i64, span: Span },
    #[error("{}", binder_scope(.expected_domain, .found_domain))]
    InvalidBinderScope {
        expected_domain: Option<u32>,
        found_domain: u32,
        span: Span,
    },
    #[error("{}", function_scope(.expected_function, .found_function))]
    InvalidFunctionScope {
        expected_function: Option<u32>,
        found_function: u32,
        span: Span,
    },
    #[error(
        "function value {value} reads definition {found_definition}, expected {expected_definition:?}"
    )]
    InvalidFunctionValueRead {
        value: u32,
        expected_definition: Option<u32>,
        found_definition: u32,
        span: Span,
    },
    #[error(
        "a value that may be absent is passed where only the returned record or an accepting call argument may hold it"
    )]
    InvalidAssignedStatePass { span: Span },
    #[error("model coordinate `{coordinate}` cannot be captured by a pure function")]
    InvalidFunctionCoordinate {
        coordinate: &'static str,
        span: Span,
    },
    #[error("function {function} calls non-prior function {target} outside its recursive SCC")]
    InvalidFunctionDependency {
        function: u32,
        target: u32,
        span: Span,
    },
    #[error("invalid derivative function: {reason}")]
    InvalidFunctionDerivative { reason: &'static str, span: Span },
    #[error("reserved recursive functions do not form one strongly connected component")]
    InvalidRecursiveFunctionGroup { span: Span },
    #[error("variable `{name}` has the wrong DAE coordinate role")]
    InvalidVariableRole { name: VarName, span: Span },
    #[error(
        "initialization definition for `{name}` requires an unbound non-Real parameter with fixed=false"
    )]
    InvalidInitialParameter { name: VarName, span: Span },
    #[error(
        "`{name}` is marked evaluable but is not a fixed, non-tunable parameter whose binding reads only constants and evaluable parameters"
    )]
    InvalidEvaluableParameter { name: VarName, span: Span },
    #[error("`{name}` exports an input or output causality its declaration does not carry")]
    InvalidDeclaredCausality { name: VarName, span: Span },
    #[error("variable `{name}` of type {found:?} cannot be a {role:?} DAE coordinate")]
    InvalidVariableType {
        name: VarName,
        role: VariableRole,
        found: ScalarType,
        span: Span,
    },
    #[error("duplicate {kind} definition for identity {index}")]
    DuplicateDefinition {
        kind: &'static str,
        index: u32,
        span: Span,
    },
    #[error("duplicate {kind} construction")]
    DuplicateTopology {
        kind: &'static str,
        span: Option<Span>,
    },
    #[error("duplicate {kind} key `{key}`")]
    DuplicateKey {
        kind: &'static str,
        key: String,
        span: Span,
    },
    #[error("variable identity {variable} is not owned by clock identity {clock}")]
    MissingClockOwnership {
        variable: u32,
        clock: u32,
        span: Span,
    },
    #[error(
        "variable identity {variable} is already owned by clock identity {established_clock}, \
         not clock identity {attempted_clock}"
    )]
    ConflictingClockOwnership {
        variable: u32,
        established_clock: u32,
        attempted_clock: u32,
        established: crate::DaeProvenance,
        attempted: crate::DaeProvenance,
    },
    #[error("invalid B.1c topology plan at discrete-value target identity {target}")]
    InvalidDiscreteTopologyPlan { target: u32, span: Span },
    #[error("a when-assignment must subtract its value from the declared discrete Real target")]
    InvalidDiscreteRealAssignment { span: Span },
    #[error("invalid scalar selection of B.1c target identity {target}")]
    InvalidDiscreteElementSelection { target: u32, span: Span },
    #[error("B.1c owner target order mismatch: expected {expected:?}, found {found:?}")]
    InvalidDiscreteTargetOrder {
        expected: Option<u32>,
        found: Option<u32>,
        span: Span,
    },
    #[error("B.1c owner must contain at least one target and one branch")]
    EmptyDiscreteValueOwner { span: Span },
    #[error("a model-event transaction must contain at least one target and one step")]
    EmptyModelEventTransaction { span: Span },
    #[error("model-event transaction target identity {target} was not declared by its owner")]
    UndeclaredModelEventTarget { target: u32, span: Span },
    #[error("model-event transaction does not define every declared target")]
    IncompleteModelEventTransaction { span: Span },
    #[error("algorithm target `{target}` has no value at the end of its `when` block")]
    MissingAlgorithmBlockValue { target: VarName, span: Span },
    #[error(
        "algorithm target `{target}` written in a later `elsewhen` block has no model coordinate"
    )]
    UnresolvedAlgorithmHoldTarget { target: VarName, span: Span },
    #[error(
        "an event action (reinit, assert, terminate, print or a procedure call) in a later `elsewhen` block of an algorithm is not supported: suppressing it when an earlier block becomes active at the same instant (MLS §8.3.5) is not yet representable"
    )]
    UnsupportedLaterWhenAction { span: Span },
    #[error("an unconditional B.1c owner must contain exactly one `always` branch")]
    InvalidDiscreteBranchSet { span: Span },
    #[error("an observed B.1c owner must be unstructured and contain exactly one `always` branch")]
    InvalidObservedDiscreteOwner { span: Span },
    #[error(
        "separate algorithm statements write different targets of one B.1c owner, so their simultaneous activation has no checked owner"
    )]
    UnorderedSimultaneousStatements { span: Span },
    #[error(
        "B.1c target identity {target} reads not-yet-issued current discrete value {dependency}"
    )]
    UnissuedDiscreteDependency {
        target: u32,
        dependency: u32,
        span: Span,
    },
    #[error("`{symbol}` is not a legal external function entry point")]
    InvalidExternalSymbol { symbol: VarName, span: Span },
    #[error("external function link facts must name a nonempty library, include, or directory")]
    InvalidExternalLinkage { span: Span },
    #[error("external result enumeration requires a named declaration and an enumeration return")]
    InvalidExternalResultEnumeration { span: Span },
    #[error(
        "impure external function `{name}` is only callable from an initial equation/algorithm, \
         a `when` body, or another impure function"
    )]
    IllegalImpureCallContext { name: VarName, span: Span },
    #[error("missing {kind} definition for identity {index}")]
    IncompleteDefinition {
        kind: &'static str,
        index: u32,
        span: Span,
    },
    #[error("unsupported DAE schema version {found}; expected {expected}")]
    InvalidSchemaVersion { expected: u16, found: u16 },
    #[error("malformed DAE wire column `{column}`")]
    MalformedWire { column: &'static str },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ScopeViolation {
    Binder(Option<u32>, u32),
    Function(Option<u32>, u32),
}

fn binder_scope(expected: &Option<u32>, found: &u32) -> ScopeViolation {
    ScopeViolation::Binder(*expected, *found)
}

fn function_scope(expected: &Option<u32>, found: &u32) -> ScopeViolation {
    ScopeViolation::Function(*expected, *found)
}

impl fmt::Display for ScopeViolation {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self {
            Self::Binder(Some(expected), found) => write!(
                formatter,
                "domain binder from {found} cannot be used in domain {expected}"
            ),
            Self::Binder(None, found) => write!(
                formatter,
                "domain binder from {found} escaped its structured owner"
            ),
            Self::Function(Some(expected), found) => write!(
                formatter,
                "parameter from function {found} cannot be used in function {expected}"
            ),
            Self::Function(None, found) => write!(
                formatter,
                "parameter from function {found} escaped its function owner"
            ),
        }
    }
}

impl DaeConstructionError {
    /// Source owner for construction failures that arise from a semantic add.
    ///
    /// Schema-version and malformed-column failures are wire-container errors.
    /// Reusing an already-consumed empty topology capability is also source-free:
    /// there is no semantic owner from which an honest span could be obtained.
    pub fn source_span(&self) -> Option<Span> {
        match self {
            Self::MissingProvenance { attempted_span, .. } => *attempted_span,
            Self::UnknownSource { span }
            | Self::InvalidSourceRange { span, .. }
            | Self::InvalidEffectiveTypeId { span, .. }
            | Self::InvalidDomain { span, .. }
            | Self::InvalidClockLattice { span, .. }
            | Self::MissingPreviousClockOwner { span }
            | Self::InvalidClockedOperand { span, .. }
            | Self::InvalidExpressionForm { span }
            | Self::UnsupportedStructuredEvent { span }
            | Self::UnsupportedNestedArmDelay { span }
            | Self::UnsupportedAssertionLevel { span }
            | Self::MissingClockDomainOwner { span }
            | Self::CapacityExceeded { span, .. }
            | Self::UnknownId { span, .. }
            | Self::TypeMismatch { span, .. }
            | Self::ConflictingPredefinedString { span, .. }
            | Self::MissingPredefinedString { span }
            | Self::InvalidStringConversionSource { span, .. }
            | Self::InvalidSignificantDigitsSource { span, .. }
            | Self::InvalidStringFormatSource { span, .. }
            | Self::ShapeMismatch { span }
            | Self::MissingFunctionCallCertificate { span, .. }
            | Self::MissingHistoryOperatorCertificate { span, .. }
            | Self::InvalidCallProjectionOwner { span }
            | Self::InvalidEventInvocation { span }
            | Self::DuplicateRuntimeQuotientOwner { span, .. }
            | Self::InvalidQuotientReplayStage { span, .. }
            | Self::UnconsumedQuotientReplay { span }
            | Self::ExpectedScalar { span }
            | Self::ExpectedNumeric { span, .. }
            | Self::ExpectedPrimitiveRelation { span }
            | Self::InvalidArity { span, .. }
            | Self::EmptyArray { span }
            | Self::ZeroRangeStep { span }
            | Self::InvalidRangeBound { span }
            | Self::RangeExtentOverflow { span }
            | Self::InvalidArrayExtent { span }
            | Self::InvalidPositiveParameter { span }
            | Self::InvalidDynamicTimeEventDeadline { span }
            | Self::NonStaticDiscontinuity { span, .. }
            | Self::UndefinedBuiltinDomain { span, .. }
            | Self::InvalidSubscript { span }
            | Self::InvalidEnumerationOrdinal { span, .. }
            | Self::InvalidBinderScope { span, .. }
            | Self::InvalidFunctionScope { span, .. }
            | Self::InvalidModelActivationScope { span }
            | Self::InvalidFunctionValueRead { span, .. }
            | Self::InvalidAssignedStatePass { span }
            | Self::InvalidFunctionCoordinate { span, .. }
            | Self::InvalidFunctionDependency { span, .. }
            | Self::InvalidFunctionDerivative { span, .. }
            | Self::InvalidRecursiveFunctionGroup { span }
            | Self::InvalidVariableRole { span, .. }
            | Self::InvalidInitialParameter { span, .. }
            | Self::InvalidEvaluableParameter { span, .. }
            | Self::InvalidDeclaredCausality { span, .. }
            | Self::InvalidVariableType { span, .. }
            | Self::DuplicateDefinition { span, .. }
            | Self::DuplicateKey { span, .. }
            | Self::MissingClockOwnership { span, .. }
            | Self::InvalidDiscreteTopologyPlan { span, .. }
            | Self::InvalidDiscreteRealAssignment { span }
            | Self::InvalidDiscreteTargetOrder { span, .. }
            | Self::InvalidDiscreteElementSelection { span, .. }
            | Self::EmptyDiscreteValueOwner { span }
            | Self::EmptyModelEventTransaction { span }
            | Self::UndeclaredModelEventTarget { span, .. }
            | Self::IncompleteModelEventTransaction { span }
            | Self::MissingAlgorithmBlockValue { span, .. }
            | Self::UnresolvedAlgorithmHoldTarget { span, .. }
            | Self::UnsupportedLaterWhenAction { span }
            | Self::InvalidDiscreteBranchSet { span }
            | Self::InvalidObservedDiscreteOwner { span }
            | Self::UnorderedSimultaneousStatements { span }
            | Self::UnissuedDiscreteDependency { span, .. }
            | Self::InvalidExternalSymbol { span, .. }
            | Self::InvalidExternalLinkage { span }
            | Self::InvalidExternalResultEnumeration { span }
            | Self::IllegalImpureCallContext { span, .. }
            | Self::IncompleteDefinition { span, .. } => Some(*span),
            Self::ConflictingClockOwnership { attempted, .. } => Some(attempted.span()),
            Self::ConflictingEffectiveType { attempted, .. } => Some(attempted.span()),
            Self::DuplicateTopology { span, .. } => *span,
            Self::ConflictingPredefinedStringRegistration { .. }
            | Self::InvalidExternalTableMetadata { .. }
            | Self::InvalidSchemaVersion { .. }
            | Self::MalformedWire { .. } => None,
        }
    }
}

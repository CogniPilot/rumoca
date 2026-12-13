//! Source diagnostics for checked typed program execution.

use rumoca_core::Span;
use rumoca_ir_solve::{SolveFiniteCheck, SolvePureCallOwnerId};

use super::TypedAssertionFailure;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TypedProgramEvalError {
    NonFinite {
        check: SolveFiniteCheck,
        element: usize,
        provenance: Span,
    },
    AssertionFailed {
        failure: TypedAssertionFailure,
    },
    UnknownOwner {
        owner: SolvePureCallOwnerId,
    },
    /// A block lifecycle method could not run or complete as a whole: the
    /// caller's state does not bind the block's slots, or the method stopped
    /// on an assertion. It concerns the block, not one source construct.
    InvalidBlockMethod {
        operation: &'static str,
    },
    InvalidArgument {
        index: usize,
        provenance: Span,
    },
    InvalidCheckedProgram {
        operation: &'static str,
        provenance: Span,
    },
    IntegerArithmetic {
        operation: &'static str,
        provenance: Span,
    },
    InvalidIntegerConversion {
        provenance: Span,
    },
    TensorIndexOutOfBounds {
        axis: usize,
        index: i64,
        extent: u32,
        provenance: Span,
    },
    TensorExtents {
        error: rumoca_core::ExtentError,
        provenance: Span,
    },
    TensorAxisOutOfBounds {
        axis: i64,
        rank: usize,
        provenance: Span,
    },
    TensorAllocation {
        elements: usize,
        provenance: Span,
    },
    LinearSolve {
        reason: String,
        provenance: Span,
    },
    /// A SPEC_0040 DAE-C30 native body reported its foreign error.
    NativeBody {
        reason: String,
        provenance: Span,
    },
    /// A SOLVE-C62 recursive call would exceed its group's declared depth
    /// limit; `provenance` is that call.
    RecursionDepthExceeded {
        limit: u32,
        provenance: Span,
    },
}

impl TypedProgramEvalError {
    #[must_use]
    pub const fn source_span(&self) -> Option<Span> {
        match self {
            Self::UnknownOwner { .. } | Self::InvalidBlockMethod { .. } => None,
            Self::AssertionFailed { failure } => Some(failure.source_span()),
            Self::NonFinite { provenance, .. }
            | Self::InvalidArgument { provenance, .. }
            | Self::InvalidCheckedProgram { provenance, .. }
            | Self::IntegerArithmetic { provenance, .. }
            | Self::InvalidIntegerConversion { provenance }
            | Self::TensorIndexOutOfBounds { provenance, .. }
            | Self::TensorExtents { provenance, .. }
            | Self::TensorAxisOutOfBounds { provenance, .. }
            | Self::TensorAllocation { provenance, .. }
            | Self::LinearSolve { provenance, .. }
            | Self::NativeBody { provenance, .. }
            | Self::RecursionDepthExceeded { provenance, .. } => Some(*provenance),
        }
    }
}

impl std::fmt::Display for TypedProgramEvalError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NonFinite { check, element, .. } => {
                write!(formatter, "nonfinite {check:?} element {element}")
            }
            Self::AssertionFailed { .. } => formatter.write_str("source function assertion failed"),
            Self::LinearSolve { reason, .. } => {
                write!(formatter, "tensor linear solve failed: {reason}")
            }
            Self::NativeBody { reason, .. } => write!(formatter, "native body failed: {reason}"),
            Self::RecursionDepthExceeded { limit, .. } => write!(
                formatter,
                "recursive call exceeds the execution profile's depth limit of {limit} active invocations"
            ),
            Self::UnknownOwner { owner } => {
                write!(formatter, "unknown pure-call owner {}", owner.index())
            }
            Self::InvalidBlockMethod { operation } => {
                write!(formatter, "invalid algorithm block method: {operation}")
            }
            Self::InvalidArgument { index, .. } => {
                write!(
                    formatter,
                    "pure-call argument {index} does not match its interface"
                )
            }
            Self::InvalidCheckedProgram { operation, .. } => {
                write!(formatter, "checked typed program failed during {operation}")
            }
            Self::IntegerArithmetic { operation, .. } => {
                write!(
                    formatter,
                    "Integer {operation} left the checked target domain"
                )
            }
            Self::InvalidIntegerConversion { .. } => {
                formatter.write_str("Real-to-Integer conversion left the checked target domain")
            }
            Self::TensorIndexOutOfBounds {
                axis,
                index,
                extent,
                ..
            } => write!(
                formatter,
                "tensor index {index} is outside axis {axis} with extent {extent}"
            ),
            Self::TensorExtents { error, .. } => error.fmt(formatter),
            Self::TensorAxisOutOfBounds { axis, rank, .. } => {
                write!(formatter, "tensor dimension {axis} is outside rank {rank}")
            }
            Self::TensorAllocation { elements, .. } => {
                write!(formatter, "cannot allocate tensor with {elements} elements")
            }
        }
    }
}

impl std::error::Error for TypedProgramEvalError {}

impl From<TypedProgramEvalError> for crate::EvalSolveError {
    fn from(error: TypedProgramEvalError) -> Self {
        match error {
            TypedProgramEvalError::TensorIndexOutOfBounds {
                axis,
                index,
                extent,
                provenance,
            } => Self::TensorIndexOutOfBounds {
                axis,
                index,
                extent,
                span: Some(provenance),
            },
            error => Self::InvalidRow {
                message: error.to_string(),
                span: error.source_span(),
            },
        }
    }
}

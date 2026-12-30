use rumoca_core::{Diagnostic, PhaseError, PrimaryLabel, Span};

/// A failure to lower checked DAE semantics into a computable Solve program.
#[derive(Debug, Clone)]
pub enum LowerError {
    Unsupported {
        reason: String,
        span: Span,
    },
    NonComputable {
        reason: String,
        span: Span,
    },
    Structural {
        reason: String,
        span: Option<Span>,
    },
    ContractViolation {
        reason: String,
        span: Span,
    },
    /// A lowering resource budget would be exceeded; the allocation was refused
    /// before it was attempted.
    BudgetExceeded {
        reason: String,
        span: Span,
    },
    /// Span-free: the violated whole-program contract has no single honest source owner.
    UnspannedContractViolation {
        reason: String,
    },
    /// The root class is declared `partial` (MLS §4.6): it compiles, but it is
    /// not a simulation model, so it is refused before any lowering work, at
    /// the span of the class name when the source records one.
    PartialRoot {
        span: Option<Span>,
    },
}

impl LowerError {
    pub(crate) fn unsupported(reason: impl Into<String>, span: Span) -> Self {
        Self::Unsupported {
            reason: reason.into(),
            span,
        }
    }

    /// Enclosing computations may explain their failures, but cannot take
    /// ownership of a refused source feature or move its diagnostic.
    pub(crate) fn computation_context(mut self, context: impl std::fmt::Display) -> Self {
        match &mut self {
            Self::NonComputable { reason, .. }
            | Self::ContractViolation { reason, .. }
            | Self::UnspannedContractViolation { reason } => {
                *reason = format!("{context}: {reason}");
            }
            Self::Unsupported { .. }
            | Self::BudgetExceeded { .. }
            | Self::PartialRoot { .. }
            | Self::Structural { .. } => {}
        }
        self
    }

    pub(crate) fn non_computable(reason: impl Into<String>, span: Span) -> Self {
        Self::NonComputable {
            reason: reason.into(),
            span,
        }
    }

    pub(crate) fn unspanned_non_computable(reason: impl Into<String>) -> Self {
        Self::UnspannedContractViolation {
            reason: reason.into(),
        }
    }

    /// A structural failure of state selection, at its source span.
    pub(crate) fn structural(error: rumoca_phase_structural::StructuralError) -> Self {
        Self::Structural {
            reason: error.to_string(),
            span: error.source_span(),
        }
    }

    pub(crate) fn budget_exceeded(reason: impl Into<String>, span: Span) -> Self {
        Self::BudgetExceeded {
            reason: reason.into(),
            span,
        }
    }

    pub(crate) fn contract(reason: impl Into<String>, span: Span) -> Self {
        if span.is_dummy() {
            return Self::UnspannedContractViolation {
                reason: reason.into(),
            };
        }
        Self::ContractViolation {
            reason: reason.into(),
            span,
        }
    }

    #[must_use]
    pub const fn code(&self) -> &'static str {
        use crate::diagnostic_codes as codes;
        match self {
            Self::Unsupported { .. } => codes::EL001_UNSUPPORTED_EXPRESSION,
            Self::NonComputable { .. } => codes::EL005_INVALID_SOLVE_CONTRACT,
            Self::BudgetExceeded { .. } => codes::EL006_SOLVE_RESOURCE_BUDGET,
            Self::PartialRoot { .. } => codes::EL008_PARTIAL_ROOT_CLASS,
            Self::Structural { .. }
            | Self::ContractViolation { .. }
            | Self::UnspannedContractViolation { .. } => codes::EL005_INVALID_SOLVE_CONTRACT,
        }
    }

    #[must_use]
    pub fn source_span(&self) -> Option<Span> {
        match self {
            Self::Unsupported { span, .. }
            | Self::NonComputable { span, .. }
            | Self::ContractViolation { span, .. }
            | Self::BudgetExceeded { span, .. }
                if !span.is_dummy() =>
            {
                Some(*span)
            }
            Self::Structural { span, .. } | Self::PartialRoot { span } => *span,
            Self::Unsupported { .. }
            | Self::NonComputable { .. }
            | Self::ContractViolation { .. }
            | Self::BudgetExceeded { .. }
            | Self::UnspannedContractViolation { .. } => None,
        }
    }
}

impl std::fmt::Display for LowerError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unsupported { reason, .. } => {
                write!(formatter, "unsupported checked DAE semantics: {reason}")
            }
            Self::NonComputable { reason, .. } => {
                write!(formatter, "DAE system is not computable: {reason}")
            }
            Self::Structural { reason, .. } => {
                write!(formatter, "DAE structural proof failed: {reason}")
            }
            Self::BudgetExceeded { reason, .. } => {
                write!(formatter, "Solve lowering budget exceeded: {reason}")
            }
            Self::ContractViolation { reason, .. }
            | Self::UnspannedContractViolation { reason } => {
                write!(formatter, "invalid Solve IR contract: {reason}")
            }
            Self::PartialRoot { .. } => write!(
                formatter,
                "the root class is declared partial, so it cannot be the simulation model (MLS §4.6); simulate a non-partial class that extends it"
            ),
        }
    }
}

impl std::error::Error for LowerError {}

impl From<rumoca_eval_solve::ad::SolveDerivationError> for LowerError {
    fn from(error: rumoca_eval_solve::ad::SolveDerivationError) -> Self {
        use rumoca_eval_solve::ad::SolveDerivationError;
        match error {
            SolveDerivationError::ContractViolation { reason, span } => {
                Self::ContractViolation { reason, span }
            }
            SolveDerivationError::UnspannedContractViolation { reason } => {
                Self::UnspannedContractViolation { reason }
            }
        }
    }
}

impl PhaseError for LowerError {
    fn to_diagnostic(&self) -> Diagnostic {
        match self.source_span() {
            Some(span) => Diagnostic::error(
                self.code(),
                self.to_string(),
                PrimaryLabel::new(span).with_message("Solve lowering failed here"),
            ),
            None => Diagnostic::global_error(self.code(), self.to_string()),
        }
    }
}

impl From<rumoca_ir_solve::SolveProblemShapeContractError> for LowerError {
    fn from(error: rumoca_ir_solve::SolveProblemShapeContractError) -> Self {
        let reason = error.to_string();
        match error.source_span() {
            Some(span) => Self::contract(reason, span),
            None => Self::UnspannedContractViolation { reason },
        }
    }
}

impl From<rumoca_eval_solve::EvalSolveError> for LowerError {
    fn from(error: rumoca_eval_solve::EvalSolveError) -> Self {
        match error.source_span() {
            Some(span) => Self::contract(error.to_string(), span),
            None => Self::unspanned_non_computable(error.to_string()),
        }
    }
}

impl From<rumoca_eval_solve::ScalarizeError> for LowerError {
    fn from(error: rumoca_eval_solve::ScalarizeError) -> Self {
        let reason = error.to_string();
        match error.source_span() {
            Some(span) => Self::contract(reason, span),
            None => Self::UnspannedContractViolation { reason },
        }
    }
}

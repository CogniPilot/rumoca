//! The error surfaced by every solve-lowering / simulation entry point, with
//! the diagnostic metadata (code, label, span) the CLI renders.
//!
//! Error codes: `EX0xx` for the simulation runtime (per SPEC_0008 "Error Code
//! Ranges"). Solve-lowering failures keep the code of the phase that produced
//! them (`EL0xx` from `rumoca-phase-solve`, `ES0xx` from
//! `rumoca-phase-structural`) rather than being relabeled here — a code
//! identifies the defect, not the reporting surface.

/// The numeric solver reported a failure while integrating.
pub(crate) const EX001_SOLVER_FAILURE: &str = "EX001";
/// Preparing the lowered model for execution failed (scalarization of runtime
/// vectors, prepared-value refresh, and similar pre-integration work).
pub(crate) const EX002_RUNTIME_PREPARATION: &str = "EX002";
/// A requested parameter/start override was rejected.
pub(crate) const EX003_INVALID_OVERRIDE: &str = "EX003";

/// A session controller declared a protocol version this build does not speak.
pub const EX010_SESSION_PROTOCOL_VERSION: &str = "EX010";
/// A session command line was not a valid command (not JSON, not UTF-8, an
/// unknown command, or longer than the line bound).
pub const EX011_SESSION_MALFORMED_COMMAND: &str = "EX011";
/// A session command carried an argument outside its domain.
pub const EX012_SESSION_INVALID_ARGUMENT: &str = "EX012";

#[derive(Debug)]
pub enum SimulationDiagnosticError {
    SolveLowering(rumoca_phase_solve::LowerError),
    Solver(String),
    /// Retain the actual ME/numerical cause and its stage across the facade.
    #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
    Simulation(crate::SimError),
    /// Explicit backend options are rejected before model or cache work.
    BackendOptions(rumoca_solver::BackendOptionsError),
    RuntimePreparation {
        message: String,
        span: Option<rumoca_core::Span>,
    },
    /// A requested parameter/start override could not be applied correctly
    /// (unknown name, structural/folded/depended-upon parameter, or a
    /// non-integral discrete value). Rejected rather than silently dropped.
    InvalidOverride {
        message: String,
    },
}

impl SimulationDiagnosticError {
    /// Keep a typed runtime cause intact. Earlier failures carry their phase
    /// code into the CLI message and their stage into failure classification.
    #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
    pub(crate) fn into_sim_error(self) -> crate::SimError {
        use crate::{SimError, SimFailureStage};
        let stage = match self {
            Self::Simulation(error) => return error,
            Self::BackendOptions(error) => return error.into(),
            Self::SolveLowering(_) if self.is_structural() => SimFailureStage::StructuralAnalysis,
            Self::SolveLowering(_) | Self::InvalidOverride { .. } => SimFailureStage::SolveLowering,
            Self::RuntimePreparation { .. } => SimFailureStage::BackendBuild,
            Self::Solver(_) => SimFailureStage::Integration,
        };
        SimError::SolveIr(format!("[{}] {self}", self.diagnostic_code())).at_stage(stage)
    }

    /// Stable diagnostic code (SPEC_0008).
    ///
    /// Solve-lowering failures delegate, so a lowering defect keeps one code
    /// from the phase that raised it all the way to the CLI and the LSP.
    #[must_use]
    pub fn diagnostic_code(&self) -> &'static str {
        match self {
            Self::SolveLowering(error) => error.code(),
            Self::Solver(_) => EX001_SOLVER_FAILURE,
            Self::BackendOptions(_) => EX002_RUNTIME_PREPARATION,
            #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
            Self::Simulation(_) => EX001_SOLVER_FAILURE,
            Self::RuntimePreparation { .. } => EX002_RUNTIME_PREPARATION,
            Self::InvalidOverride { .. } => EX003_INVALID_OVERRIDE,
        }
    }

    pub fn diagnostic_label(&self) -> String {
        match self {
            Self::SolveLowering(_) => "Solve lowering failed here".to_string(),
            #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
            Self::Simulation(_) => "simulation failure originates here".to_string(),
            Self::Solver(_) | Self::BackendOptions(_) | Self::RuntimePreparation { .. } => {
                "simulation failure originates here".to_string()
            }
            Self::InvalidOverride { .. } => "override originates here".to_string(),
        }
    }

    /// True when the diagnostic came from structural analysis of the lowered
    /// system (index reduction, matching, tearing) rather than from expression
    /// lowering.
    ///
    /// Read off the `LowerError` *variant*, so a consumer never has to
    /// recognise a structural rejection by the wording of its message.
    #[must_use]
    pub fn is_structural(&self) -> bool {
        matches!(
            self,
            Self::SolveLowering(rumoca_phase_solve::LowerError::Structural { .. })
        )
    }

    pub fn source_span(&self) -> Option<rumoca_core::Span> {
        match self {
            Self::SolveLowering(error) => error.source_span(),
            Self::Solver(_) | Self::BackendOptions(_) | Self::InvalidOverride { .. } => None,
            #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
            Self::Simulation(_) => None,
            Self::RuntimePreparation { span, .. } => *span,
        }
    }

    /// This failure as a source diagnostic labelled at its span, as the CLI's
    /// `sim` and `sim --config` render it, or `None` when the failure has no
    /// source location.
    #[must_use]
    pub fn source_diagnostic(&self, message: impl Into<String>) -> Option<rumoca_core::Diagnostic> {
        let span = self.source_span()?;
        Some(rumoca_core::Diagnostic::error(
            self.diagnostic_code(),
            message.into(),
            rumoca_core::PrimaryLabel::new(span).with_message(self.diagnostic_label()),
        ))
    }
}

impl std::fmt::Display for SimulationDiagnosticError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::SolveLowering(error) => write!(f, "{error}"),
            Self::Solver(error) => write!(f, "{error}"),
            Self::BackendOptions(error) => std::fmt::Display::fmt(error, f),
            #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
            Self::Simulation(error) => std::fmt::Display::fmt(error, f),
            Self::RuntimePreparation { message, .. } => write!(f, "{message}"),
            Self::InvalidOverride { message } => write!(f, "{message}"),
        }
    }
}

impl std::error::Error for SimulationDiagnosticError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::SolveLowering(error) => Some(error),
            Self::BackendOptions(error) => Some(error),
            #[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
            Self::Simulation(error) => Some(error),
            _ => None,
        }
    }
}

#[cfg(any(feature = "solver-bdf", feature = "solver-rk45"))]
impl From<crate::SimError> for SimulationDiagnosticError {
    fn from(error: crate::SimError) -> Self {
        match error {
            crate::SimError::BackendOptions(error) => Self::BackendOptions(error),
            error => Self::Simulation(error),
        }
    }
}

impl From<rumoca_solver::BackendOptionsError> for SimulationDiagnosticError {
    fn from(error: rumoca_solver::BackendOptionsError) -> Self {
        Self::BackendOptions(error)
    }
}

impl From<rumoca_eval_solve::EvalSolveError> for SimulationDiagnosticError {
    fn from(value: rumoca_eval_solve::EvalSolveError) -> Self {
        Self::RuntimePreparation {
            message: value.to_string(),
            span: value.source_span(),
        }
    }
}

impl From<rumoca_solver::RuntimeSolveError> for SimulationDiagnosticError {
    fn from(value: rumoca_solver::RuntimeSolveError) -> Self {
        Self::Solver(value.to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_runtime_row_failure_is_a_solver_failure() {
        let error =
            SimulationDiagnosticError::from(rumoca_solver::RuntimeSolveError::UnsupportedModel {
                reason: "a row cannot be evaluated".to_string(),
            });
        assert_eq!(error.diagnostic_code(), EX001_SOLVER_FAILURE);
        assert!(error.to_string().contains("a row cannot be evaluated"));
    }
}

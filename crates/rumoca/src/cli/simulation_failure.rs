//! A simulation failure as the CLI reports it: kept typed, with the source map
//! of the model it came from, so it renders like a compile failure.

use rumoca_core::SourceMap;

/// Render a typed simulation failure for the CLI, keeping the SPEC_0008 code
/// (`EL0xx` / `ES0xx` / `EX0xx`) the error already carries in the same
/// `[CODE] message` form the compile paths print, and its source span with the
/// map it resolves in, so the binary shows where. Flattening the error with
/// `anyhow::Error::msg` drops both, leaving a CLI user with no triage handle
/// and no location for a defect the LSP reports at its source.
///
/// Shared with the value-returning `sim` entry point (`cli::value`) and with
/// the `--inspect` dumps in [`crate::sim_inspect`], so every surface renders
/// one identity for the same failure.
pub(crate) fn simulation_failure_error(
    error: rumoca_sim::SimulationDiagnosticError,
    source_map: Option<&SourceMap>,
) -> anyhow::Error {
    anyhow::Error::new(SimulationFailure {
        error,
        source_map: source_map.cloned(),
    })
}

/// A simulation failure kept typed, with the source map of the model it came
/// from, so the binary renders it as a compile failure is rendered:
/// `[CODE] message` over the labelled source line and its `file:line:col`.
/// As text, and whenever it has no span or no source map, it is
/// `[CODE] message`.
#[derive(Debug)]
pub struct SimulationFailure {
    error: rumoca_sim::SimulationDiagnosticError,
    source_map: Option<SourceMap>,
}

impl SimulationFailure {
    /// The failure in the form [`super::build_compile_failure_report`] renders, with
    /// the map it resolves in, when both its span and the map are known. Its
    /// anchor is the diagnostic's first label; a diagnostic without one is not
    /// located, and renders as text.
    pub fn located(&self) -> Option<(rumoca_compile::compile::ModelFailureDiagnostic, &SourceMap)> {
        let source_map = self.source_map.as_ref()?;
        let diagnostic = self.error.source_diagnostic(self.error.to_string())?;
        let mut labels = diagnostic.labels.into_iter();
        let anchor = rumoca_compile::compile::FailureAnchor::At(labels.next()?);
        let failure = rumoca_compile::compile::ModelFailureDiagnostic {
            model_name: String::new(),
            phase: None,
            error_code: diagnostic.code,
            error: diagnostic.message,
            anchor,
            secondary_labels: labels.collect(),
            notes: diagnostic.notes,
        };
        Some((failure, source_map))
    }
}

impl std::fmt::Display for SimulationFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "[{}] {}", self.error.diagnostic_code(), self.error)
    }
}

impl std::error::Error for SimulationFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        Some(&self.error)
    }
}

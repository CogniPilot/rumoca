//! The warnings a compile carries past the phase that establishes them.

use super::*;

/// The inners a compile synthesized for outers without a matching inner
/// (MLS 3.7 §5.4), with the authored missingInnerMessage of each inner
/// class. Instantiation establishes them, and they travel on every later
/// outcome, so a failure they explain reports them (WI013).
#[derive(Debug, Clone, Default)]
pub(super) struct SynthesizedInners {
    pub(super) names: Vec<String>,
    pub(super) messages: Vec<String>,
}

impl SynthesizedInners {
    pub(super) fn of(overlay: &ast::InstanceOverlay) -> Self {
        Self {
            names: overlay.synthesized_inners.clone(),
            messages: overlay.synthesized_inner_messages.clone(),
        }
    }
}

/// The warnings a successful strict compile already established, kept so the
/// model's Save diagnostics can report them without instantiating, flattening
/// and building the DAE a second time: the synthesized inners of its typed
/// overlay and the structural selections of its DAE artifact.
#[derive(Debug, Clone)]
pub(super) struct StrictCompileWarnings {
    pub(super) synthesized_inners: Vec<String>,
    pub(super) synthesized_inner_messages: Vec<String>,
    pub(super) structural_selections: Vec<rumoca_phase_dae::StructuralSelection>,
    pub(super) unevaluated_calls: Vec<rumoca_phase_dae::UnevaluatedCallEquation>,
    pub(super) package_constant_ambiguities: Vec<rumoca_ir_flat::PackageConstantAmbiguity>,
    pub(super) ignored_call_equations: Vec<rumoca_ir_flat::IgnoredCallEquation>,
}

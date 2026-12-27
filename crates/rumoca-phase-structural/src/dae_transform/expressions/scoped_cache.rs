//! Reuse proved expressions within one reconstruction and exact substitution.

use rustc_hash::FxHashMap as HashMap;

use rumoca_ir_dae as dae;

use super::super::differentiation::Derivative;
use super::ExpressionRebuilder;

#[derive(PartialEq, Eq, Hash)]
pub(in crate::dae_transform) struct ScopedReconstructionKey<'source> {
    expression: dae::ExprId<'source>,
    model_arm: Option<u32>,
    calls: Vec<dae::ExprId<'source>>,
    order: u8,
    state_only: bool,
    formal_derivatives: bool,
    smooth_certificate: Option<u8>,
    derivative_anchors: super::super::equalities::DerivativeAnchors,
    substitute_demoted: bool,
    provenance: dae::DaeProvenance,
}

/// Lookup only: entries never determine reconstruction order or escape the
/// finalized source/target construction that owns their branded identities.
#[derive(Default)]
pub(in crate::dae_transform) struct ScopedReconstructionCache<'source, 'target> {
    pub(in crate::dae_transform) model_values:
        HashMap<ScopedReconstructionKey<'source>, dae::ExprId<'target>>,
    pub(in crate::dae_transform) derivatives:
        HashMap<ScopedReconstructionKey<'source>, Derivative<'target>>,
    pub(in crate::dae_transform) materialized:
        HashMap<ScopedReconstructionKey<'source>, dae::ExprId<'target>>,
    pub(in crate::dae_transform) instantiated:
        HashMap<ScopedReconstructionKey<'source>, dae::ExprId<'target>>,
    pub(in crate::dae_transform) coefficients:
        HashMap<(ScopedReconstructionKey<'source>, Option<u32>, bool), Derivative<'target>>,
}

impl<'source, 'borrow, 'storage, 'target> ExpressionRebuilder<'source, 'borrow, 'storage, 'target> {
    pub(in crate::dae_transform) fn scoped_reconstruction_key(
        &self,
        expression: dae::ExprId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> ScopedReconstructionKey<'source> {
        ScopedReconstructionKey {
            expression,
            model_arm: self.target.model_arm_context().map(|arm| arm.index()),
            calls: self.function_context.call_path().collect(),
            order,
            state_only: self.state_only_derivative,
            formal_derivatives: self.formal_products.is_some(),
            smooth_certificate: self.smooth_certificate,
            derivative_anchors: self.derivative_anchors,
            substitute_demoted: self.substitute_demoted_value,
            provenance,
        }
    }
}

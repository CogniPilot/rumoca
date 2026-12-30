//! Continuous source rows shared by state demotion, loop closure and index reduction.

use rumoca_ir_dae as dae;

use super::{
    DifferentiationFacts, HolonomicConstraint, HolonomicDifferentiationProof, HolonomicProofBatch,
    causal_definition, holonomic_differentiation_proofs, prove_algebraic_lift_differentiation,
};

pub(super) struct Row<'dae> {
    owner_ordinal: usize,
    body_ordinal: Option<usize>,
    pub(super) residual: dae::ExprId<'dae>,
    pub(super) owner: dae::DaeProvenance,
}

impl Row<'_> {
    fn constraint(
        &self,
        proof: HolonomicDifferentiationProof,
        lifted_algebraic: Option<u32>,
    ) -> HolonomicConstraint {
        HolonomicConstraint {
            owner_ordinal: self.owner_ordinal,
            body_ordinal: self.body_ordinal,
            residual: self.residual.index(),
            owner: self.owner,
            proof,
            lifted_algebraic,
        }
    }
}

pub(super) fn continuous_rows(view: dae::DaeView<'_>) -> impl Iterator<Item = Row<'_>> {
    view.continuous_owners()
        .enumerate()
        .flat_map(|(owner_ordinal, owner)| {
            let (scalar, family) = match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => (
                    Some(Row {
                        owner_ordinal,
                        body_ordinal: None,
                        residual: equation.residual(),
                        owner: equation.provenance(),
                    }),
                    None,
                ),
                dae::ContinuousOwnerView::Structured { family, .. }
                    if family.scalar_view()
                        == rumoca_core::ComprehensionScalarView::RowMajorProjection =>
                {
                    (None, Some(family))
                }
                dae::ContinuousOwnerView::Structured { .. } => (None, None),
            };
            scalar
                .into_iter()
                .chain(family.into_iter().flat_map(move |family| {
                    family
                        .bodies()
                        .iter()
                        .enumerate()
                        .map(move |(body, residual)| Row {
                            owner_ordinal,
                            body_ordinal: Some(body),
                            residual,
                            owner: family.provenance(),
                        })
                }))
        })
}

/// A lifted definition always closes at first order. Only ordinary proofs
/// on owners without a direct definition can witness a redundant closure.
pub(in crate::dae_transform) fn has_redundant_loop_closure(
    view: dae::DaeView<'_>,
    facts: &DifferentiationFacts,
    defining: &rustc_hash::FxHashSet<dae::DaeProvenance>,
) -> bool {
    let mut batch = HolonomicProofBatch::new(facts, view.expression_count());
    continuous_rows(view).any(|row| {
        !defining.contains(&row.owner)
            && holonomic_differentiation_proofs(view, &mut batch, row.residual)
                .iter()
                .any(|proof| proof.maximum_order == 2)
    })
}

/// An ordinary proof belongs to its residual. A lift belongs to a specific
/// algebraic, so the pass can check its eligibility before following any of
/// the equations that would materialize its value.
pub(in crate::dae_transform) fn index_reduction_candidates(
    view: dae::DaeView<'_>,
    facts: &DifferentiationFacts,
    admit_lift: impl Fn(u32) -> bool,
) -> Vec<HolonomicConstraint> {
    let mut batch = HolonomicProofBatch::new(facts, view.expression_count());
    let mut candidates = Vec::new();
    for row in continuous_rows(view) {
        for proof in holonomic_differentiation_proofs(view, &mut batch, row.residual) {
            candidates.push(row.constraint(proof, None));
        }
        if let Some((algebraic, definition)) = causal_definition(view, facts, row.residual)
            && admit_lift(algebraic.index())
            && let Some(proof) = prove_algebraic_lift_differentiation(
                view,
                &mut batch,
                definition,
                (row.residual.index(), algebraic.index()),
            )
        {
            candidates.push(row.constraint(proof, Some(algebraic.index())));
        }
    }
    candidates
}

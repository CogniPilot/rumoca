//! Checked reconstruction of changed roles and derivative inputs.

use rumoca_ir_dae as dae;

use super::{
    DifferentiationFacts, PreparedRebuild, RebuildRequest, RebuiltOwnerIdentities,
    construct_replay, construction_failure, define_variables, prepare_rebuild,
    rebuild_semantic_owners,
};
use crate::StructuralError;

pub(in super::super) fn rebuild_inert_states(
    model: &dae::Dae,
    inert: &[u32],
) -> Result<dae::Dae, StructuralError> {
    rebuild_redeclared(
        model,
        RebuildRequest {
            inert_states: inert,
            source_functions_only: true,
            ..Default::default()
        },
    )
}

/// Rebuild `model` with the variables `request` redeclares or adds, and every
/// owner replayed as it is.
pub(super) fn rebuild_redeclared(
    model: &dae::Dae,
    request: RebuildRequest<'_>,
) -> Result<dae::Dae, StructuralError> {
    model.inspect(|view| {
        let facts = DifferentiationFacts::collect(view);
        replay(model, view, &facts, request)
    })
}

pub(in super::super) fn rebuild_equal_states(
    source: &super::ReductionSource<'_>,
    batch: &super::super::equal_states::EqualStates,
) -> Result<dae::Dae, StructuralError> {
    source.inspect(|view, facts| {
        replay(
            source.model(),
            view,
            facts,
            RebuildRequest {
                equal_states: batch.definitions(),
                source_functions_only: true,
                ..Default::default()
            },
        )
    })
}

fn replay(
    model: &dae::Dae,
    source: dae::DaeView<'_>,
    facts: &DifferentiationFacts,
    request: RebuildRequest<'_>,
) -> Result<dae::Dae, StructuralError> {
    construct_replay(model, |target| {
        prepare_rebuild(source, target, facts, request, |prepared| {
            let PreparedRebuild {
                context,
                target,
                variables,
                expressions,
                quotients,
                ..
            } = prepared;
            define_variables(source, target, &expressions, variables)?;
            rebuild_semantic_owners(
                source,
                target,
                &expressions,
                RebuiltOwnerIdentities {
                    variables,
                    domains: context.domains,
                    conditions: context.conditions,
                    clocks: context.clocks,
                },
                &[],
                quotients,
            )
        })
    })
    .map_err(construction_failure)
}

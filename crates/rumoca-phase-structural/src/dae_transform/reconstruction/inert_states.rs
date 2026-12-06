//! One checked reconstruction declaring inert states algebraic (SPEC_0040
//! STRUCT-T04).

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
    model
        .inspect(|source| {
            construct_replay(model, |target| {
                let facts = DifferentiationFacts::collect(source);
                prepare_rebuild(source, target, &facts, request, |prepared| {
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
        })
        .map_err(construction_failure)
}

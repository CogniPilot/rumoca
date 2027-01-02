//! Checked replay for the canonical solver model wire.
//!
//! The wire contains only construction inputs. Executable differentiation and
//! structural artifacts are rebuilt through the same evaluation-owned derivation
//! used by fresh lowering before a [`solve::SolveModel`] is exposed.

use rumoca_ir_solve as solve;
use serde::{Deserialize, Serialize};

/// Current canonical `SolveModel` wire schema.
///
/// The model schema is distinct from `SOLVE_SCHEMA_VERSION`, which versions
/// the nested canonical `SolveProblem`. 6 embeds a pure-call table whose
/// independent invocations write no body (Solve schema 105).
/// 7 carries the activation and shift of each native time table.
pub const SOLVE_MODEL_SCHEMA_VERSION: u16 = 7;

/// Borrowed canonical construction inputs for one solver model.
///
/// Derived executable, differentiation, mass-matrix, and structural artifacts
/// are deliberately absent. Checked replay regenerates them through the
/// evaluation owner's sole derivation path.
#[derive(Debug, Serialize)]
pub struct SolveModelWireRef<'model> {
    schema_version: u16,
    pure_calls: solve::SolvePureCallTableWire,
    problem: &'model solve::SolveProblem,
    initial_y: &'model solve::SolveInitialValues,
    solver_nominals: &'model [f64],
    parameters: &'model solve::SolveInitialValues,
    external_tables: &'model solve::ExternalTables,
    visible_projection: &'model [solve::VisibleProjectionInput],
}

/// Borrow the canonical, artifact-free wire view of a constructed model.
///
/// The current canonical problem is explicit and therefore replays an identity
/// mass matrix. A caller-selected non-identity artifact fails closed instead
/// of being omitted and silently changing the replayed equations.
pub fn solve_model_wire(
    model: &solve::SolveModel,
) -> Result<SolveModelWireRef<'_>, SolveModelWireError> {
    model
        .validate()
        .map_err(|error| SolveModelWireError::Root(error.to_string()))?;
    wire_from_validated_model(model)
}

pub(super) fn retained_solve_model_wire(
    root: &solve::RetainedAssertionRoot,
) -> Result<SolveModelWireRef<'_>, SolveModelWireError> {
    if root.resolved_start_time().is_some() {
        return solve_model_wire(root.model());
    }
    // The original immutable FMI root already passed ValidatedSolveModel.
    wire_from_validated_model(root.model())
}

fn wire_from_validated_model(
    model: &solve::SolveModel,
) -> Result<SolveModelWireRef<'_>, SolveModelWireError> {
    if !matches!(
        model.artifacts.continuous.mass_matrix,
        solve::MassMatrix::Identity
    ) {
        return Err(SolveModelWireError::UnsupportedMassMatrix);
    }
    Ok(SolveModelWireRef {
        schema_version: SOLVE_MODEL_SCHEMA_VERSION,
        pure_calls: model.pure_calls.to_wire(),
        problem: &model.problem,
        initial_y: &model.initial_y,
        solver_nominals: &model.solver_nominals,
        parameters: &model.parameters,
        external_tables: &model.external_tables,
        visible_projection: model.visible_projection.inputs(),
    })
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SolveModelWire {
    schema_version: u16,
    /// Read before `problem`: sites in the problem resolve against it.
    pure_calls: solve::ScopedSolvePureCallTable,
    problem: solve::SolveProblem,
    initial_y: solve::SolveInitialValues,
    solver_nominals: Vec<f64>,
    parameters: solve::SolveInitialValues,
    external_tables: solve::ExternalTables,
    visible_projection: Vec<solve::VisibleProjectionInput>,
}

/// Replay one canonical solver model from an arbitrary Serde input.
///
/// Use this function with `#[serde(deserialize_with = "...")]` for a model
/// nested inside a transport envelope. `SolveModel` itself intentionally does
/// not implement `Deserialize`: only the evaluation owner owns the mechanical artifact
/// derivation needed to construct the executable root.
pub fn deserialize_solve_model<'de, D>(deserializer: D) -> Result<solve::SolveModel, D::Error>
where
    D: serde::Deserializer<'de>,
{
    deserialize_validated_solve_model(deserializer).map(solve::ValidatedSolveModel::into_model)
}

pub(super) fn deserialize_validated_solve_model<'de, D>(
    deserializer: D,
) -> Result<solve::ValidatedSolveModel, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let wire = {
        let _parse = rumoca_core::browser_profile::Span::new("parse_component_model");
        SolveModelWire::deserialize(deserializer)?
    };
    let _replay = rumoca_core::browser_profile::Span::new("checked_solve_replay");
    replay_solve_model(wire).map_err(serde::de::Error::custom)
}

fn replay_solve_model(
    wire: SolveModelWire,
) -> Result<solve::ValidatedSolveModel, SolveModelWireError> {
    let SolveModelWire {
        schema_version,
        pure_calls,
        mut problem,
        initial_y,
        solver_nominals,
        parameters,
        external_tables,
        visible_projection,
    } = wire;
    let pure_calls = pure_calls.into_table();
    if schema_version != SOLVE_MODEL_SCHEMA_VERSION {
        return Err(SolveModelWireError::SchemaVersion {
            actual: schema_version,
            expected: SOLVE_MODEL_SCHEMA_VERSION,
        });
    }
    solve::validate_runtime_value_correlations(
        &problem.layout,
        &initial_y,
        &solver_nominals,
        &parameters,
    )
    .map_err(|error| SolveModelWireError::Root(error.to_string()))?;
    let visible_projection = solve::VisibleProjection::construct(&problem, visible_projection)
        .map_err(|error| SolveModelWireError::Root(error.to_string()))?;
    solve::validate_problem_pure_call_sites(&problem, &pure_calls)
        .map_err(|error| SolveModelWireError::Root(error.to_string()))?;
    solve::issue_native_assignment_schedule_with_calls(&mut problem, &pure_calls);
    let artifacts = super::artifacts::lower_solve_artifacts_with_calls(
        &problem,
        &pure_calls,
        solve::MassMatrix::Identity,
    )
    .map_err(SolveModelWireError::ArtifactDerivation)?;
    // Chart artifacts are derived data absent from the wire: rebuild each alternate
    // reduced chart's executable image with the same assembly used at construction.
    super::artifacts::replay_reduced_chart_artifacts(&mut problem)
        .map_err(SolveModelWireError::ArtifactDerivation)?;
    let model = solve::SolveModel {
        problem,
        pure_calls,
        artifacts,
        initial_y,
        solver_nominals,
        parameters,
        external_tables,
        visible_projection,
    };
    solve::ValidatedSolveModel::new(model)
        .map_err(|error| SolveModelWireError::Root(error.to_string()))
}

#[derive(Debug)]
pub enum SolveModelWireError {
    SchemaVersion { actual: u16, expected: u16 },
    UnsupportedMassMatrix,
    ArtifactDerivation(crate::ad::SolveDerivationError),
    Root(String),
}

impl std::fmt::Display for SolveModelWireError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::SchemaVersion { actual, expected } => write!(
                formatter,
                "unsupported SolveModel schema_version {actual}; expected {expected}"
            ),
            Self::UnsupportedMassMatrix => formatter.write_str(
                "canonical SolveModel wire cannot encode a caller-selected non-identity mass matrix",
            ),
            Self::ArtifactDerivation(error) => {
                write!(
                    formatter,
                    "failed to reconstruct SolveModel artifacts: {error}"
                )
            }
            Self::Root(error) => write!(formatter, "replayed SolveModel is invalid: {error}"),
        }
    }
}

impl std::error::Error for SolveModelWireError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::ArtifactDerivation(error) => Some(error),
            _ => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::error::Error;

    #[test]
    fn only_a_failed_artifact_derivation_chains_a_source_error() {
        let derivation = SolveModelWireError::ArtifactDerivation(
            crate::ad::SolveDerivationError::unspanned_contract("derivation failed"),
        );
        assert!(
            derivation
                .source()
                .unwrap()
                .to_string()
                .contains("derivation failed")
        );
        assert!(
            derivation
                .to_string()
                .contains("failed to reconstruct SolveModel artifacts")
        );
        assert!(
            SolveModelWireError::UnsupportedMassMatrix
                .source()
                .is_none()
        );
        assert!(SolveModelWireError::Root("bad".into()).source().is_none());
    }
}

#[cfg(test)]
#[test]
fn wire_reissues_omitting_derivative_pattern_from_the_replayed_source_owner() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("wire-owner.mo"),
        0,
        1,
    );
    let rows = solve::ScalarProgramBlock::with_source_span(
        vec![vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        span.require_provenance("wire owner fixture").unwrap(),
    )
    .unwrap();
    let layout = solve::VarLayout::from_parts(
        [(String::from("x"), solve::scalar_slot_y(0))]
            .into_iter()
            .collect(),
        1,
        1,
    );
    let mut problem = solve::SolveProblem::with_derivative_rhs(
        solve::ComputeBlock::from_scalar_program_block(rows),
        layout,
    )
    .unwrap();
    let pure_calls = solve::SolvePureCallTable::default();
    problem.continuous.refresh_owners =
        crate::refresh_plan::build_continuous_refresh_owners_with_calls(
            &mut problem,
            &pure_calls,
            solve::RefreshProfile::Scalar,
        )
        .unwrap();
    let artifacts = crate::artifacts::lower_solve_artifacts_with_calls(
        &problem,
        &pure_calls,
        solve::MassMatrix::Identity,
    )
    .unwrap();
    let model = solve::SolveModel {
        problem,
        pure_calls,
        artifacts,
        initial_y: solve::SolveInitialValues::repeat(0., 1).unwrap(),
        solver_nominals: vec![1.],
        parameters: solve::SolveInitialValues::repeat(0., 1).unwrap(),
        ..Default::default()
    };
    let relation = model
        .artifacts
        .continuous
        .structural
        .derivative()
        .unwrap()
        .pattern();
    assert!(relation.contains(0, 0));
    assert!(!relation.contains(0, 1));
    let wire = serde_json::to_value(solve_model_wire(&model).unwrap()).unwrap();
    let replay = deserialize_validated_solve_model(wire).unwrap();
    let replay_relation = replay
        .model()
        .artifacts
        .continuous
        .structural
        .derivative()
        .unwrap()
        .pattern();
    assert!(replay_relation.contains(0, 0));
    assert!(!replay_relation.contains(0, 1));
    assert!(
        !model
            .artifacts
            .continuous
            .full_jacobian_v
            .shares_program_owner(&replay.model().artifacts.continuous.full_jacobian_v)
    );
    // Replacing replayed source's relation with the old independently minted
    // equivalent proof cannot masquerade as checked same-root authority.
    let mut detached = replay.into_model();
    detached.artifacts.continuous.structural = model.artifacts.continuous.structural.clone();
    assert!(solve::ValidatedSolveModel::new(detached).is_err());
}

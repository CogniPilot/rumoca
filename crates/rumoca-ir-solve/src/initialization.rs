//! Checked ownership of the complete initialization residual and its solve.

#[cfg(test)]
mod tests;

use std::collections::BTreeSet;

use serde::{Deserialize, Serialize};

use crate::index_runs::IndexRuns;
use crate::{
    ComputeBlock, InitializationProjectionPlan, InitializationRowRole, LinearOp,
    ScalarProgramBlock, ScalarSlot, SolveProblemShapeContractError, projection_unknown_key,
    validate_count, validate_initial_projection_plan,
};

/// Inputs to one checked initialization system. Plans address the full residual,
/// whose suffix contains every retained manifold row in canonical owner order.
#[derive(Clone, Debug, Default)]
pub struct InitializationSystemInput {
    pub residual: ComputeBlock,
    pub row_roles: Vec<InitializationRowRole>,
    pub projection_plan: InitializationProjectionPlan,
    pub update_rhs: ScalarProgramBlock,
    pub update_targets: Vec<ScalarSlot>,
    pub manifold_row_count: usize,
    pub given_state_indices: IndexRuns,
}

/// One simultaneous MLS §8.6 solve. Derived row targets and unknown inventories
/// cannot be supplied independently of the checked projection plan.
#[derive(Clone, Debug, Default, Serialize)]
pub struct InitializationSolveSystem {
    residual: ComputeBlock,
    row_roles: Vec<InitializationRowRole>,
    projection_plan: InitializationProjectionPlan,
    update_rhs: ScalarProgramBlock,
    update_targets: Vec<ScalarSlot>,
    manifold_row_count: usize,
    given_state_indices: IndexRuns,
    #[serde(skip)]
    row_targets: Vec<Option<ScalarSlot>>,
    #[serde(skip)]
    projection_unknowns: Vec<ScalarSlot>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct InitializationSystemWire {
    residual: ComputeBlock,
    row_roles: Vec<InitializationRowRole>,
    projection_plan: InitializationProjectionPlan,
    update_rhs: ScalarProgramBlock,
    update_targets: Vec<ScalarSlot>,
    manifold_row_count: usize,
    given_state_indices: IndexRuns,
}

impl<'de> Deserialize<'de> for InitializationSolveSystem {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let wire = InitializationSystemWire::deserialize(deserializer)?;
        Self::construct(InitializationSystemInput {
            residual: wire.residual,
            row_roles: wire.row_roles,
            projection_plan: wire.projection_plan,
            update_rhs: wire.update_rhs,
            update_targets: wire.update_targets,
            manifold_row_count: wire.manifold_row_count,
            given_state_indices: wire.given_state_indices,
        })
        .map_err(serde::de::Error::custom)
    }
}

impl InitializationSolveSystem {
    pub fn construct(
        input: InitializationSystemInput,
    ) -> Result<Self, SolveProblemShapeContractError> {
        input
            .residual
            .validate_shape_contract("initialization.residual")?;
        let count = input.residual.len()?;
        validate_count("initialization.row_roles", count, input.row_roles.len())?;
        validate_count(
            "initialization.update_targets",
            input.update_rhs.len(),
            input.update_targets.len(),
        )?;
        if input.manifold_row_count > count {
            return Err(invalid(
                "retained manifold row count exceeds the complete residual",
            ));
        }
        validate_initial_projection_plan(
            "initialization.projection_plan",
            &input.projection_plan,
            count,
            usize::MAX,
            usize::MAX,
        )?;
        let mut row_targets = vec![None; count];
        let mut projection_unknowns = Vec::new();
        for block in &input.projection_plan.blocks {
            for (&row, &unknown) in block.rows.iter().zip(&block.unknowns) {
                row_targets[row] = Some(unknown);
                projection_unknowns.push(unknown);
            }
        }
        for (target, role) in row_targets.iter().zip(&input.row_roles) {
            if target.is_some()
                != matches!(
                    role,
                    InitializationRowRole::Solved
                        | InitializationRowRole::SolvedThroughAlgebraicRefresh
                )
            {
                return Err(invalid("row role disagrees with its projection owner"));
            }
        }
        let owned: BTreeSet<_> = projection_unknowns
            .iter()
            .filter_map(|slot| projection_unknown_key(*slot))
            .collect();
        let mut updated = BTreeSet::new();
        for &slot in &input.update_targets {
            let key = projection_unknown_key(slot)
                .ok_or_else(|| invalid("initialization update has no storage slot"))?;
            if owned.contains(&key) || !updated.insert(key) {
                return Err(invalid("initialization coordinate has more than one owner"));
            }
        }
        // The runs are never expanded: uniqueness is checked over their
        // intervals, and each other writer is looked up in them.
        let given = input
            .given_state_indices
            .check_disjoint()
            .map_err(|_| invalid("a given initial state cannot have another writer"))?;
        if owned.iter().chain(&updated).any(
            |key| matches!(key, crate::ProjectionUnknownKey::Y(index) if given.contains(*index)),
        ) {
            return Err(invalid("a given initial state cannot have another writer"));
        }
        Ok(Self {
            residual: input.residual,
            row_roles: input.row_roles,
            projection_plan: input.projection_plan,
            update_rhs: input.update_rhs,
            update_targets: input.update_targets,
            manifold_row_count: input.manifold_row_count,
            given_state_indices: input.given_state_indices,
            row_targets,
            projection_unknowns,
        })
    }

    pub fn residual(&self) -> &ComputeBlock {
        &self.residual
    }
    pub fn row_roles(&self) -> &[InitializationRowRole] {
        &self.row_roles
    }
    pub fn projection_plan(&self) -> &InitializationProjectionPlan {
        &self.projection_plan
    }
    pub fn update_rhs(&self) -> &ScalarProgramBlock {
        &self.update_rhs
    }
    pub fn update_targets(&self) -> &[ScalarSlot] {
        &self.update_targets
    }
    /// Each update program with the slot of every output it stores, in store
    /// order. One program may assign several slots: an array-valued binding
    /// evaluates its call once and stores each element. `None` only if the
    /// block and its targets disagree, which construction rules out.
    #[must_use]
    pub fn update_assignments(&self) -> Option<Vec<InitializationAssignment<'_>>> {
        let update = &self.update_rhs;
        (0..update.programs().len())
            .map(|index| {
                let targets = update
                    .program_output_ordinals(index)?
                    .map(|ordinal| {
                        let row = update.output_index_at(ordinal)?;
                        self.update_targets.get(row).copied()
                    })
                    .collect::<Option<Vec<_>>>()?;
                Some(InitializationAssignment {
                    program: update.program(index)?,
                    span: update.program_span(index)?,
                    targets,
                })
            })
            .collect()
    }
    pub fn row_targets(&self) -> &[Option<ScalarSlot>] {
        &self.row_targets
    }
    pub fn projection_unknowns(&self) -> &[ScalarSlot] {
        &self.projection_unknowns
    }
    pub fn given_state_indices(&self) -> &IndexRuns {
        &self.given_state_indices
    }
    /// Every given initial state is a state of the model's `state_count`.
    pub fn check_given_states_within(
        &self,
        state_count: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        self.given_state_indices.check_within(state_count).map_err(
            |crate::index_runs::OutOfBounds { index, bound }| {
                SolveProblemShapeContractError::SolverIndexOutOfBounds {
                    context: "initialization.given_state_indices",
                    index,
                    upper_bound: bound,
                    span: None,
                }
            },
        )
    }
    pub fn manifold_row_count(&self) -> usize {
        self.manifold_row_count
    }

    /// Consume the checked owner before replacing any of its coupled inputs.
    pub fn into_input(self) -> InitializationSystemInput {
        InitializationSystemInput {
            residual: self.residual,
            row_roles: self.row_roles,
            projection_plan: self.projection_plan,
            update_rhs: self.update_rhs,
            update_targets: self.update_targets,
            manifold_row_count: self.manifold_row_count,
            given_state_indices: self.given_state_indices,
        }
    }
}

fn invalid(detail: &'static str) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::InitializationOwnership { detail }
}

/// One program of the explicit initialization update and the slots its
/// stored outputs assign, in store order.
#[derive(Clone, Debug)]
pub struct InitializationAssignment<'a> {
    pub program: &'a [LinearOp],
    pub span: rumoca_core::Span,
    pub targets: Vec<ScalarSlot>,
}

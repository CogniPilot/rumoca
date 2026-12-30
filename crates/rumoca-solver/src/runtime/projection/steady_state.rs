//! A coupled initial block that sets every state derivative to zero admits
//! pseudo-transient continuation in the actual dynamics (MLS §3.7.4.2).
//! Identify each derivative by the exact solver slot its program returns.
//! The initialization matching can permute both rows and columns.

#[rustfmt::skip]
mod kernels;
#[cfg(test)]
mod tests;

use super::{ALGEBRAIC_PROJECTION_MAX_ITERS, BlockJacobian};
use rumoca_ir_solve::{self as solve, ScalarProgramBlock, ScalarSlot};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Debug)]
pub(crate) struct SteadyStateProjection {
    block: usize,
    column_by_row: Box<[usize]>,
}

impl SteadyStateProjection {
    pub(crate) fn certify(
        model: &solve::SolveModel,
        initial: &ScalarProgramBlock,
        steered: &BTreeSet<usize>,
    ) -> Option<Self> {
        if steered.is_empty() {
            return None;
        }
        let problem = &model.problem;
        let states = problem.solve_layout.state_scalar_count;
        let plan = problem.initialization.projection_plan();
        let (block, equations) = plan.blocks.iter().enumerate().find(|(_, eqs)| {
            states > 1
                && eqs.rows.len() == states
                && eqs.unknowns.len() == states
                && eqs.rows.iter().filter(|row| steered.contains(row)).count() == steered.len()
                && eqs
                    .unknowns
                    .iter()
                    .all(|u| matches!(u, ScalarSlot::Y { index, .. } if *index < states))
        })?;
        let pattern = model
            .artifacts
            .initialization
            .structural
            .projection()
            .get(block)?
            .pattern();
        let column_by_row = steady_columns(
            equations,
            initial,
            &problem.continuous.derivative_rhs,
            problem.layout.y_scalars(),
        )?;
        for (row, &column) in column_by_row.iter().enumerate() {
            if !pattern.contains(row.try_into().ok()?, column.try_into().ok()?) {
                return None;
            }
        }
        Some(Self {
            block,
            column_by_row,
        })
    }

    pub(super) fn start(&self) -> PseudoTime<'_> {
        PseudoTime {
            projection: self,
            rates: None,
            iteration: 0,
        }
    }
}

/// A scalar derivative gather must fill precisely the stored register
/// range, in order. The common source walk then checks the Y identities,
/// including the destination permutations of scalar and mapped rows.
fn ordered_gather(ops: &[solve::LinearOp]) -> Option<()> {
    let (store, loads) = ops.split_last()?;
    let (start, count) = match *store {
        solve::LinearOp::StoreOutput { src } => (src, 1),
        solve::LinearOp::StoreOutputRange {
            start,
            count,
            stride: 1,
        } => (start, count),
        _ => return None,
    };
    let mut offset = 0usize;
    for load in loads {
        let run = load.storage_run()?;
        if run.registers? != start.checked_add(offset.try_into().ok()?)? {
            return None;
        }
        offset = offset.checked_add(run.count)?;
    }
    (offset == count).then_some(())
}

fn steady_columns(
    equations: &solve::InitializationProjectionBlock,
    initial: &ScalarProgramBlock,
    derivatives: &solve::ComputeBlock,
    y_count: usize,
) -> Option<Box<[usize]>> {
    for node in &derivatives.nodes {
        if let solve::ComputeNode::ScalarPrograms(rows) = node {
            for program in rows.programs() {
                ordered_gather(program)?;
            }
        }
    }
    let slots = derivatives.direct_y_reads(equations.unknowns.len(), y_count)?;
    // Match the same residual programs certified for homotopy coverage.
    let rows = solve::ComputeBlock::from_scalar_program_block(initial.clone())
        .direct_y_reads(initial.stored_output_count(), y_count)?;
    let mut columns = BTreeMap::new();
    for (column, &unknown) in equations.unknowns.iter().enumerate() {
        let ScalarSlot::Y { index, .. } = unknown else {
            return None;
        };
        if columns
            .insert(slots.get(index).copied().flatten()?, column)
            .is_some()
        {
            return None;
        }
    }
    equations
        .rows
        .iter()
        .map(|&row| columns.remove(rows.get(row)?.as_ref()?))
        .collect()
}

pub(super) struct PseudoTime<'a> {
    projection: &'a SteadyStateProjection,
    rates: Option<[f64; 2]>,
    iteration: usize,
}

impl PseudoTime<'_> {
    /// Shift only the matrix used to propose a step. Residuals and the
    /// convergence scale always belong to the unshifted physical equations.
    pub(super) fn shift(&mut self, block: usize, jacobian: &mut BlockJacobian) -> bool {
        if self.projection.block != block {
            return false;
        }
        let columns = &self.projection.column_by_row;
        let [low, high] = *self.rates.get_or_insert_with(|| {
            columns
                .iter()
                .enumerate()
                .fold([0.0; 2], |[lo, hi], (row, &col)| {
                    kernels::rates([lo, hi, jacobian[(row, col)]])
                })
        });
        let [shift] = kernels::inverse_step([
            low,
            high,
            self.iteration as f64,
            ALGEBRAIC_PROJECTION_MAX_ITERS as f64,
        ]);
        self.iteration += 1;
        if !shift.is_finite() || shift <= 0.0 {
            return false;
        }
        for (row, &column) in columns.iter().enumerate() {
            let value = &mut jacobian[(row, column)];
            [*value] = kernels::shifted_diagonal([*value, shift]);
        }
        true
    }
}

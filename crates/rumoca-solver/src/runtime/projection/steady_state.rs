//! A coupled initial block that sets every state derivative to zero admits
//! pseudo-transient continuation in the actual dynamics (MLS §3.7.4.2).
//! Identify each derivative by the exact solver slot its program returns.
//! The initialization matching can permute both rows and columns.

#[rustfmt::skip]
mod kernels;
#[cfg(test)]
mod tests;

use super::{ALGEBRAIC_PROJECTION_MAX_ITERS, BlockJacobian};
use rumoca_ir_solve::{self as solve, LinearOp, ScalarProgramBlock, ScalarSlot, TensorInputKind};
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
        let [solve::ComputeNode::ScalarPrograms(rhs)] =
            problem.continuous.derivative_rhs.nodes.as_slice()
        else {
            return None;
        };
        let pattern = model
            .artifacts
            .initialization
            .structural
            .projection()
            .get(block)?
            .pattern();
        let column_by_row = steady_columns(equations, initial, rhs)?;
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

fn steady_columns(
    equations: &solve::InitializationProjectionBlock,
    initial: &ScalarProgramBlock,
    derivatives: &ScalarProgramBlock,
) -> Option<Box<[usize]>> {
    let slots = derivative_slots(derivatives)?;
    let mut columns = BTreeMap::new();
    for (column, &unknown) in equations.unknowns.iter().enumerate() {
        let ScalarSlot::Y { index, .. } = unknown else {
            return None;
        };
        if columns.insert(*slots.get(index)?, column).is_some() {
            return None;
        }
    }
    equations
        .rows
        .iter()
        .map(|&row| {
            let (program, offset) = initial.output_position(row)?;
            let ops = initial.program(program)?;
            let [
                LinearOp::LoadY { dst, index },
                LinearOp::StoreOutput { src },
            ] = ops
            else {
                return None;
            };
            if dst != src || offset != 0 {
                return None;
            }
            columns.remove(index)
        })
        .collect()
}

/// Accept only direct gathers, whether each load reads one slot or a run of
/// adjacent ones. Check the complete store range in one pass, so a batched
/// derivative program costs linear work.
fn derivative_slots(rhs: &ScalarProgramBlock) -> Option<Vec<usize>> {
    let mut slots = vec![None; rhs.stored_output_count()];
    for (program, ops) in rhs.programs().iter().enumerate() {
        let (store, loads) = ops.split_last()?;
        let (start, count) = match *store {
            LinearOp::StoreOutput { src } => (src, 1),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride: 1,
            } => (start, count),
            _ => return None,
        };
        let gathered = gathered_slots(loads, start)?;
        if gathered.len() != count {
            return None;
        }
        for (index, ordinal) in gathered
            .into_iter()
            .zip(rhs.program_output_ordinals(program)?)
        {
            let target = rhs.output_index_at(ordinal)?;
            *slots.get_mut(target)? = Some(index);
        }
    }
    slots.into_iter().collect()
}

/// The solver slot behind each register from `start` on, when `loads` do
/// nothing but fill those registers in order.
fn gathered_slots(loads: &[LinearOp], start: solve::Reg) -> Option<Vec<usize>> {
    let mut slots = Vec::with_capacity(loads.len());
    for load in loads {
        let run = load.storage_run()?;
        let expected = start.checked_add(slots.len().try_into().ok()?)?;
        if run.input != TensorInputKind::Y || run.registers != Some(expected) {
            return None;
        }
        slots.extend(run.first..run.first.checked_add(run.count)?);
    }
    Some(slots)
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

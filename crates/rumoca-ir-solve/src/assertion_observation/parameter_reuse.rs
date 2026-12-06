//! Successful checked observations of a pure call at fixed parameter bits.

use std::{
    collections::{BTreeMap, BTreeSet},
    ops::Range,
};

use serde::Serialize;

use crate::{
    CheckedAssertionInvocation, LinearOp, RegisterVersionProgram, ScalarSlot, SolveAssertionLevel,
    SolveEventActionKind, SolveModel, SolveVariableStorageRole, TensorInputKind, UnaryOp,
};

mod binding_commits;
mod root_projections;
use root_projections::ParameterAssertionRoot;

/// One contiguous run of the parameter coordinates read by an action program.
#[derive(Debug, Serialize)]
struct ParameterAssertionRun {
    parameter_start: usize,
    snapshot_start: usize,
    count: usize,
}

/// The exact input key and zero-valued action cells of a successful check.
#[derive(Debug, Serialize)]
struct ParameterAssertionRead {
    program: usize,
    runs: Vec<ParameterAssertionRun>,
    action_indices: Vec<usize>,
    owned_epoch: bool,
}

impl ParameterAssertionRead {
    fn accepts_success(&self, selected: &[(usize, usize)], values: &[f64]) -> bool {
        self.action_indices.iter().all(|row| {
            values.get(*row) == Some(&0.0) && selected.iter().any(|(output, _)| output == row)
        })
    }

    fn write_overlaps(&self, write: &Range<usize>) -> bool {
        self.runs.iter().any(|run| {
            let run = run.parameters();
            write.start < run.end && run.start < write.end
        })
    }
}

/// Backends may skip a program only after its original checked evaluation
/// succeeds and every key bit still matches. Failed calls, warnings, and
/// message captures remain owned by the original observation.
#[derive(Debug, Default, Serialize)]
pub struct ParameterAssertionReuse {
    programs: Vec<ParameterAssertionRead>,
    roots: Vec<ParameterAssertionRoot>,
    binding_writes: Vec<ParameterBindingWrite>,
    snapshot_cells: usize,
}

/// Issued binding store and the receipt slots changed by that publication.
#[derive(Debug, Serialize)]
struct ParameterBindingWrite {
    parameter: usize,
    receipts: Vec<usize>,
}

/// Instance-local receipts for the Solve plan. A restored or reset coordinate
/// can reuse a success only when all of the original input bits still match.
pub struct ParameterAssertionReceipts {
    plan: ParameterAssertionReuse,
    valid: Vec<bool>,
    snapshot: Vec<u64>,
}

impl ParameterAssertionReceipts {
    pub fn new(model: &SolveModel) -> Self {
        let plan = ParameterAssertionReuse::derive(model);
        Self {
            snapshot: vec![0; plan.snapshot_cells],
            valid: vec![false; plan.programs.len()],
            plan,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.plan.programs.is_empty()
    }

    /// Read the complete root projection of a retained successful action
    /// at this exact input tuple. A miss retains the original root program.
    pub fn root_outputs(&mut self, program: usize, parameters: &[f64]) -> Option<&[f64]> {
        let root_index = self
            .plan
            .roots
            .binary_search_by_key(&program, |root| root.program())
            .ok()?;
        let action_program = self.plan.roots[root_index].action_program();
        if !self.reuse(action_program, parameters) {
            return None;
        }
        Some(self.plan.roots[root_index].output_values())
    }

    fn index(&self, program: usize) -> Option<usize> {
        self.plan
            .programs
            .binary_search_by_key(&program, |read| read.program)
            .ok()
    }

    pub fn reuse(&mut self, program: usize, parameters: &[f64]) -> bool {
        let Some(index) = self.index(program) else {
            return false;
        };
        let same_point = self.valid[index]
            && self.plan.programs[index].runs.iter().all(|run| {
                parameters.get(run.parameters()).is_some_and(|values| {
                    values
                        .iter()
                        .map(|value| value.to_bits())
                        .eq(self.snapshot[run.snapshot()].iter().copied())
                })
            });
        self.valid[index] = same_point;
        same_point
    }

    /// The caller evaluated every action named by `selected` successfully.
    /// Record a receipt only when all this program's action predicates passed.
    pub fn record(
        &mut self,
        program: usize,
        parameters: &[f64],
        selected: &[(usize, usize)],
        values: &[f64],
    ) {
        let Some(index) = self.index(program) else {
            return;
        };
        let read = &self.plan.programs[index];
        if !read.accepts_success(selected, values)
            || !read
                .runs
                .iter()
                .all(|run| run.parameters().end <= parameters.len())
        {
            return;
        }
        for run in &read.runs {
            for (cell, value) in self.snapshot[run.snapshot()]
                .iter_mut()
                .zip(&parameters[run.parameters()])
            {
                *cell = value.to_bits();
            }
        }
        self.valid[index] = true;
    }
}

impl ParameterAssertionRun {
    fn parameters(&self) -> Range<usize> {
        self.parameter_start..self.parameter_start + self.count
    }

    fn snapshot(&self) -> Range<usize> {
        self.snapshot_start..self.snapshot_start + self.count
    }
}

impl ParameterAssertionReuse {
    /// An adapter that observes all actual binding commits can also use
    /// epochs for declared parameter bindings proved stable from settled
    /// predecessors. Adapters without this write boundary must use the
    /// direct-coordinate or exact-snapshot plans instead.
    #[must_use]
    pub fn derive_for_observed_binding_commits(model: &SolveModel) -> Self {
        let mut plan = Self::derive_for_owned_coordinates(model);
        if plan.programs.iter().all(|read| read.owned_epoch) {
            return plan;
        }
        let Some(closure) = binding_commits::BindingCommitClosure::derive(&model.problem) else {
            return plan;
        };
        let mut binding_writes = BTreeMap::<usize, Vec<usize>>::new();
        for (receipt, read) in plan.programs.iter_mut().enumerate() {
            read.owned_epoch = read.runs.iter().all(|run| {
                closure
                    .untracked_writes
                    .range(run.parameters())
                    .next()
                    .is_none()
            });
            if !read.owned_epoch {
                continue;
            }
            for &parameter in read
                .runs
                .iter()
                .flat_map(|run| closure.stable_bindings.range(run.parameters()))
            {
                binding_writes.entry(parameter).or_default().push(receipt);
            }
        }
        plan.binding_writes = binding_writes
            .into_iter()
            .map(|(parameter, receipts)| ParameterBindingWrite {
                parameter,
                receipts,
            })
            .collect();
        plan
    }

    /// Whether committing this observed binding can invalidate an epoch.
    #[must_use]
    pub fn observes_binding_commit(&self, parameter: usize) -> bool {
        self.binding_writes
            .binary_search_by_key(&parameter, |write| write.parameter)
            .is_ok()
    }

    /// The successful root projection and the action program that certifies it.
    #[must_use]
    pub fn successful_root_projection(&self, program: usize) -> Option<(usize, &[f64])> {
        let index = self
            .roots
            .binary_search_by_key(&program, |root| root.program())
            .ok()?;
        let root = &self.roots[index];
        Some((root.action_program(), root.output_values()))
    }

    /// A closed adapter owns every external mutation, including reinstating
    /// snapshots. It can consume this proof for checked input runs excluded
    /// from the complete model write set. Exact keys remain available for
    /// other runs and for adapters using caller-owned coordinate arrays.
    #[must_use]
    pub fn derive_for_owned_coordinates(model: &SolveModel) -> Self {
        let mut plan = Self::derive(model);
        if plan.programs.is_empty() {
            return plan;
        }
        if let Some(writes) = model.problem.parameter_epoch_writes() {
            for read in &mut plan.programs {
                read.owned_epoch = read
                    .runs
                    .iter()
                    .all(|run| writes.range(run.parameters()).next().is_none());
            }
        }
        plan
    }

    /// The program's verified parameter runs have no internal writers.
    #[must_use]
    pub fn can_track_external_writes(&self, program: usize) -> bool {
        self.programs
            .binary_search_by_key(&program, |read| read.program)
            .is_ok_and(|index| self.programs[index].owned_epoch)
    }

    /// Check an external storage write against all epoch-tracked inputs.
    #[must_use]
    pub fn tracked_external_write_overlaps(&self, write: Range<usize>) -> bool {
        !write.is_empty()
            && self
                .programs
                .iter()
                .any(|read| read.owned_epoch && read.write_overlaps(&write))
    }

    /// Every projected action in the original program has passed.
    #[must_use]
    pub fn records_complete_action_success(
        &self,
        program: usize,
        selected: &[(usize, usize)],
        values: &[f64],
    ) -> bool {
        self.programs
            .binary_search_by_key(&program, |read| read.program)
            .is_ok_and(|index| self.programs[index].accepts_success(selected, values))
    }

    #[must_use]
    pub fn derive(model: &SolveModel) -> Self {
        let mut plan = Self::default();
        let block = &model.problem.events.action_conditions;
        for (program, ops) in block.programs().iter().enumerate() {
            let Some((ranges, action_indices)) = candidate(model, program, ops) else {
                continue;
            };
            let runs = ranges
                .into_iter()
                .map(|range| {
                    let run = ParameterAssertionRun {
                        parameter_start: range.start,
                        snapshot_start: plan.snapshot_cells,
                        count: range.len(),
                    };
                    plan.snapshot_cells += run.count;
                    run
                })
                .collect();
            plan.programs.push(ParameterAssertionRead {
                program,
                runs,
                action_indices,
                owned_epoch: false,
            });
        }
        plan.roots = root_projections::derive(model, &plan.programs);
        plan
    }
}

fn candidate(
    model: &SolveModel,
    program: usize,
    ops: &[LinearOp],
) -> Option<(Vec<Range<usize>>, Vec<usize>)> {
    let (reads, observation) = parameter_reads(ops)?;
    if reads.is_empty() || !reads.iter().all(|range| parameter_range(model, range)) {
        return None;
    }
    let LinearOp::PureCallObservation { site, .. } = &ops[observation] else {
        return None;
    };
    if site
        .value_site()
        .outputs()
        .iter()
        .any(|output| output.assertion_level() == Some(SolveAssertionLevel::Warning))
    {
        return None;
    }
    let events = &model.problem.events;
    let checked =
        CheckedAssertionInvocation::new(&model.pure_calls, ops, observation, &events.actions)?;
    let action_indices = events
        .action_conditions
        .program_output_ordinals(program)?
        .map(|ordinal| events.action_conditions.output_index_at(ordinal))
        .collect::<Option<Vec<_>>>()?;
    let predicates = checked
        .projections()
        .iter()
        .map(|projection| {
            let action = projection.action();
            if action.clock_owner.is_some() || action.kind != SolveEventActionKind::Assert {
                return None;
            }
            let lane = site
                .predicate_outputs()
                .iter()
                .position(|&output| output == projection.predicate_output())?;
            Some((projection.action_index(), lane))
        })
        .collect::<Option<Vec<_>>>()?;
    if action_indices.iter().copied().collect::<BTreeSet<_>>()
        != predicates.iter().map(|&(action, _)| action).collect()
        || !outputs_are_failed_predicates(ops, observation, &action_indices, &predicates)
    {
        return None;
    }
    Some((reads, action_indices))
}

fn parameter_reads(ops: &[LinearOp]) -> Option<(Vec<Range<usize>>, usize)> {
    let mut observation = None;
    let mut reads = Vec::new();
    for (index, op) in ops.iter().enumerate() {
        match op {
            LinearOp::LoadP { index, .. } => reads.push(*index..index.checked_add(1)?),
            LinearOp::TensorLoad {
                input: TensorInputKind::P,
                input_start,
                count,
                lanes: 1,
                seed_start: None,
                ..
            } => reads.push(*input_start..input_start.checked_add(*count)?),
            LinearOp::PureCallObservation { .. } if observation.is_none() => {
                observation = Some(index);
            }
            LinearOp::Const { .. }
            | LinearOp::Unary {
                op: UnaryOp::Not, ..
            }
            | LinearOp::StoreOutput { .. } => {}
            _ => return None,
        }
    }
    Some((merge_parameter_reads(reads), observation?))
}

fn merge_parameter_reads(mut reads: Vec<Range<usize>>) -> Vec<Range<usize>> {
    reads.retain(|range| !range.is_empty());
    reads.sort_unstable_by_key(|range| range.start);
    let mut merged: Vec<Range<usize>> = Vec::new();
    for read in reads {
        if let Some(previous) = merged.last_mut()
            && previous.end >= read.start
        {
            previous.end = previous.end.max(read.end);
        } else {
            merged.push(read);
        }
    }
    merged
}

fn parameter_range(model: &SolveModel, range: &Range<usize>) -> bool {
    if range.end > model.problem.layout.p_scalars() {
        return false;
    }
    let storage = &model.problem.solve_layout.variable_storage_runs;
    range.clone().all(|index| {
        storage.iter().any(|run| {
            matches!(
                run.role,
                SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant
            ) && matches!(run.base, ScalarSlot::P { index: base, .. }
                    if index >= base && index - base < run.scalar_count)
        })
    })
}

#[cfg(test)]
mod tests;

/// A checked invocation with no report leaves all its predicate lanes true.
/// Prove that each stored action is exactly the negation of its own lane.
fn outputs_are_failed_predicates(
    ops: &[LinearOp],
    observation: usize,
    action_indices: &[usize],
    predicates: &[(usize, usize)],
) -> bool {
    let Some(flow) = RegisterVersionProgram::derive(ops) else {
        return false;
    };
    let LinearOp::PureCallObservation { dst_start, .. } = ops[observation] else {
        return false;
    };
    ops.iter()
        .enumerate()
        .filter(|(_, op)| matches!(op, LinearOp::StoreOutput { .. }))
        .zip(action_indices)
        .all(|((store, _), action)| {
            let producer = flow.operations()[store].operands();
            let [operand] = producer else {
                return false;
            };
            let negation = operand.producer();
            let Some((_, lane)) = predicates.iter().find(|(index, _)| index == action) else {
                return false;
            };
            matches!(ops[negation], LinearOp::Unary { op: UnaryOp::Not, arg, .. }
                if arg as usize == dst_start as usize + lane)
                && matches!(flow.operations()[negation].operands(), [predicate]
                    if predicate.producer() == observation)
        })
}

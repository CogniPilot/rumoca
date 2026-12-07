//! Settled parameter predecessors and the writes an observing adapter must see.

use std::{collections::BTreeSet, sync::Arc};

use crate::{
    IndexIntervals, ScalarSlot, SolveProblem, SolveVariableStorageRole, StructuralPattern,
};

pub(super) struct BindingCommitClosure {
    pub(super) stable_bindings: BTreeSet<usize>,
    pub(super) untracked_writes: BTreeSet<usize>,
}

struct Binding {
    writes: Vec<usize>,
    reads: Arc<IndexIntervals>,
}

impl BindingCommitClosure {
    pub(super) fn derive(problem: &SolveProblem) -> Option<Self> {
        let untracked = problem.parameter_epoch_nonbinding_writes()?;
        let mut pending = problem.parameter_epoch_writes()?;
        let declarations = parameter_declarations(problem);
        let mut bindings = bindings(problem, &untracked, &declarations);
        let mut stable_bindings = BTreeSet::new();
        loop {
            let previous_count = bindings.len();
            bindings.retain(|binding| !binding.resolve(&mut pending, &mut stable_bindings));
            if bindings.len() == previous_count {
                break;
            }
        }
        Some(Self {
            stable_bindings,
            untracked_writes: pending,
        })
    }
}

impl Binding {
    fn resolve(&self, pending: &mut BTreeSet<usize>, settled: &mut BTreeSet<usize>) -> bool {
        if self
            .reads
            .intervals()
            .any(|read| pending.range(read).next().is_some())
        {
            return false;
        }
        for &write in &self.writes {
            pending.remove(&write);
            settled.insert(write);
        }
        true
    }
}

fn parameter_declarations(problem: &SolveProblem) -> IndexIntervals {
    IndexIntervals::of_intervals(
        problem
            .solve_layout
            .variable_storage_runs
            .iter()
            .filter_map(|run| {
                let ScalarSlot::P { index, .. } = run.base else {
                    return None;
                };
                if run.scalar_count == 0
                    || !matches!(
                        run.role,
                        SolveVariableStorageRole::Parameter | SolveVariableStorageRole::Constant
                    )
                {
                    return None;
                }
                let end = index.checked_add(run.scalar_count)?;
                (end <= problem.layout.p_scalars()).then_some(index..=end - 1)
            }),
    )
}

fn bindings(
    problem: &SolveProblem,
    untracked: &BTreeSet<usize>,
    declarations: &IndexIntervals,
) -> Vec<Binding> {
    let initialization = &problem.initialization;
    let block = initialization.update_rhs();
    block
        .programs()
        .iter()
        .enumerate()
        .filter_map(|(index, program)| {
            let writes = block
                .program_output_ordinals(index)?
                .map(|ordinal| {
                    match initialization
                        .update_targets()
                        .get(block.output_index_at(ordinal)?)?
                    {
                        ScalarSlot::P { index, .. }
                            if declarations.contains(*index) && !untracked.contains(index) =>
                        {
                            Some(*index)
                        }
                        _ => None,
                    }
                })
                .collect::<Option<Vec<_>>>()?;
            if writes.is_empty() {
                return None;
            }
            let span = block.program_span(index);
            if !StructuralPattern::derive_execution_y_dependency_ranges(program, span)
                .ok()?
                .is_empty()
                || StructuralPattern::execution_reads_time(program, span).ok()?
                || StructuralPattern::execution_reads_seed(program, span).ok()?
                || StructuralPattern::execution_has_effect(program, span).ok()?
            {
                return None;
            }
            let reads =
                StructuralPattern::derive_execution_p_dependency_ranges(program, span).ok()?;
            reads
                .is_subset(declarations)
                .then_some(Binding { writes, reads })
        })
        .collect()
}

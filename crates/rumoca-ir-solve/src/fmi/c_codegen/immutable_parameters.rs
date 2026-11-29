//! Modelica Real constants with an invariant value in the admitted component.

use std::{collections::BTreeSet, ops::Range};

use super::FmiCCodegenView;
use crate::fmi::{FmiCausality, FmiStorageColumn, FmiVariability, FmiVariable};
use crate::{ScalarSlot, SolveProblem, SolveVariableStorageRole, SolveVariableValueKind};

impl FmiCCodegenView {
    /// Complete declaration runs with the same bits at initialization and at
    /// every subsequent read. A Modelica parameter start grants no such proof.
    pub fn immutable_real_parameter_runs(&self) -> impl Iterator<Item = (usize, &[f64])> {
        let writes = ParameterWrites::of(self.problem(), self.variables());
        let (_, defaults) = self.instantiation_point();
        self.variables().iter().filter_map(move |variable| {
            if !is_real_constant(variable) {
                return None;
            }
            let range = parameter_range(variable)?;
            (!range.is_empty() && !writes.overlaps(&range)).then(|| (range.start, &defaults[range]))
        })
    }
}

fn is_real_constant(variable: &FmiVariable) -> bool {
    variable.role() == Some(SolveVariableStorageRole::Constant)
        && variable.value_kind() == SolveVariableValueKind::Real
        && variable.variability() == FmiVariability::Constant
        && matches!(
            variable.causality(),
            FmiCausality::Local | FmiCausality::Output
        )
}

fn parameter_range(variable: &FmiVariable) -> Option<Range<usize>> {
    let run = variable.storage()?;
    (run.column() == FmiStorageColumn::P).then(|| run.base()..run.base() + run.scalar_count())
}

struct ParameterWrites {
    points: BTreeSet<usize>,
    ranges: Vec<Range<usize>>,
}

impl ParameterWrites {
    fn of(problem: &SolveProblem, variables: &[FmiVariable]) -> Self {
        let layout = &problem.solve_layout;
        let discrete = &problem.discrete;
        let events = &problem.events;
        let initialization = &problem.initialization;
        let points = initialization
            .update_targets()
            .iter()
            .chain(initialization.projection_unknowns())
            .chain(initialization.row_targets().iter().flatten())
            .chain(&discrete.update_targets)
            .chain(&discrete.runtime_assignment_targets)
            .chain(&discrete.post_commit_assignment_targets)
            .chain(events.root_relation_memory_targets.iter().flatten())
            .filter_map(|slot| parameter_index(*slot))
            .chain(
                layout
                    .pre_param_bindings
                    .iter()
                    .map(|binding| binding.dest_p_index),
            )
            .chain(layout.relation_memory_parameter_indices.iter().copied())
            .chain(layout.initial_event_parameter_index)
            .chain(layout.terminal_event_parameter_index)
            .chain(layout.initial_homotopy_parameter_index)
            .chain(events.condition_memory_parameter_indices.iter().copied())
            .chain(events.delays.value_parameter_indices.iter().copied())
            .chain(problem.clocks.activation_parameter_indices.iter().copied())
            .collect();
        // A nonconstant public alias can be set through an independent value
        // reference. Retain its whole span even if the current profile refuses
        // that particular setter.
        let references = variables.iter().filter_map(|variable| {
            (variable.variability() != FmiVariability::Constant
                || matches!(
                    variable.causality(),
                    FmiCausality::Input | FmiCausality::Parameter
                ))
            .then(|| parameter_range(variable))
            .flatten()
        });
        let guarded = discrete.guarded_assignments.iter().flat_map(|program| {
            program.target_ranges().iter().filter_map(|range| {
                let start = parameter_index(range.base())?;
                Some(start..start + range.count())
            })
        });
        let mut writes: Vec<_> = references
            .chain(guarded)
            .filter(|range| !range.is_empty())
            .collect();
        writes.sort_unstable_by_key(|range| range.start);
        let mut ranges: Vec<Range<usize>> = Vec::new();
        for write in writes {
            if let Some(last) = ranges.last_mut()
                && write.start <= last.end
            {
                last.end = last.end.max(write.end);
            } else {
                ranges.push(write);
            }
        }
        Self { points, ranges }
    }

    fn overlaps(&self, range: &Range<usize>) -> bool {
        self.points.range(range.clone()).next().is_some()
            || self.ranges[self
                .ranges
                .partition_point(|write| write.end <= range.start)..]
                .first()
                .is_some_and(|write| write.start < range.end)
    }
}

fn parameter_index(slot: ScalarSlot) -> Option<usize> {
    match slot {
        ScalarSlot::P { index, .. } => Some(index),
        _ => None,
    }
}

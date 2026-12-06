//! Admission of clock refreshes that cannot change initialized storage.
use std::collections::{BTreeMap, BTreeSet};

use crate::{LinearOp, ScalarProgramBlock, ScalarSlot, SolveProblem, SolveVariableStorageRole};

fn literal(block: &ScalarProgramBlock, row: usize) -> Option<u64> {
    let (program, output) = block.output_position(row)?;
    match block.program(program)? {
        [
            LinearOp::Const { dst, value },
            LinearOp::StoreOutput { src },
        ] if output == 0 && dst == src && value.is_finite() => Some(value.to_bits()),
        _ => None,
    }
}

/// A clock intermediate can be omitted only if its exact finite literal is
/// already seeded by its sole unclocked equation and no other owner, history
/// lane, or importer can overwrite it. The unconditional row still executes
/// normally, including its ordinary initialization and history publication.
pub(super) fn already_seeded(problem: &SolveProblem) -> Result<bool, &'static str> {
    let discrete = &problem.discrete;
    let intermediates = &discrete.clock_partition_intermediates;
    discrete
        .validate_clock_partition_order()
        .map_err(|_| "the clock partition order is not checked")?;
    let seeds: BTreeMap<_, _> = problem
        .initial_seed_discrete_rows()
        .into_iter()
        .map(|row| (row.target, row.row))
        .collect();
    let excluded_slots: BTreeSet<_> = discrete
        .runtime_assignment_targets
        .iter()
        .chain(&discrete.post_commit_assignment_targets)
        .chain(problem.events.root_relation_memory_targets.iter().flatten())
        .chain(problem.initialization.update_targets())
        .chain(problem.initialization.projection_unknowns())
        .chain(problem.initialization.row_targets().iter().flatten())
        .filter_map(|slot| match slot {
            ScalarSlot::P { index, .. } => Some(index),
            _ => None,
        })
        .chain(&problem.events.condition_memory_parameter_indices)
        .chain(&problem.clocks.activation_parameter_indices)
        .copied()
        .chain(
            problem
                .solve_layout
                .pre_param_bindings
                .iter()
                .map(|binding| binding.dest_p_index),
        )
        .chain(problem.solve_layout.initial_event_parameter_index)
        .chain(problem.solve_layout.initial_homotopy_parameter_index)
        .chain(problem.solve_layout.terminal_event_parameter_index)
        .collect();
    let guarded = super::guarded_targets(discrete)?;
    Ok(discrete
        .clock_partition_intermediate_targets
        .iter()
        .enumerate()
        .all(|(row, target)| {
            let ScalarSlot::P { index, .. } = target else {
                return false;
            };
            let Some(&seed) = seeds.get(index) else {
                return false;
            };
            let mut roles = problem
                .solve_layout
                .variable_storage_runs
                .iter()
                .filter_map(|run| {
                    let ScalarSlot::P { index: base, .. } = run.base else {
                        return None;
                    };
                    index
                        .checked_sub(base)
                        .filter(|&offset| offset < run.scalar_count)?;
                    Some(run.role)
                });
            roles.next() == Some(SolveVariableStorageRole::DiscreteValue)
                && roles.next().is_none()
                && !excluded_slots.contains(index)
                && !guarded
                    .iter()
                    .any(|slot| slot.column == "p" && &slot.index == index)
                && discrete
                    .update_targets
                    .iter()
                    .filter(|&slot| slot == target)
                    .count()
                    == 1
                && literal(intermediates, row)
                    .is_some_and(|value| literal(&discrete.rhs, seed) == Some(value))
        }))
}

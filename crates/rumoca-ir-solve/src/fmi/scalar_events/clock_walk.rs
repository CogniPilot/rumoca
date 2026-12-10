//! The clocked pass of the scalar event profile, as the issued
//! clock-partition order lists it (SPEC_0040 SOLVE-C57).
//!
//! The runtime solves a clock partition once per tick, in the first event
//! iteration: it copies the coordinates into a work image, walks the issued
//! order, and lets every step read what an earlier step wrote. An intermediate
//! refreshes its target in the work image only; a guarded owner also stages its
//! outputs for the commit. A backend prints these steps in this order between
//! saving and restoring its coordinates and decides nothing else.

use serde::Serialize;

use crate::{ClockPartitionStep, DiscreteSolveSystem, ScalarSlot};

/// One issued step of the clocked pass.
#[derive(Debug, Serialize, Clone, PartialEq, Eq)]
#[serde(tag = "kind")]
pub(crate) enum ClockWalkStep {
    /// Guarded-assignment program `program` runs when its clock ticks.
    Guarded { program: usize },
    /// Clock-partition intermediate `row` (program `program` of the
    /// intermediate block) refreshes its target when any of its consumer
    /// clocks ticks.
    Intermediate {
        row: usize,
        program: usize,
        clocks: Vec<usize>,
        /// `y` or `p`.
        column: &'static str,
        index: usize,
    },
}

/// The clocked pass of `discrete`, or why the scalar profile cannot run it.
pub(super) fn derive(discrete: &DiscreteSolveSystem) -> Result<Vec<ClockWalkStep>, &'static str> {
    discrete
        .validate_clock_partition_order()
        .map_err(|_| "the clock partition order is not checked")?;
    let intermediates = &discrete.clock_partition_intermediates;
    discrete
        .clock_partition_order
        .iter()
        .map(|step| match *step {
            ClockPartitionStep::GuardedAssignment { program_index } => {
                // The checked order names every clocked guarded owner exactly
                // once and never a clock-free one, so the walk owns the
                // clocked owners and the settle passes keep the others.
                if program_index >= discrete.guarded_assignments.len() {
                    return Err("a clock-partition step names a missing guarded assignment");
                }
                Ok(ClockWalkStep::Guarded {
                    program: program_index,
                })
            }
            ClockPartitionStep::Intermediate { row } => {
                let program = intermediates
                    .program_index_for_output(row)
                    .ok_or("a clock intermediate has no producing program")?;
                if intermediates.programs()[program]
                    .iter()
                    .filter(|op| matches!(op, crate::LinearOp::StoreOutput { .. }))
                    .count()
                    != 1
                {
                    return Err("a clock intermediate program writes more than its own row");
                }
                let (column, index) = match discrete.clock_partition_intermediate_targets.get(row) {
                    Some(ScalarSlot::Y { index, .. }) => ("y", *index),
                    Some(ScalarSlot::P { index, .. }) => ("p", *index),
                    _ => return Err("a clock intermediate writes neither a solver coordinate nor a parameter"),
                };
                let clocks = discrete
                    .clock_partition_intermediate_clocks
                    .get(row)
                    .ok_or("a clock intermediate has no consumer clocks")?
                    .iter()
                    .map(|clock| clock.index())
                    .collect::<Vec<_>>();
                if clocks.is_empty() {
                    return Err("a clock intermediate has no consumer clocks");
                }
                Ok(ClockWalkStep::Intermediate {
                    row,
                    program,
                    clocks,
                    column,
                    index,
                })
            }
            ClockPartitionStep::ScalarRows { .. }
            | ClockPartitionStep::StructuredUpdate { .. }
            | ClockPartitionStep::EventTransaction { .. } => {
                Err("the C profile walks only guarded and intermediate clock-partition steps")
            }
        })
        .collect()
}

/// Every clock a step of `walk` runs on, ascending: a guarded owner's own
/// clock and each intermediate's consumer clocks.
pub(super) fn clocks(walk: &[ClockWalkStep], discrete: &DiscreteSolveSystem) -> Vec<usize> {
    let mut clocks = std::collections::BTreeSet::new();
    for step in walk {
        match step {
            ClockWalkStep::Guarded { program } => clocks.extend(
                discrete.guarded_assignments[*program]
                    .clock_owner()
                    .map(|clock| clock.index()),
            ),
            ClockWalkStep::Intermediate {
                clocks: consumers, ..
            } => clocks.extend(consumers.iter().copied()),
        }
    }
    clocks.into_iter().collect()
}

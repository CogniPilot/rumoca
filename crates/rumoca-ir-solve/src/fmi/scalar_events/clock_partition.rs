//! The SOLVE-C57 clock-partition order as the C component executes it.
//!
//! The scalar event profile runs clocks only through guarded assignments, so
//! the issued order reduces to those programs in rank order. Each executes
//! once per tick and publishes its outputs before the next step reads them:
//! an ordinary same-instant read sees this tick's value of every earlier
//! producer, as the Rust runtime's ordered work state shows it. An
//! intermediate step is admitted only with a seeded literal the component
//! publishes once and owns (`admitted_clock_literals`), so it needs no work.

use serde::Serialize;

use crate::{ClockPartitionStep, ScalarSlot, SolveProblem};

/// One ordered guarded program and the guarded outputs it commits, a
/// contiguous range of `guarded_targets`.
#[derive(Debug, Serialize)]
pub(super) struct OrderedGuardedProgram {
    pub(super) program: usize,
    pub(super) begin: usize,
    pub(super) end: usize,
}

/// The clock-owned guarded programs in the issued same-tick order.
///
/// Refuses an order that names any other producer kind, repeats or omits a
/// clocked guarded assignment, or names an unclocked one. A clocked owner may
/// not write a root relation memory: the component seeds the overridden
/// memories for the ordered steps and restores them after the last step.
pub(super) fn ordered_guarded_programs(
    problem: &SolveProblem,
) -> Result<Vec<OrderedGuardedProgram>, &'static str> {
    let guarded = &problem.discrete.guarded_assignments;
    let mut ranges = Vec::with_capacity(guarded.len());
    let mut begin = 0usize;
    for program in guarded {
        let count: usize = program
            .target_ranges()
            .iter()
            .map(|range| range.count())
            .sum();
        let end = begin
            .checked_add(count)
            .ok_or("guarded assignment outputs overflow")?;
        ranges.push((begin, end));
        begin = end;
    }
    let mut ordered = vec![false; guarded.len()];
    let mut programs = Vec::new();
    for step in &problem.discrete.clock_partition_order {
        match *step {
            ClockPartitionStep::GuardedAssignment { program_index } => {
                let seen = ordered
                    .get_mut(program_index)
                    .ok_or("a clock partition step names a guarded assignment outside the plan")?;
                if std::mem::replace(seen, true) {
                    return Err("a clock partition step repeats a guarded assignment");
                }
                let (begin, end) = ranges[program_index];
                programs.push(OrderedGuardedProgram {
                    program: program_index,
                    begin,
                    end,
                });
            }
            ClockPartitionStep::Intermediate { .. } => {}
            ClockPartitionStep::ScalarRows { .. }
            | ClockPartitionStep::StructuredUpdate { .. }
            | ClockPartitionStep::EventTransaction { .. } => {
                return Err(
                    "the C profile orders a clock partition only through guarded assignments",
                );
            }
        }
    }
    if guarded
        .iter()
        .zip(&ordered)
        .any(|(program, &ordered)| program.clock_owners().is_empty() == ordered)
    {
        return Err("the clock partition order must name exactly the clocked guarded assignments");
    }
    let memories: Vec<usize> = problem
        .events
        .root_relation_memory_targets
        .iter()
        .filter_map(|slot| match slot {
            Some(ScalarSlot::P { index, .. }) => Some(*index),
            _ => None,
        })
        .collect();
    let writes_memory = guarded
        .iter()
        .filter(|program| !program.clock_owners().is_empty())
        .flat_map(|program| program.target_ranges())
        .any(|range| match range.base() {
            ScalarSlot::P { index, .. } => memories
                .iter()
                .any(|memory| (index..index + range.count()).contains(memory)),
            _ => false,
        });
    if writes_memory {
        return Err("a clocked guarded assignment writes a root relation memory");
    }
    Ok(programs)
}

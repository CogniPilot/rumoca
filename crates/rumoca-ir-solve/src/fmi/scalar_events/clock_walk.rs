//! The clocked pass of the scalar event profile, as the issued
//! clock-partition order lists it (SPEC_0040 SOLVE-C57).
//!
//! The runtime solves a clock partition once per tick: it copies the
//! coordinates into a work image, walks the issued order, and lets every step
//! read what an earlier step wrote. A tick reads the value an unclocked owner
//! takes at the same instant and `pre` at the event entry (the suite_core row
//! `time_event_at_a_clock_tick`), so the event steps settle the unclocked
//! owners before the walk. An intermediate refreshes its target in the work
//! image only; a guarded owner also stages its outputs for the commit. A
//! backend prints these steps in this order between saving and restoring its
//! coordinates and decides nothing else.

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
fn derive(discrete: &DiscreteSolveSystem) -> Result<Vec<ClockWalkStep>, &'static str> {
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
fn clocks(walk: &[ClockWalkStep], discrete: &DiscreteSolveSystem) -> Vec<usize> {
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

/// One issued step of an event that runs a clocked pass. The simulation solves
/// the equations of an instant together (MLS 8.6): a tick reads the value an
/// unclocked owner takes at this instant, and `pre` reads the event entry.
#[derive(Debug, Serialize, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ClockedEventStep {
    /// Run the event iteration to its fixed point from the event entry, with
    /// the clocked owners holding their values.
    Settle,
    /// Walk the clocked pass once, on a work image of the settled coordinate
    /// with the `pre` lanes at the event entry, and commit its guarded owners.
    ClockWalk,
}

/// The steps of an event under `walk`: without a clocked pass, one settle;
/// with one, a settle that fixes the unclocked owners, the walk that reads
/// them, and a settle that lets unclocked consumers read the walk's owners.
fn event_steps(walk: &[ClockWalkStep]) -> Vec<ClockedEventStep> {
    if walk.is_empty() {
        vec![ClockedEventStep::Settle]
    } else {
        vec![
            ClockedEventStep::Settle,
            ClockedEventStep::ClockWalk,
            ClockedEventStep::Settle,
        ]
    }
}

/// Refuse a walk that refreshes an intermediate on a tick of `clocks` where a
/// scheduled time event falls. The C profile observes a static instant that
/// coincides with a tick on its pre-event side, so an unclocked owner the
/// instant switches holds its old value there, and an intermediate read on the
/// tick would carry it into a clocked owner the simulation computes from the
/// new one.
fn refuse_coincident_instants(
    walk: &[ClockWalkStep],
    clocks: &[usize],
    problem: &crate::SolveProblem,
) -> Result<(), &'static str> {
    if !walk
        .iter()
        .any(|step| matches!(step, ClockWalkStep::Intermediate { .. }))
    {
        return Ok(());
    }
    let schedules = &problem.clocks.periodic_event_schedules;
    for &clock in clocks {
        let schedule = schedules
            .get(clock)
            .ok_or("a walk clock has no periodic schedule")?;
        let (period, phase) = (schedule.period_seconds(), schedule.phase_seconds());
        for &instant in &problem.events.scheduled_time_events {
            let tick = ((instant - phase) / period).round();
            if !tick.is_finite() || tick < 0.0 {
                continue;
            }
            let tick_time = phase + tick * period;
            let scale = 1.0 + instant.abs().max(tick_time.abs());
            if (tick_time - instant).abs() <= rumoca_core::SCHEDULE_TIME_RELATIVE_TOLERANCE * scale
            {
                return Err(
                    "a clock intermediate is read on a tick that coincides with a scheduled time event, which the C profile observes on its pre-event side",
                );
            }
        }
    }
    Ok(())
}

/// The issued clocked pass of a profile.
pub(super) struct IssuedClockedPass {
    /// The walk's steps in the issued clock-partition order.
    pub(super) walk: Vec<ClockWalkStep>,
    /// The clocks the walk runs on.
    pub(super) clocks: Vec<usize>,
    /// The steps every event takes.
    pub(super) event_steps: Vec<ClockedEventStep>,
}

/// The clocked pass of `discrete`, or why the scalar profile cannot run it.
pub(super) fn issue(
    discrete: &DiscreteSolveSystem,
    problem: &crate::SolveProblem,
) -> Result<IssuedClockedPass, &'static str> {
    let walk = derive(discrete)?;
    let clocks = clocks(&walk, discrete);
    refuse_coincident_instants(&walk, &clocks, problem)?;
    let event_steps = event_steps(&walk);
    Ok(IssuedClockedPass {
        walk,
        clocks,
        event_steps,
    })
}

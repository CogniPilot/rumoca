//! After a singular first round, demote directly to a fixed point. Try the
//! holonomic lane on the demoted model (pass A) only if there was a demotion.
//! With no demotion, or if A stalls, run it on the pristine model (pass B).
//!
//! B depends only on the original input. When the observer records nothing
//! and there is parallel capacity, B starts alongside direct demotion. Its
//! single read point is where the sequential rounds would run it, even
//! when A was unnecessary.
//! Every other exit sets B's cancel flag, which B polls before each holonomic
//! round, and then joins B and drops what it returns (a cancelled B returns
//! `None`, never a stalled round). The flag is set only after the one read
//! point has passed, so no cancelled or stale result can be read. An observer
//! that records events gets the sequential rounds, so the order it sees is
//! unchanged. A target without threads or a worker pinned to one CPU
//! also runs sequentially: an unused retry would compete for the same
//! execution time as the reduction that cancels it. B's thread gets
//! the stack the command thread has, since the reduction recurses deeply and
//! an overflow aborts rather than unwinds; if that thread cannot be started,
//! B runs where it is read, as the sequential rounds do.

use std::sync::atomic::{AtomicBool, Ordering};

use super::{
    DemotionStep, HolonomicRound, Lane, PreparedDae, ReductionEvent, ReductionObserver,
    demote_direct_state_with_observer, finalize_holonomic_outcome, holonomic_rounds,
    observed_failure, reduce_holonomic_constraint_with_observer, transformed_with_observer,
    unmatched_residue,
};
use crate::StructuralError;
use crate::incidence::ReusableIncidence;
use rumoca_ir_dae as dae;

/// Whether pass B may run on its own thread: not on a target without threads,
/// where spawning panics.
const THREADS: bool = cfg!(not(target_arch = "wasm32"));

/// Pass B's stack: the one the command thread runs the reduction on.
const PASS_B_STACK_BYTES: usize = 64 * 1024 * 1024;

/// The rounds after a singular first round of `model`.
pub(super) fn reduce_singular<'source>(
    model: &'source dae::Dae,
    singular: StructuralError,
    reusable: Option<ReusableIncidence>,
    observer: &mut impl ReductionObserver,
) -> Result<PreparedDae<'source>, StructuralError> {
    if observer.records_events()
        || !THREADS
        || !std::thread::available_parallelism().is_ok_and(|count| count.get() > 1)
    {
        return rounds(model, singular, reusable, observer, |observer| {
            reduce_holonomic_constraint_with_observer(model, |_| {}, observer)
        });
    }
    speculative_rounds(model, singular, reusable, observer, |cancelled| {
        holonomic_rounds(model, |_| {}, &mut (), cancelled)
    })
}

/// The rounds with pass B, `pass_b`, started on its own thread at once and
/// polling the cancel flag it is given.
pub(super) fn speculative_rounds<'source, O: ReductionObserver>(
    model: &'source dae::Dae,
    singular: StructuralError,
    reusable: Option<ReusableIncidence>,
    observer: &mut O,
    pass_b: impl Fn(&dyn Fn() -> bool) -> Result<Option<HolonomicRound>, StructuralError> + Sync,
) -> Result<PreparedDae<'source>, StructuralError> {
    let cancelled = AtomicBool::new(false);
    std::thread::scope(|scope| {
        // Set on every exit from the rounds, a panic in them included, so the
        // scope never waits on a pass B that is no longer wanted.
        let cancel = CancelOnDrop(&cancelled);
        let mut spawned = std::thread::Builder::new()
            .name("pristine-retry".into())
            .stack_size(PASS_B_STACK_BYTES)
            .spawn_scoped(scope, || pass_b(&|| cancelled.load(Ordering::Relaxed)))
            .ok();
        let outcome = rounds(model, singular, reusable, observer, |_| {
            let finished = match spawned.take() {
                Some(handle) => joined(handle)?,
                None => pass_b(&|| false)?,
            };
            let Some(round) = finished else {
                unreachable!("pass B is cancelled only after its one read point");
            };
            Ok(round)
        });
        drop(cancel);
        if let Some(handle) = spawned.take() {
            // Unread, so dropped whole: a result, an error or a panic alike.
            drop(handle.join());
        }
        outcome
    })
}

/// Sets its flag when dropped.
struct CancelOnDrop<'flag>(&'flag AtomicBool);

impl Drop for CancelOnDrop<'_> {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Relaxed);
    }
}

/// A spawned pass's result, with its panic resumed on the reading thread as
/// the sequential rounds would have raised it.
fn joined<T>(handle: std::thread::ScopedJoinHandle<'_, T>) -> T {
    match handle.join() {
        Ok(result) => result,
        Err(panic) => std::panic::resume_unwind(panic),
    }
}

/// Only a direct demotion makes pass A distinct from the pristine pass.
fn rounds<'source, O: ReductionObserver>(
    model: &'source dae::Dae,
    singular: StructuralError,
    mut current_reusable: Option<ReusableIncidence>,
    observer: &mut O,
    pristine: impl FnOnce(&mut O) -> Result<HolonomicRound, StructuralError>,
) -> Result<PreparedDae<'source>, StructuralError> {
    let mut residue =
        unmatched_residue(&singular).expect("singular system reports its unmatched residue");
    let mut demoted: Option<(dae::Dae, StructuralError)> = None;
    let mut round_number: u32 = 0;
    let blocked = loop {
        round_number += 1;
        let (current_model, current_error) = match &demoted {
            Some((reduced, error)) => (reduced, error),
            None => (model, &singular),
        };
        observer.observe(ReductionEvent::Round {
            lane: Lane::Direct,
            round: round_number,
            error: current_error,
        });
        let round = match demote_direct_state_with_observer(
            current_model,
            residue,
            &[],
            true,
            current_reusable.as_ref(),
            observer,
        ) {
            Ok(round) => round,
            Err(error) => return observed_failure(error, observer),
        };
        match round.step {
            None => break round.blocked,
            Some(DemotionStep::Sorted {
                dae, structural, ..
            }) => {
                return transformed_with_observer(dae, Vec::new(), structural, observer);
            }
            Some(DemotionStep::Reduced {
                dae,
                residue: next,
                error,
                reusable,
                ..
            }) => {
                residue = next;
                demoted = Some((dae, error));
                current_reusable = Some(reusable);
            }
        }
    };
    let demoted_blocked = if let Some((reduced, error)) = demoted {
        let round = match reduce_holonomic_constraint_with_observer(&reduced, |_| {}, observer) {
            Ok(round) => round,
            Err(error) => return observed_failure(error, observer),
        };
        if round.step.is_some() {
            return finalize_holonomic_outcome(round, blocked, singular, observer);
        }
        observer.discard_stalled(reduced, Vec::new(), &error);
        observer.observe(ReductionEvent::RetriedPristine {
            lane: Lane::Holonomic,
        });
        round.blocked
    } else {
        None
    };
    let mut holonomic = match pristine(observer) {
        Ok(round) => round,
        Err(error) => return observed_failure(error, observer),
    };
    holonomic.blocked = holonomic.blocked.or(demoted_blocked);
    finalize_holonomic_outcome(holonomic, blocked, singular, observer)
}

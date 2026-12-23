//! The reducer's rounds after a singular first round: the direct lane to a
//! fixed point, the holonomic lane on its result (pass A), and, when that
//! stalls on a demoted model, the holonomic lane again on the pristine model
//! (pass B).
//!
//! Pass B reads only the pristine model, never anything pass A computes; pass
//! A's outcome decides only whether B's result is used. So when the observer
//! records nothing (production's `()`), B starts on its own thread with the
//! rounds and its result is read exactly where the sequential rounds would
//! compute it: the output is the same function of the same input, and the
//! wall time of a model where both passes run drops by the shorter of them.
//! Every other exit sets B's cancel flag, which B polls before each holonomic
//! round, and then joins B and drops what it returns (a cancelled B returns
//! `None`, never a stalled round). The flag is set only after the one read
//! point has passed, so no cancelled or stale result can be read. An observer
//! that records events gets the sequential rounds, so the order it sees is
//! unchanged, and so does a target without threads (wasm32). B's thread gets
//! the stack the command thread has, since the reduction recurses deeply and
//! an overflow aborts rather than unwinds; if that thread cannot be started,
//! B runs where it is read, as the sequential rounds do.

use std::sync::atomic::{AtomicBool, Ordering};

use super::{
    DemotionStep, HolonomicRound, Lane, PreparedDae, ReductionEvent, ReductionObserver,
    demote_direct_state_with_observer, discard_demoted_dae, finalize_holonomic_outcome,
    holonomic_rounds, observed_failure, reduce_holonomic_constraint_with_observer,
    transformed_with_observer, unmatched_residue,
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
    if observer.records_events() || !THREADS {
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

/// The direct lane, then pass A, then pass B from `pristine` when A stalls on
/// a demoted model.
fn rounds<'source, O: ReductionObserver>(
    model: &'source dae::Dae,
    singular: StructuralError,
    mut current_reusable: Option<ReusableIncidence>,
    observer: &mut O,
    pristine: impl FnOnce(&mut O) -> Result<HolonomicRound, StructuralError>,
) -> Result<PreparedDae<'source>, StructuralError> {
    let mut residue =
        unmatched_residue(&singular).expect("singular system reports its unmatched residue");
    let mut demoted: Option<dae::Dae> = None;
    let mut demoted_error: Option<StructuralError> = None;
    let mut round_number: u32 = 0;
    let blocked = loop {
        round_number += 1;
        let current_model = demoted.as_ref().unwrap_or(model);
        let current_error = demoted_error.as_ref().unwrap_or(&singular);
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
                demoted_error = Some(error);
                demoted = Some(dae);
                current_reusable = Some(reusable);
            }
        }
    };
    let mut holonomic = match reduce_holonomic_constraint_with_observer(
        demoted.as_ref().unwrap_or(model),
        |_| {},
        observer,
    ) {
        Ok(round) => round,
        Err(error) => return observed_failure(error, observer),
    };
    if holonomic.step.is_none() && demoted.is_some() {
        discard_demoted_dae(demoted.take(), demoted_error.take(), observer);
        observer.observe(ReductionEvent::RetriedPristine {
            lane: Lane::Holonomic,
        });
        let pristine = match pristine(observer) {
            Ok(round) => round,
            Err(error) => return observed_failure(error, observer),
        };
        holonomic = HolonomicRound {
            step: pristine.step,
            blocked: pristine.blocked.or(holonomic.blocked),
        };
    }
    finalize_holonomic_outcome(holonomic, blocked, singular, observer)
}

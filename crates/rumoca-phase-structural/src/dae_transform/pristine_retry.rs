//! After a singular first round, demote directly to a fixed point. Try the
//! holonomic lane on the demoted model (pass A) only if there was a demotion.
//! With no demotion, run it on the pristine model; if A stalls, run it on the
//! pristine model again (pass B).
//!
//! Pass B reads only the pristine model, never anything pass A computes, and
//! it runs only where pass A has stalled on a demoted model. Before it runs,
//! the reducer asks its caller's `before_pass_b`: state selection tries its
//! failure branch there (inert states, derivative inputs, the formal path)
//! and stops the reducer when that branch finds a selection, so pass B runs
//! only for a model the failure branch cannot select. A model the direct
//! lane or pass A reduces never reaches that point, so its outcome does not
//! depend on the hook. Pass B starts only once it is known to be needed, on a
//! thread with the stack the command thread has, and is waited for at once:
//! a caller on a smaller stack (a pool or blocking thread) cannot overflow
//! there, since the reduction recurses deeply and an overflow aborts rather
//! than unwinds. With no demotion, the one pristine pass runs on that thread
//! too. On a target without threads (wasm32), or if that thread cannot
//! start, either runs where it is called.

use std::ops::ControlFlow;

use super::{
    DemotionStep, DiscardedInitialValue, HolonomicRound, Lane, PreparedDae, ReductionEvent,
    ReductionObserver, ReductionSource, demote_direct_state_from_source,
    finalize_holonomic_outcome, observed_failure, reduce_holonomic_constraint_with_observer,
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

/// The rounds after a singular first round of `model`: the direct lane, then
/// the holonomic lane on its result, then, when that stalls on a demoted model
/// and `before_pass_b` continues, pass B.
pub(super) fn reduce_singular<'source>(
    source: ReductionSource<'source>,
    singular: StructuralError,
    mut current_reusable: Option<ReusableIncidence>,
    observer: &mut impl ReductionObserver,
    before_pass_b: &mut dyn FnMut() -> ControlFlow<()>,
) -> Result<PreparedDae<'source>, StructuralError> {
    let model = source.model();
    let mut first = Some(source);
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
        // Only the first round inspects the pristine DAE. Each accepted
        // demotion replaces it and therefore needs its own facts.
        let current = first
            .take()
            .unwrap_or_else(|| ReductionSource::new(current_model));
        let round = match demote_direct_state_from_source(
            &current,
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
    let Some((reduced, error)) = demoted else {
        // The only holonomic pass reads the pristine model, as pass B does,
        // so it gets pass B's stack.
        let holonomic = match on_pass_b_stack(|| {
            reduce_holonomic_constraint_with_observer(model, |_| {}, observer)
        }) {
            Ok(round) => round,
            Err(error) => return observed_failure(error, observer),
        };
        return finalize_holonomic_outcome(holonomic, blocked, singular, observer);
    };
    let round = match reduce_holonomic_constraint_with_observer(&reduced, |_| {}, observer) {
        Ok(round) => round,
        Err(error) => return observed_failure(error, observer),
    };
    if round.step.is_some() {
        return finalize_holonomic_outcome(round, blocked, singular, observer);
    }
    if before_pass_b().is_break() {
        return stopped_before_pass_b(round.blocked, blocked, singular, observer);
    }
    observer.discard_stalled(reduced, Vec::new(), &error);
    observer.observe(ReductionEvent::RetriedPristine {
        lane: Lane::Holonomic,
    });
    let mut holonomic = match on_pass_b_stack(|| {
        reduce_holonomic_constraint_with_observer(model, |_| {}, observer)
    }) {
        Ok(round) => round,
        Err(error) => return observed_failure(error, observer),
    };
    holonomic.blocked = holonomic.blocked.or(round.blocked);
    finalize_holonomic_outcome(holonomic, blocked, singular, observer)
}

/// The end of a reducer its caller stops before pass B, which prepares the
/// model another way: the end of an exhausted reducer, with the stated initial
/// values the direct rounds (`outer_blocked`) and pass A (`pass_a_blocked`)
/// found they would discard. One of those makes the end today's refusal
/// (`DroppedStatedInitialValue`), never a singularity the caller would
/// prepare past; only a value pass B alone would have found stays unknown.
pub(super) fn stopped_before_pass_b(
    pass_a_blocked: Option<DiscardedInitialValue>,
    outer_blocked: Option<DiscardedInitialValue>,
    singular: StructuralError,
    observer: &mut impl ReductionObserver,
) -> Result<PreparedDae<'static>, StructuralError> {
    let exhausted = HolonomicRound {
        step: None,
        blocked: pass_a_blocked,
    };
    finalize_holonomic_outcome(exhausted, outer_blocked, singular, observer)
}

/// `pass_b` on a thread with [`PASS_B_STACK_BYTES`] of stack, waited for at
/// once, its panic resumed here; where it is called when there are no threads
/// or the thread cannot start.
pub(super) fn on_pass_b_stack<T: Send>(pass_b: impl FnOnce() -> T + Send) -> T {
    let slot = std::sync::Mutex::new(Some(pass_b));
    let run = || {
        let pass_b = slot
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
            .expect("pass B runs once");
        pass_b()
    };
    if !THREADS {
        return run();
    }
    std::thread::scope(|scope| {
        let spawned = std::thread::Builder::new()
            .name("pass-b".into())
            .stack_size(PASS_B_STACK_BYTES)
            .spawn_scoped(scope, run);
        match spawned {
            Ok(handle) => match handle.join() {
                Ok(result) => result,
                Err(panic) => std::panic::resume_unwind(panic),
            },
            Err(_) => run(),
        }
    })
}

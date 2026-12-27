//! Pass B on its own thread: the outcome is the sequential rounds' outcome,
//! and a pass B whose result is not needed is cancelled and never read.

use super::equalities::independent_holonomic_model;
use super::reduction_observation::assert_prepared_dae_matches;
use super::*;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

fn first_round(model: &dae::Dae) -> (StructuralError, Option<crate::incidence::ReusableIncidence>) {
    match structural_analysis_capturing(model, None, None) {
        (Err(error @ StructuralError::Singular { .. }), reusable) => (error, reusable),
        _ => panic!("the fixture's first round is singular"),
    }
}

/// The sequential rounds, as an observer that records events gets them.
fn sequential(model: &dae::Dae) -> Result<PreparedDae<'_>, StructuralError> {
    let (singular, reusable) = first_round(model);
    let mut recorder = observation::ReductionRecorder::default();
    crate::dae_transform::pristine_retry::reduce_singular(model, singular, reusable, &mut recorder)
}

/// Direct demotion sorts this fixture, so pass B's result is not needed. This B
/// waits for its cancel flag and then returns an error: were it read, the
/// outcome would be that error instead of the reduction.
#[test]
fn a_pass_b_that_is_not_needed_is_cancelled_and_never_read() {
    let model = constrained_state_model(false, FixtureFeatures::default()).0;
    let (singular, reusable) = first_round(&model);
    let saw_cancel = AtomicBool::new(false);
    let speculative = crate::dae_transform::pristine_retry::speculative_rounds(
        &model,
        singular,
        reusable,
        &mut (),
        |cancelled| {
            let start = Instant::now();
            while !cancelled() && start.elapsed() < Duration::from_secs(60) {
                std::thread::yield_now();
            }
            saw_cancel.store(cancelled(), Ordering::Relaxed);
            Err(StructuralError::EmptySystem)
        },
    )
    .expect("direct demotion sorts the fixture; the poisoned pass B is not read");
    assert!(saw_cancel.load(Ordering::Relaxed), "pass B is cancelled");
    let sequential = sequential(&model).expect("the sequential rounds reduce the fixture");
    assert_prepared_dae_matches(&sequential, &speculative);
}

/// A pass B that panics while direct demotion sorts is dropped unread: the outcome
/// is the sequential one, and the panic never reaches the caller.
#[test]
fn a_pass_b_panic_is_dropped_when_pass_b_is_not_needed() {
    let model = constrained_state_model(false, FixtureFeatures::default()).0;
    let (singular, reusable) = first_round(&model);
    let speculative = crate::dae_transform::pristine_retry::speculative_rounds(
        &model,
        singular,
        reusable,
        &mut (),
        |_| {
            panic!("pass B fails while direct demotion sorts");
        },
    )
    .expect("direct demotion sorts the fixture; the panicking pass B is not read");
    let sequential = sequential(&model).expect("the sequential rounds reduce the fixture");
    assert_prepared_dae_matches(&sequential, &speculative);
}

/// With no direct demotion, the pristine pass is the only holonomic pass.
/// An injected failure must reach the caller instead of being discarded in
/// favor of a duplicate reduction on the foreground thread.
#[test]
fn the_undemoted_model_uses_the_pristine_result() {
    let model = independent_holonomic_model();
    let (singular, reusable) = first_round(&model);
    let outcome = crate::dae_transform::pristine_retry::speculative_rounds(
        &model,
        singular,
        reusable,
        &mut (),
        |_| Err(StructuralError::EmptySystem),
    );
    assert!(matches!(outcome, Err(StructuralError::EmptySystem)));
    let ordinary = prepare_for_solve(&model).expect("the pristine pass reduces the fixture");
    let sequential = sequential(&model).expect("the sequential rounds reduce the fixture");
    assert_prepared_dae_matches(&sequential, &ordinary);
}

/// Pass A stalls on a demoted model here, so pass B's result is read: the
/// concurrent rounds end exactly as the sequential ones.
#[test]
fn a_needed_pass_b_gives_the_sequential_outcome() {
    let model = constrained_state_model(
        false,
        FixtureFeatures {
            holonomic: true,
            ..FixtureFeatures::default()
        },
    )
    .0;
    let (singular, reusable) = first_round(&model);
    let finished = AtomicBool::new(false);
    let speculative = crate::dae_transform::pristine_retry::speculative_rounds(
        &model,
        singular,
        reusable,
        &mut (),
        |cancelled| {
            let round = holonomic_rounds(&model, |_| {}, &mut (), cancelled);
            finished.store(matches!(round, Ok(Some(_))), Ordering::Relaxed);
            round
        },
    );
    assert!(finished.load(Ordering::Relaxed), "pass B ran to its end");
    assert_eq!(
        format!("{:?}", speculative.err()),
        format!("{:?}", sequential(&model).err()),
    );
}

/// A cancel flag already set stops the holonomic rounds before their first
/// round, as `None`, never as a stalled round.
#[test]
fn cancelled_holonomic_rounds_return_none() {
    let model = constrained_state_model(
        false,
        FixtureFeatures {
            holonomic: true,
            ..FixtureFeatures::default()
        },
    )
    .0;
    let round = holonomic_rounds(&model, |_| {}, &mut (), &|| true)
        .expect("a cancelled reduction raises nothing");
    assert!(round.is_none());
}

/// Pass B runs on the command thread's stack, not a default 2 MiB one: an
/// overflow there would abort the whole compile, which no panic handling can
/// catch.
#[test]
fn a_pass_b_gets_the_command_stack() {
    fn deep(levels: usize) -> usize {
        let frame = std::hint::black_box([levels as u8; 64 * 1024]);
        if levels == 0 {
            return usize::from(frame[0]);
        }
        deep(levels - 1) + usize::from(std::hint::black_box(&frame)[1])
    }
    let model = constrained_state_model(false, FixtureFeatures::default()).0;
    let (singular, reusable) = first_round(&model);
    let speculative = crate::dae_transform::pristine_retry::speculative_rounds(
        &model,
        singular,
        reusable,
        &mut (),
        |_| {
            // About 16 MiB of frames: far past a default thread stack.
            std::hint::black_box(deep(256));
            Err(StructuralError::EmptySystem)
        },
    )
    .expect("direct demotion sorts the fixture; pass B's error is not read");
    let sequential = sequential(&model).expect("the sequential rounds reduce the fixture");
    assert_prepared_dae_matches(&sequential, &speculative);
}

/// An observer that panics at the first event, standing for a panic in pass A.
struct PanicsInPassA;

impl ReductionObserver for PanicsInPassA {
    fn observe(&mut self, _: ReductionEvent<'_>) {
        panic!("pass A fails");
    }
}

/// A panic in pass A cancels pass B before the scope waits on it, and the
/// panic reaches the caller.
#[test]
fn a_pass_a_panic_cancels_pass_b() {
    let model = independent_holonomic_model();
    let (singular, reusable) = first_round(&model);
    let saw_cancel = AtomicBool::new(false);
    let start = Instant::now();
    let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        crate::dae_transform::pristine_retry::speculative_rounds(
            &model,
            singular,
            reusable,
            &mut PanicsInPassA,
            |cancelled| {
                let start = Instant::now();
                while !cancelled() && start.elapsed() < Duration::from_secs(60) {
                    std::thread::yield_now();
                }
                saw_cancel.store(cancelled(), Ordering::Relaxed);
                Err(StructuralError::EmptySystem)
            },
        )
        .map(drop)
    }));
    assert!(unwound.is_err(), "pass A's panic reaches the caller");
    assert!(saw_cancel.load(Ordering::Relaxed), "pass B is cancelled");
    assert!(
        start.elapsed() < Duration::from_secs(30),
        "the scope did not wait out pass B"
    );
}

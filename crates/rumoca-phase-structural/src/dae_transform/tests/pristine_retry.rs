//! Pass B and the hook before it: a reducer asks its caller only where pass
//! A has stalled on a demoted model, once, and a caller that stops it there
//! gets the reducer's singularity without pass B running.

use super::equalities::independent_holonomic_model;
use super::*;
use std::ops::ControlFlow;

fn first_round(model: &dae::Dae) -> (StructuralError, Option<crate::incidence::ReusableIncidence>) {
    match structural_analysis_capturing(model, None, None) {
        (Err(error @ StructuralError::Singular { .. }), reusable) => (error, reusable),
        _ => panic!("the fixture's first round is singular"),
    }
}

/// A fixture whose pass A stalls on a demoted model, so pass B runs.
fn pass_b_model() -> dae::Dae {
    constrained_state_model(
        false,
        FixtureFeatures {
            holonomic: true,
            ..FixtureFeatures::default()
        },
    )
    .0
}

/// The reducer on `model`, counting the calls of a hook that answers
/// `answer`, and whether pass B ran.
fn reduced(
    model: &dae::Dae,
    answer: ControlFlow<()>,
) -> (Result<PreparedDae<'_>, StructuralError>, usize, bool) {
    let (singular, reusable) = first_round(model);
    let mut asked = 0;
    let mut tally = ReductionTally::default();
    let outcome = crate::dae_transform::pristine_retry::reduce_singular(
        ReductionSource::new(model),
        singular,
        reusable,
        &mut tally,
        &mut || {
            asked += 1;
            answer
        },
    );
    (outcome, asked, tally.pristine_retried)
}

/// Direct demotion sorts this fixture: the hook is never asked, whatever it
/// would answer, so the outcome cannot depend on it.
#[test]
fn a_model_direct_demotion_sorts_never_asks_before_pass_b() {
    let model = constrained_state_model(false, FixtureFeatures::default()).0;
    let (outcome, asked, retried) = reduced(&model, ControlFlow::Break(()));
    outcome.expect("direct demotion sorts the fixture");
    assert_eq!(asked, 0);
    assert!(!retried);
}

/// With no direct demotion the pristine pass is the only holonomic pass, and
/// it reduces this fixture: the hook is never asked.
#[test]
fn an_undemoted_model_never_asks_before_pass_b() {
    let model = independent_holonomic_model();
    let (outcome, asked, retried) = reduced(&model, ControlFlow::Break(()));
    outcome.expect("the pristine pass reduces the fixture");
    assert_eq!(asked, 0);
    assert!(!retried);
}

/// Pass A stalls on a demoted model here: the hook is asked once, and when
/// it continues, pass B runs and the outcome is the one `prepare_for_solve`
/// gives, which never stops before pass B.
#[test]
fn a_hook_that_continues_runs_pass_b() {
    let model = pass_b_model();
    let (outcome, asked, retried) = reduced(&model, ControlFlow::Continue(()));
    assert_eq!(asked, 1);
    assert!(retried, "pass B runs");
    assert_eq!(
        format!("{:?}", outcome.err()),
        format!("{:?}", prepare_for_solve(&model).err()),
    );
}

/// A hook that stops the reducer before pass B gets the first round's
/// singularity, and pass B does not run.
#[test]
fn a_hook_that_breaks_ends_singular_without_pass_b() {
    let model = pass_b_model();
    let (singular, _) = first_round(&model);
    let (outcome, asked, retried) = reduced(&model, ControlFlow::Break(()));
    assert_eq!(asked, 1);
    assert!(!retried, "pass B does not run");
    assert_eq!(
        format!("{:?}", outcome.err()),
        format!("{:?}", Some(singular)),
    );
}

/// A stated initial value the reductions before the stop would discard.
fn discarded(variable: &str) -> DiscardedInitialValue {
    DiscardedInitialValue {
        variable: variable.to_string(),
        span: rumoca_core::Span::DUMMY,
    }
}

/// A reducer stopped before pass B keeps today's refusal for a stated
/// initial value pass A would discard: `DroppedStatedInitialValue`, which
/// state selection reports as it is, never the singularity it prepares past.
#[test]
fn a_stop_before_pass_b_keeps_pass_a_s_discarded_initial_value() {
    let model = pass_b_model();
    let (singular, _) = first_round(&model);
    let outcome = crate::dae_transform::pristine_retry::stopped_before_pass_b(
        Some(discarded("a")),
        None,
        singular,
        &mut ReductionTally::default(),
    );
    assert!(
        matches!(
            &outcome,
            Err(StructuralError::DroppedStatedInitialValue { variable, .. }) if variable == "a"
        ),
        "{:?}",
        outcome.err()
    );
}

/// The direct rounds' finding is kept the same way, and wins over pass A's,
/// as it does when pass B runs.
#[test]
fn a_stop_before_pass_b_keeps_the_direct_rounds_discarded_initial_value() {
    let model = pass_b_model();
    let (singular, _) = first_round(&model);
    let outcome = crate::dae_transform::pristine_retry::stopped_before_pass_b(
        Some(discarded("a")),
        Some(discarded("direct")),
        singular,
        &mut ReductionTally::default(),
    );
    assert!(
        matches!(
            &outcome,
            Err(StructuralError::DroppedStatedInitialValue { variable, .. }) if variable == "direct"
        ),
        "{:?}",
        outcome.err()
    );
}

/// With nothing found to discard, the stop ends in the singularity.
#[test]
fn a_stop_before_pass_b_with_nothing_discarded_ends_singular() {
    let model = pass_b_model();
    let (singular, _) = first_round(&model);
    let expected = format!("{singular:?}");
    let outcome = crate::dae_transform::pristine_retry::stopped_before_pass_b(
        None,
        None,
        singular,
        &mut ReductionTally::default(),
    );
    assert_eq!(format!("{:?}", outcome.err()), format!("Some({expected})"));
}

/// Pass B runs on the command thread's stack, not the caller's: an overflow
/// on a small pool or blocking thread would abort the whole compile, which no
/// panic handling can catch.
#[test]
fn pass_b_gets_the_command_stack() {
    fn deep(levels: usize) -> usize {
        let frame = std::hint::black_box([levels as u8; 64 * 1024]);
        if levels == 0 {
            return usize::from(frame[0]);
        }
        deep(levels - 1) + usize::from(std::hint::black_box(&frame)[1])
    }
    // A caller on a 2 MiB stack, as a blocking thread of an async runtime.
    let small = std::thread::Builder::new()
        .stack_size(2 * 1024 * 1024)
        .spawn(|| {
            // About 16 MiB of frames: far past the caller's stack.
            crate::dae_transform::pristine_retry::on_pass_b_stack(|| {
                std::hint::black_box(deep(256))
            })
        })
        .expect("the caller's thread starts");
    small.join().expect("pass B returns on its own stack");
}

/// A panic in pass B reaches the caller.
#[test]
fn a_pass_b_panic_reaches_the_caller() {
    let unwound = std::panic::catch_unwind(|| {
        crate::dae_transform::pristine_retry::on_pass_b_stack(|| panic!("pass B fails"))
    });
    assert!(unwound.is_err());
}

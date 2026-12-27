//! What an installed selection observer is shown (see [`super::trace`]).

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use super::loop_closure_tests::pendulum;
use super::trace::{
    SelectionCause, SelectionEvent, SelectionLane, SelectionOutcome, SelectionStep,
    install_selection_observer,
};
use super::*;

/// The events the selections in `run` show, in order.
fn observed(run: impl FnOnce()) -> Vec<SelectionEvent> {
    let events = Rc::new(RefCell::new(Vec::new()));
    let sink = Rc::clone(&events);
    let guard = install_selection_observer(move |event| sink.borrow_mut().push(*event));
    run();
    drop(guard);
    events.take()
}

fn finished(events: &[SelectionEvent]) -> Vec<SelectionStep> {
    events
        .iter()
        .filter_map(|event| match event {
            SelectionEvent::Finished(step) => Some(*step),
            SelectionEvent::Started { .. } => None,
        })
        .collect()
}

#[test]
fn a_redundant_loop_closure_shows_the_formal_path_and_no_reducer_lane() {
    let events = observed(|| {
        prepare(&pendulum(true), &HashMap::new()).expect("the closed pendulum prepares");
    });
    let step = SelectionStep {
        selection: 1,
        reducer: 1,
        cause: SelectionCause::Source,
        outcome: SelectionOutcome::LoopClosureFormal,
        tally: ReductionTally::default(),
    };
    assert_eq!(
        events,
        [
            SelectionEvent::Started {
                selection: 1,
                reducer: 1,
                cause: SelectionCause::Source,
            },
            SelectionEvent::Finished(step),
        ]
    );
    assert_eq!(step.lane(), SelectionLane::None);
}

#[test]
fn every_reducer_that_starts_finishes_and_each_selection_counts_its_own() {
    let model = pendulum(false);
    let events = observed(|| {
        prepare(&model, &HashMap::new()).expect("the constrained pendulum prepares");
        prepare(&model, &HashMap::new()).expect("and prepares again");
    });
    let started = events
        .iter()
        .filter(|event| matches!(event, SelectionEvent::Started { .. }))
        .count();
    let steps = finished(&events);
    let formal = |step: &&SelectionStep| {
        matches!(
            step.outcome,
            SelectionOutcome::FormalDelivered | SelectionOutcome::FormalDeclined
        )
    };
    assert_eq!(started, steps.iter().filter(|s| !formal(s)).count());
    let first: Vec<_> = steps.iter().filter(|s| s.selection == 1).collect();
    let second: Vec<_> = steps.iter().filter(|s| s.selection == 2).collect();
    assert!(!first.is_empty(), "the first selection ran a reducer");
    assert_eq!(first[0].reducer, 1);
    assert_eq!(first[0].cause, SelectionCause::Source);
    let chain = |steps: &[&SelectionStep]| {
        steps
            .iter()
            .map(|s| (s.reducer, s.cause, s.outcome, s.tally))
            .collect::<Vec<_>>()
    };
    assert_eq!(
        chain(&first),
        chain(&second),
        "the same model takes the same chain"
    );
}

#[test]
fn the_reducer_runs_the_same_with_and_without_an_observer() {
    let model = pendulum(false);
    let unobserved = prepare(&model, &HashMap::new())
        .expect("the constrained pendulum prepares")
        .integrated_names()
        .expect("its integrated names");
    let mut observed_names = None;
    let events = observed(|| {
        observed_names = Some(
            prepare(&model, &HashMap::new())
                .expect("the constrained pendulum prepares observed")
                .integrated_names()
                .expect("its integrated names"),
        );
    });
    assert_eq!(observed_names, Some(unobserved));
    let steps = finished(&events);
    let reducer = steps
        .iter()
        .find(|step| step.cause == SelectionCause::Source)
        .expect("the source reducer finished");
    if reducer.outcome != SelectionOutcome::NotSingular {
        assert!(
            reducer.tally.direct_rounds + reducer.tally.holonomic_rounds > 0,
            "a reducer past the first analysis entered a round: {reducer}"
        );
    }
}

#[test]
fn without_an_observer_nothing_is_shown_and_the_guard_restores_the_previous_one() {
    assert!(!trace::observed());
    let outer = Rc::new(RefCell::new(0_usize));
    let count = Rc::clone(&outer);
    let guard = install_selection_observer(move |_| *count.borrow_mut() += 1);
    let inner = observed(|| {
        prepare(&pendulum(true), &HashMap::new()).expect("the closed pendulum prepares");
    });
    assert_eq!(inner.len(), 2);
    assert_eq!(
        *outer.borrow(),
        0,
        "the inner observer replaced the outer one"
    );
    prepare(&pendulum(true), &HashMap::new()).expect("the closed pendulum prepares again");
    assert_eq!(*outer.borrow(), 2, "the outer observer is back");
    drop(guard);
    assert!(!trace::observed());
}

#[test]
fn a_step_reads_as_one_line() {
    let line = SelectionStep {
        selection: 1,
        reducer: 2,
        cause: SelectionCause::InertStatesDemoted,
        outcome: SelectionOutcome::Singular,
        tally: ReductionTally {
            direct_rounds: 46,
            holonomic_rounds: 1,
            direct_steps: 45,
            holonomic_steps: 0,
            pristine_retried: true,
        },
    }
    .to_string();
    assert_eq!(
        line,
        "selection=1 reducer=2 cause=inert_states_demoted outcome=singular \
         lane=holonomic_pristine direct_rounds=46 direct_steps=45 holonomic_rounds=1 \
         holonomic_steps=0"
    );
}

#[test]
fn the_lane_comes_from_the_reducers_own_steps() {
    let step = |outcome, tally| SelectionStep {
        selection: 1,
        reducer: 1,
        cause: SelectionCause::Source,
        outcome,
        tally,
    };
    let direct = ReductionTally {
        direct_rounds: 2,
        direct_steps: 1,
        ..ReductionTally::default()
    };
    let holonomic = ReductionTally {
        holonomic_rounds: 1,
        holonomic_steps: 1,
        ..direct
    };
    let pristine = ReductionTally {
        pristine_retried: true,
        ..direct
    };
    let none = ReductionTally::default();
    let cases = [
        (
            SelectionOutcome::SortedDirect,
            direct,
            SelectionLane::Direct,
        ),
        (
            SelectionOutcome::SortedDirect,
            holonomic,
            SelectionLane::Holonomic,
        ),
        (
            SelectionOutcome::SortedHolonomicReduced,
            holonomic,
            SelectionLane::Holonomic,
        ),
        (
            SelectionOutcome::SortedHolonomicRetained,
            pristine,
            SelectionLane::HolonomicPristine,
        ),
        (
            SelectionOutcome::DecisionFailed("ES010"),
            direct,
            SelectionLane::Direct,
        ),
        (SelectionOutcome::Singular, direct, SelectionLane::Holonomic),
        (
            SelectionOutcome::Singular,
            pristine,
            SelectionLane::HolonomicPristine,
        ),
        (SelectionOutcome::Failed("ES011"), none, SelectionLane::None),
        (SelectionOutcome::NotSingular, none, SelectionLane::None),
        (SelectionOutcome::FormalDelivered, none, SelectionLane::None),
        (
            SelectionOutcome::LoopClosureFormal,
            none,
            SelectionLane::None,
        ),
    ];
    for (outcome, tally, lane) in cases {
        assert_eq!(
            step(outcome, tally).lane(),
            lane,
            "{outcome:?} with {tally:?}"
        );
    }
}

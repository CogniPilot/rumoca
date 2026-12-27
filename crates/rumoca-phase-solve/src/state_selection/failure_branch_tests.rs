//! Which outcome of the failure branch stops a reducer before pass B: only a
//! selection. An error of the branch, or the formal path declining, lets pass
//! B run, since the branch's error is reported only where the reducer fails
//! too, as when the branch ran after it.

use std::collections::HashMap;

use super::loop_closure_tests::pendulum;
use super::*;

/// A selection the branch could return: the closed pendulum's.
fn a_selection() -> PreparedSelection<'static> {
    prepare_quotient(
        pendulum(true),
        &HashMap::new(),
        dae::InputInitializationPolicy::default(),
        SelectionCause::InertStatesDemoted,
    )
    .expect("the closed pendulum prepares")
}

#[test]
fn a_selection_of_the_branch_stops_the_reducer_before_pass_b() {
    assert!(FailureBranch::Prepared(Ok(a_selection())).selects());
    assert!(FailureBranch::Formal(Ok(Some(a_selection()))).selects());
}

#[test]
fn a_declining_formal_path_lets_pass_b_run() {
    assert!(!FailureBranch::Formal(Ok(None)).selects());
}

#[test]
fn an_error_of_the_branch_lets_pass_b_run() {
    assert!(!FailureBranch::Prepared(Err(StructuralError::EmptySystem)).selects());
    assert!(!FailureBranch::Formal(Err(StructuralError::EmptySystem)).selects());
}

//! Records how often a run solved its start again.
//!
//! MLS 3.7 §8.6: the initial equations hold together with the equations of a
//! `when initial()` and with the discrete values the start settles on. A start
//! solved before one of them moved is solved again. Only then can a branch
//! that was not selected in the first solve leave a value undetermined, so a
//! report over a library names the models in which that has to be looked at.

use std::cell::RefCell;

use rumoca_ir_solve as solve;
use serde::{Deserialize, Serialize};

/// The start solves a run repeated, and what made it repeat them.
#[derive(Debug, Clone, Default, Deserialize, PartialEq, Eq, Serialize)]
pub struct RepeatedStartSolves {
    /// How many times the start was solved again.
    pub count: u64,
    /// The declared values that had moved, each named once, in the order they
    /// were first seen. Generated memory has no declaration and is left out.
    pub moved: Vec<String>,
}

thread_local! {
    static REPEATED: RefCell<Option<RepeatedStartSolves>> = const { RefCell::new(None) };
}

/// Take what the runs on this thread recorded since the last take; `None` when
/// no start was solved again.
#[must_use]
pub fn take_repeated_start_solves() -> Option<RepeatedStartSolves> {
    REPEATED.take()
}

/// Record one repeated start solve, made because `now` moved from `before`.
pub(super) fn record(layout: &solve::VarLayout, before: &[f64], now: &[f64], tol: f64) {
    REPEATED.with_borrow_mut(|repeated| {
        let repeated = repeated.get_or_insert_default();
        repeated.count += 1;
        for (index, (&old, &new)) in before.iter().zip(now).enumerate() {
            if !crate::runtime_value_changed(old, new, tol) {
                continue;
            }
            match layout.scalar_name_for_slot(solve::scalar_slot_p(index)) {
                Some(name) if !repeated.moved.contains(&name) => repeated.moved.push(name),
                _ => {}
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Two declared values and one slot of generated memory.
    fn layout() -> solve::VarLayout {
        let bindings = [("locked", 0), ("mode", 2)]
            .map(|(name, index)| (name.into(), solve::scalar_slot_p(index)));
        solve::VarLayout::from_parts(bindings.into_iter().collect(), 0, 3)
    }

    #[test]
    fn a_repeated_start_names_each_declared_value_that_moved_once() {
        drop(take_repeated_start_solves());
        record(&layout(), &[0.0, 0.0, 3.0], &[1.0, 1.0, 3.0], 1e-9);
        record(&layout(), &[0.0, 0.0, 3.0], &[1.0, 0.0, 0.0], 1e-9);
        assert_eq!(
            take_repeated_start_solves(),
            Some(RepeatedStartSolves {
                count: 2,
                moved: vec!["locked".into(), "mode".into()],
            })
        );
        assert_eq!(take_repeated_start_solves(), None);
    }
}

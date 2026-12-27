//! Which reducers one state selection ran, and how each ended.
//!
//! A selection runs the ordinary reducer on its model and, when that fails,
//! again on a model with its inert states demoted or its input derivatives
//! added, and again after each hidden-dependence repair. A caller that wants
//! to see that chain installs an observer on its thread, as it installs a
//! compile phase observer, and is shown each reducer as it starts and ends.
//! With no observer installed nothing is kept; with one, the reduction runs
//! as it does without it (its steps are counted by a
//! [`rumoca_phase_structural::ReductionTally`], which keeps no event).

use std::cell::{Cell, RefCell};

use rumoca_phase_structural::ReductionTally;

type SelectionObserver = Box<dyn FnMut(&SelectionEvent)>;

thread_local! {
    static OBSERVER: RefCell<Option<SelectionObserver>> = const { RefCell::new(None) };
    static SELECTION: Cell<u32> = const { Cell::new(0) };
    static REDUCER: Cell<u32> = const { Cell::new(0) };
}

/// Why a reducer ran.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SelectionCause {
    /// The model as admitted.
    Source,
    /// The reducer before it failed; its inert states are now algebraic.
    InertStatesDemoted,
    /// The reducer before it failed; the model now has derivative inputs.
    InputDerivativesAdded,
    /// A selection succeeded and showed a hidden dependence; the repaired
    /// model is selected again.
    HiddenDependenceRepaired,
}

/// How one reducer ended, or the path taken after it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SelectionOutcome {
    /// A redundant loop closure on the source: the formal selection was
    /// built without running the reducer (SPEC_0053 §1).
    LoopClosureFormal,
    /// The first analysis sorted: no reduction was needed.
    NotSingular,
    /// The reducer sorted with direct steps only (no manifold).
    SortedDirect,
    /// The reducer sorted with a holonomic manifold, and its source
    /// coordinates were retained.
    SortedHolonomicRetained,
    /// The reducer sorted with a holonomic manifold, and the formal selection
    /// was delivered instead of its coordinates.
    SortedHolonomicReduced,
    /// The reducer sorted, and deciding between its coordinates and the
    /// formal selection failed, by the error's stable code.
    DecisionFailed(&'static str),
    /// The reducer ended structurally singular.
    Singular,
    /// The reducer failed with another error, by its stable code.
    Failed(&'static str),
    /// After a singular reducer with nothing to demote or add: the formal
    /// path delivered. Its seconds include the checks that found nothing to
    /// demote or add.
    FormalDelivered,
    /// After a singular reducer with nothing to demote or add: the formal
    /// path did not apply either. Its seconds include the same checks.
    FormalDeclined,
}

/// The lane that decided a reducer's outcome.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SelectionLane {
    /// No reducer lane ran (the source sorted, a loop closure decided, or
    /// this is the formal path).
    None,
    /// The direct lane sorted the system.
    Direct,
    /// The holonomic lane on the direct lane's result (pass A).
    Holonomic,
    /// The holonomic lane on the pristine model (pass B), read because pass
    /// A stalled on a demoted model.
    HolonomicPristine,
}

/// One reducer of one selection, or the formal path after it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SelectionStep {
    /// The selection on this thread since the observer was installed, from 1.
    pub selection: u32,
    /// The reducer's place in its selection's chain, from 1.
    pub reducer: u32,
    pub cause: SelectionCause,
    pub outcome: SelectionOutcome,
    /// The reducer's steps; zero for the outcomes that ran no reducer lane.
    pub tally: ReductionTally,
}

impl SelectionStep {
    /// The lane that decided [`Self::outcome`], read off the reducer's own
    /// steps: the pristine holonomic lane when it was read, the holonomic lane
    /// when it selected a step, the direct lane otherwise. A reducer that
    /// failed without sorting ended in the holonomic lane; one that entered no
    /// round, and the paths that run no reducer lane, have none.
    #[must_use]
    pub fn lane(&self) -> SelectionLane {
        let tally = &self.tally;
        let rounds = tally.direct_rounds + tally.holonomic_rounds;
        match self.outcome {
            SelectionOutcome::LoopClosureFormal
            | SelectionOutcome::NotSingular
            | SelectionOutcome::FormalDelivered
            | SelectionOutcome::FormalDeclined => SelectionLane::None,
            _ if tally.pristine_retried => SelectionLane::HolonomicPristine,
            SelectionOutcome::SortedDirect
            | SelectionOutcome::SortedHolonomicRetained
            | SelectionOutcome::SortedHolonomicReduced
            | SelectionOutcome::DecisionFailed(_) => {
                if tally.holonomic_steps > 0 {
                    SelectionLane::Holonomic
                } else {
                    SelectionLane::Direct
                }
            }
            SelectionOutcome::Singular | SelectionOutcome::Failed(_) if rounds == 0 => {
                SelectionLane::None
            }
            SelectionOutcome::Singular | SelectionOutcome::Failed(_) => SelectionLane::Holonomic,
        }
    }
}

/// What an installed observer is shown.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SelectionEvent {
    /// A reducer starts.
    Started {
        selection: u32,
        reducer: u32,
        cause: SelectionCause,
    },
    /// A reducer, or the formal path after a singular one, ended. The
    /// formal path ends without its own `Started`: it follows the singular
    /// reducer's end at once.
    Finished(SelectionStep),
}

/// `source`, `inert_states_demoted`, `input_derivatives_added` or
/// `hidden_dependence_repaired`.
impl std::fmt::Display for SelectionCause {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Source => "source",
            Self::InertStatesDemoted => "inert_states_demoted",
            Self::InputDerivativesAdded => "input_derivatives_added",
            Self::HiddenDependenceRepaired => "hidden_dependence_repaired",
        })
    }
}

/// `selection=1 reducer=2 cause=inert_states_demoted outcome=singular
/// lane=holonomic_pristine direct_rounds=46 direct_steps=45
/// holonomic_rounds=1 holonomic_steps=0`.
impl std::fmt::Display for SelectionStep {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "selection={} reducer={} cause={} outcome=",
            self.selection, self.reducer, self.cause
        )?;
        match self.outcome {
            SelectionOutcome::LoopClosureFormal => f.write_str("loop_closure_formal"),
            SelectionOutcome::NotSingular => f.write_str("not_singular"),
            SelectionOutcome::SortedDirect => f.write_str("sorted_direct"),
            SelectionOutcome::SortedHolonomicRetained => f.write_str("sorted_holonomic_retained"),
            SelectionOutcome::SortedHolonomicReduced => f.write_str("sorted_holonomic_reduced"),
            SelectionOutcome::DecisionFailed(code) => write!(f, "decision_failed:{code}"),
            SelectionOutcome::Singular => f.write_str("singular"),
            SelectionOutcome::Failed(code) => write!(f, "failed:{code}"),
            SelectionOutcome::FormalDelivered => f.write_str("formal_delivered"),
            SelectionOutcome::FormalDeclined => f.write_str("formal_declined"),
        }?;
        let lane = match self.lane() {
            SelectionLane::None => "none",
            SelectionLane::Direct => "direct",
            SelectionLane::Holonomic => "holonomic",
            SelectionLane::HolonomicPristine => "holonomic_pristine",
        };
        let tally = &self.tally;
        write!(
            f,
            " lane={lane} direct_rounds={} direct_steps={} holonomic_rounds={} holonomic_steps={}",
            tally.direct_rounds, tally.direct_steps, tally.holonomic_rounds, tally.holonomic_steps
        )
    }
}

/// Restores the observer installed before it when dropped.
pub struct SelectionObserverGuard {
    previous: Option<SelectionObserver>,
}

impl Drop for SelectionObserverGuard {
    fn drop(&mut self) {
        let previous = self.previous.take();
        OBSERVER.with(|slot| *slot.borrow_mut() = previous);
    }
}

/// Show `observer` every reducer the state selections on this thread run,
/// until the guard is dropped. Selections count from 1 again.
#[must_use = "the observer is removed when the guard is dropped"]
pub fn install_selection_observer(
    observer: impl FnMut(&SelectionEvent) + 'static,
) -> SelectionObserverGuard {
    SELECTION.set(0);
    REDUCER.set(0);
    let previous = OBSERVER.with(|slot| slot.borrow_mut().replace(Box::new(observer)));
    SelectionObserverGuard { previous }
}

/// Whether an observer is installed on this thread.
pub(super) fn observed() -> bool {
    OBSERVER.with(|slot| slot.try_borrow().is_ok_and(|observer| observer.is_some()))
}

fn show(event: &SelectionEvent) {
    OBSERVER.with(|slot| {
        // An observer that itself selects is not shown its own selections.
        if let Ok(mut observer) = slot.try_borrow_mut()
            && let Some(observer) = observer.as_mut()
        {
            observer(event);
        }
    });
}

/// A new selection begins: its reducers count from 1.
pub(super) fn begin_selection() {
    SELECTION.set(SELECTION.get().wrapping_add(1));
    REDUCER.set(0);
}

/// The next reducer of the current selection starts; its place in the chain.
pub(super) fn start_reducer(cause: SelectionCause) -> u32 {
    let reducer = REDUCER.get().wrapping_add(1);
    REDUCER.set(reducer);
    if observed() {
        show(&SelectionEvent::Started {
            selection: SELECTION.get(),
            reducer,
            cause,
        });
    }
    reducer
}

pub(super) fn finish(
    reducer: u32,
    cause: SelectionCause,
    outcome: SelectionOutcome,
    tally: ReductionTally,
) {
    if observed() {
        show(&SelectionEvent::Finished(SelectionStep {
            selection: SELECTION.get(),
            reducer,
            cause,
            outcome,
            tally,
        }));
    }
}

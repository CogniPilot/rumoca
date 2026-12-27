//! How far one reduction got, counted without changing how it runs.

use super::observation::{Lane, ReductionEvent, ReductionObserver};

/// The steps one reduction took on the thread that runs it.
///
/// The tally keeps no event, so the reduction runs exactly as production's
/// does: the holonomic lane on the pristine model (pass B) keeps its own
/// thread, and its steps are not counted; [`Self::pristine_retried`] says
/// whether its result was read.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ReductionTally {
    /// Direct-lane rounds entered, the one that stalled included.
    pub direct_rounds: u32,
    /// Holonomic rounds entered on the demoted model (pass A).
    pub holonomic_rounds: u32,
    /// Direct-state demotions the reduction selected.
    pub direct_steps: u32,
    /// Holonomic replacements selected on the demoted model (pass A).
    pub holonomic_steps: u32,
    /// Whether pass A stalled on a demoted model and the holonomic lane on
    /// the pristine model was read instead.
    pub pristine_retried: bool,
}

impl ReductionObserver for ReductionTally {
    fn observe(&mut self, event: ReductionEvent<'_>) {
        match event {
            ReductionEvent::Round {
                lane: Lane::Direct, ..
            } => self.direct_rounds += 1,
            ReductionEvent::Round {
                lane: Lane::Holonomic,
                ..
            } => self.holonomic_rounds += 1,
            ReductionEvent::Selected {
                lane: Lane::Direct, ..
            } => self.direct_steps += 1,
            ReductionEvent::Selected {
                lane: Lane::Holonomic,
                ..
            } => self.holonomic_steps += 1,
            ReductionEvent::RetriedPristine { .. } => self.pristine_retried = true,
            _ => {}
        }
    }

    fn records_events(&self) -> bool {
        false
    }
}

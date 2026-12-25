//! The state a simulation owns between row evaluations: its impure random
//! streams, never process-global.

use std::sync::{Arc, Mutex};

use crate::random_runtime::ImpureRandomState;

/// Reset process-global solve evaluator state before a simulation boundary.
pub fn clear_runtime_state() {}

#[derive(Clone, Default)]
pub struct SimulationRuntimeState {
    pub(super) impure_random: Arc<Mutex<ImpureRandomState>>,
}

/// Opaque continuation state for one solve evaluator instance.
///
/// The contents deliberately remain evaluator-owned: callers can only apply
/// them through [`SimulationRuntimeState::restore`].
#[derive(Clone)]
pub struct SimulationRuntimeStateSnapshot {
    impure_random: ImpureRandomState,
}

impl SimulationRuntimeState {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn clear(&self) {
        let mut state = self
            .impure_random
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        state.clear();
    }

    pub fn snapshot(&self) -> SimulationRuntimeStateSnapshot {
        let impure_random = self
            .impure_random
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .clone();
        SimulationRuntimeStateSnapshot { impure_random }
    }

    pub fn restore(&self, snapshot: &SimulationRuntimeStateSnapshot) {
        let mut state = self
            .impure_random
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        state.clone_from(&snapshot.impure_random);
    }

    pub fn matches_snapshot(&self, snapshot: &SimulationRuntimeStateSnapshot) -> bool {
        self.impure_random
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .bit_eq(&snapshot.impure_random)
    }
}

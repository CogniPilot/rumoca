//! Borrow immutable assigned-state payloads while leaving presence tests and
//! publication in their original operation order.
use serde::Serialize;

use super::super::{
    SolveAssignedStateOperation as State, SolveOperation, SolveRegisterHome, SolveRegisterId,
    SolveSpannedOperation, SolveStoragePlan, SolveValueType,
};

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub(super) struct AssignedPayloadBorrows {
    inputs: Vec<usize>,
    snapshots: Vec<usize>,
    projections: Vec<usize>,
}

impl AssignedPayloadBorrows {
    pub(super) fn of(
        register_types: &[SolveValueType],
        states: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        storage: &SolveStoragePlan,
    ) -> Self {
        if states.is_empty() {
            return Self::default();
        }
        let homes = storage.aliases().registers();
        let mut reused = vec![false; homes.len()];
        for home in homes {
            if let SolveRegisterHome::Register { register } = *home {
                reused[register] = true;
            }
        }
        // Every other home may share a slot or mutable storage. A private cell
        // without a second version stays unchanged until the region returns.
        let stable = |id: SolveRegisterId| {
            let index = id.index();
            register_types[index].scalar_count() > 1
                && homes[index] == SolveRegisterHome::Own
                && !reused[index]
        };
        let mut borrows = Self::default();
        for issued in operations {
            let SolveOperation::AssignedState { operation } = issued.operation() else {
                continue;
            };
            match *operation {
                // A captured state is immutable for the called region. Its
                // output states use fresh caller storage.
                State::Input { destination, .. }
                    if states[destination.index()].scalar_count() > 1 =>
                {
                    borrows.inputs.push(destination.index());
                }
                State::Present {
                    destination,
                    source,
                } if stable(source) => borrows.snapshots.push(destination.index()),
                State::ProjectChecked { destination, .. } if stable(destination) => {
                    borrows.projections.push(destination.index());
                }
                _ => {}
            }
        }
        borrows
    }

    pub(super) fn is_empty(&self) -> bool {
        self.inputs.is_empty() && self.snapshots.is_empty() && self.projections.is_empty()
    }
}

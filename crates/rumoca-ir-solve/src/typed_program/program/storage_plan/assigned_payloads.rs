//! Borrow immutable assigned-state payloads while leaving presence tests and
//! publication in their original operation order.
use serde::Serialize;
use std::collections::BTreeSet;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveAssignedStateOperation as State, SolveOperation, SolveRegisterHome, SolveRegisterId,
    SolveSpannedOperation, SolveValueType,
};

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub(super) struct AssignedPayloadBorrows {
    inputs: Vec<usize>,
    pub(super) read_inputs: BTreeSet<usize>,
    snapshots: Vec<usize>,
    projections: Vec<usize>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    publications: Vec<PrivatePublication>,
}

/// The sole stable producer may take a checked region's private payload slot.
/// Presence still publishes in order, and a failing region exposes no results.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct PrivatePublication {
    register: usize,
    output: usize,
}

impl AssignedPayloadBorrows {
    pub(super) fn of(
        register_types: &[SolveValueType],
        states: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        homes: &[SolveRegisterHome],
    ) -> Self {
        if states.is_empty() {
            return Self::default();
        }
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
        let reads = state_reads(states.len(), operations);
        let uses = RegisterUses::new(register_types.len(), operations);
        let mut sources = vec![None; states.len()];
        for (index, issued) in operations.iter().enumerate() {
            let SolveOperation::AssignedState { operation } = issued.operation() else {
                continue;
            };
            match *operation {
                // A captured state is immutable for the called region. Its
                // output states use fresh caller storage.
                State::Input { destination, input } => {
                    borrows.inputs.push(destination.index());
                    borrows
                        .read_inputs
                        .extend(reads[destination.index()].then_some(input));
                }
                State::Present {
                    destination,
                    source,
                } if stable(source) => {
                    borrows.snapshots.push(destination.index());
                    let producer = uses
                        .producer(source, index)
                        .map(|i| operations[i].operation());
                    let from_private_call = matches!(
                        producer,
                        Some(
                            SolveOperation::Call { .. }
                                | SolveOperation::Conditional { .. }
                                | SolveOperation::AssignedConditional { .. }
                        )
                    );
                    sources[destination.index()] = from_private_call.then_some(source.index());
                }
                State::Output { output, source } => {
                    borrows.publish_once(sources[source.index()], output);
                }
                State::ProjectChecked { destination, .. } if stable(destination) => {
                    borrows.projections.push(destination.index());
                }
                _ => {}
            }
        }
        borrows
    }

    fn publish_once(&mut self, source: Option<usize>, output: usize) {
        let Some(register) = source else { return };
        if self
            .publications
            .iter()
            .all(|entry| entry.register != register)
        {
            self.publications
                .push(PrivatePublication { register, output });
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.inputs.is_empty()
            && self.snapshots.is_empty()
            && self.projections.is_empty()
            && self.publications.is_empty()
    }

    pub(super) fn publications(&self) -> impl Iterator<Item = (usize, usize)> + '_ {
        self.publications
            .iter()
            .map(|publication| (publication.register, publication.output))
    }
}

/// Read demand follows the checked child interfaces, including the guard of
/// a zero-trip loop. A call crosses the owner boundary, so keep its complete
/// state tuple. Neither absence nor a presence-only test licenses speculation.
fn state_reads(count: usize, operations: &[SolveSpannedOperation]) -> Vec<bool> {
    let mut reads = vec![false; count];
    for issued in operations {
        match issued.operation() {
            SolveOperation::AssignedState { operation } => match operation {
                State::IsPresent { source, .. }
                | State::ProjectChecked { source, .. }
                | State::Output { source, .. } => reads[source.index()] = true,
                State::AllPresent { sources, .. } => {
                    for state in sources {
                        reads[state.index()] = true;
                    }
                }
                State::Absent { .. } | State::Present { .. } | State::Input { .. } => {}
            },
            SolveOperation::Call {
                state_arguments, ..
            } => {
                for state in state_arguments {
                    reads[state.index()] = true;
                }
            }
            SolveOperation::AssignedConditional { program } => {
                include_region(&mut reads, program.state_captures(), program.if_true());
                include_region(&mut reads, program.state_captures(), program.if_false());
            }
            SolveOperation::Fold {
                state_captures,
                transition,
                continuation,
                ..
            } => {
                include_region(&mut reads, state_captures, transition);
                if let Some(guard) = continuation {
                    include_region(&mut reads, state_captures, guard);
                }
            }
            _ => {}
        }
    }
    reads
}

fn include_region(
    reads: &mut [bool],
    captures: &[super::super::SolveAssignedStateId],
    region: &super::super::SolveProgramRegion,
) {
    for input in region.body().storage_plan().read_assigned_inputs() {
        reads[captures[input].index()] = true;
    }
}

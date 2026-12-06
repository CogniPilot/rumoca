//! A checked assigned conditional's two regions share one typed call frame.

use serde::Serialize;

use super::super::SolveOperation;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", content = "id", rename_all = "snake_case")]
enum Cell {
    Register(usize),
    Present(usize),
    Payload(usize),
}

/// Argument order is fixed by the region interface. Both arms consume the
/// same cells, so the dispatch can branch to either known body directly.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct AssignedDispatch {
    condition: usize,
    inputs: Vec<Cell>,
    outputs: Vec<Cell>,
}

impl AssignedDispatch {
    pub(super) fn of(operation: &SolveOperation) -> Option<Self> {
        let SolveOperation::AssignedConditional { program } = operation else {
            return None;
        };
        let inputs = program
            .captures()
            .iter()
            .map(|register| Cell::Register(register.index()))
            .chain(
                program
                    .state_captures()
                    .iter()
                    .flat_map(|state| [Cell::Present(state.index()), Cell::Payload(state.index())]),
            )
            .collect();
        let outputs = program
            .destinations()
            .iter()
            .map(|register| Cell::Register(register.index()))
            .chain(
                program
                    .state_destinations()
                    .iter()
                    .flat_map(|state| [Cell::Present(state.index()), Cell::Payload(state.index())]),
            )
            .collect();
        Some(Self {
            condition: program.condition().index(),
            inputs,
            outputs,
        })
    }
}

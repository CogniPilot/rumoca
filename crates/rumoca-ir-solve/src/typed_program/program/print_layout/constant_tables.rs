//! Read-only literal aggregates that can use static data across calls.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::literals::Literal;
use super::super::{SolveOperation, SolveRegisterId, TypedProgram};
use crate::SolveValueKind;

#[derive(Debug, Clone, Default, Serialize)]
pub(super) struct ConstantTables {
    values: BTreeMap<usize, Box<[SolveValueKind]>>,
    omitted_registers: BTreeMap<usize, bool>,
}

impl ConstantTables {
    pub(super) fn of(program: &TypedProgram) -> Self {
        const MIN_TABLE_CELLS: usize = 16;
        if program
            .register_types()
            .iter()
            .all(|value_type| value_type.scalar_count() < MIN_TABLE_CELLS as u32)
        {
            return Self::default();
        }
        let operations = program.operations();
        let count = program.register_types().len();
        let literals = program.literals_before(operations.len());
        let candidates = literals.iter().enumerate().filter_map(|(id, literal)| {
            let Some(Literal::Table(values)) = literal else {
                return None;
            };
            (values.len() >= MIN_TABLE_CELLS).then_some((id, values))
        });
        let mut candidates = candidates.peekable();
        if candidates.peek().is_none() {
            return Self::default();
        }
        let mut readers = vec![0; count];
        let mut immutable = vec![true; count];
        for issued in operations {
            let op = issued.operation();
            op.visit_input_registers(|register| {
                readers[register.index()] += 1;
                immutable[register.index()] &= reads_without_taking_storage(op, register);
            });
        }

        let mut plan = Self::default();
        // Larger packed arrays with readers that only borrow them need no
        // live frame cells. Keep immutable data private to the declaring body.
        for (id, values) in candidates {
            if immutable[id] && readers[id] > 0 {
                plan.values.insert(id, values.as_ref().into());
            }
        }
        if plan.values.is_empty() {
            return plan;
        }

        // Walk back through the now-unused constructors. Shared operands
        // retain their operations whenever another reader survives.
        let mut reads = readers.clone();
        for issued in operations.iter().rev() {
            let op = issued.operation();
            let destination = match op {
                SolveOperation::Constant { destination, .. }
                | SolveOperation::Fill { destination, .. }
                | SolveOperation::Binary { destination, .. }
                | SolveOperation::ProjectElement { destination, .. }
                | SolveOperation::Convert { destination, .. }
                | SolveOperation::ConstructAggregate { destination, .. }
                | SolveOperation::Select { destination, .. } => destination.index(),
                _ => continue,
            };
            if literals[destination].is_some()
                && readers[destination] > 0
                && reads[destination] == 0
            {
                plan.values.remove(&destination);
                plan.omitted_registers.insert(destination, true);
            } else if !plan.values.contains_key(&destination) {
                continue;
            }
            op.visit_input_registers(|register| reads[register.index()] -= 1);
        }
        plan
    }
}

fn reads_without_taking_storage(op: &SolveOperation, register: SolveRegisterId) -> bool {
    match op {
        SolveOperation::ProjectElement { aggregate, .. }
        | SolveOperation::ProjectElementDynamic { aggregate, .. }
        | SolveOperation::ProjectSlice { aggregate, .. }
        | SolveOperation::ProjectView { aggregate, .. }
        | SolveOperation::SelectElement { aggregate, .. } => *aggregate == register,
        // Store copies the value into its slot. The literal's storage does
        // not become the slot, even if the slot is updated later.
        SolveOperation::Store { source, .. } => *source == register,
        // Typed callees borrow arguments. Only their distinct result registers
        // receive writes, even when a callee updates its own copy of an input.
        SolveOperation::Call { .. } => true,
        SolveOperation::Map { captures, .. } => captures.contains(&register),
        SolveOperation::Fold {
            initial, captures, ..
        } => !initial.contains(&register) && captures.contains(&register),
        _ => false,
    }
}

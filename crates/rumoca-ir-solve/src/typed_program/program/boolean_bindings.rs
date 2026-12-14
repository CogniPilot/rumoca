//! Bind known scalar Boolean inputs without changing a callable interface.

use std::collections::BTreeMap;

use super::{
    SolveOperation, SolveSlot, SolveSlotAccess, SolveStorageClass, SolveValue, TypedProgram,
};
use crate::{SolvePureCallOwnerId, SolveScalarType, SolveValueKind};

/// The value a caller proves for one input ordinal of a typed call.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, serde::Serialize)]
pub struct SolveBooleanInput {
    pub input: usize,
    pub value: bool,
}

impl TypedProgram {
    /// Ordered literal Boolean arguments for every call in this SSA body.
    /// An empty list records a call with no literal Boolean arguments.
    /// Arguments still run, including those the callee binds to constants.
    pub fn literal_boolean_call_inputs(&self) -> BTreeMap<usize, Vec<SolveBooleanInput>> {
        let mut calls = BTreeMap::new();
        self.visit_boolean_call_inputs(|position, _, inputs| {
            calls.insert(position, inputs);
        });
        calls
    }

    pub(in crate::typed_program) fn visit_boolean_call_inputs(
        &self,
        mut visit: impl FnMut(usize, SolvePureCallOwnerId, Vec<SolveBooleanInput>),
    ) {
        let mut values = BTreeMap::new();
        for (position, op) in self.operations().iter().enumerate() {
            if let SolveOperation::Constant { destination, value } = op.operation()
                && let SolveValueKind::Boolean(value) = value.kind()
            {
                values.insert(destination.index(), value);
            }
            let SolveOperation::Call {
                owner, arguments, ..
            } = op.operation()
            else {
                continue;
            };
            if values.is_empty() {
                visit(position, *owner, Vec::new());
                continue;
            }
            let inputs = arguments
                .iter()
                .enumerate()
                .filter_map(|(input, register)| {
                    values
                        .get(&register.index())
                        .map(|&value| SolveBooleanInput { input, value })
                })
                .collect::<Vec<_>>();
            visit(position, *owner, inputs);
        }
    }

    /// A body for a call whose input bindings were proved by the caller.
    /// Replacing an input load leaves register types, effects, and spans intact.
    pub fn bind_boolean_inputs(&self, inputs: &[SolveBooleanInput]) -> Option<Self> {
        let mut bindings = BTreeMap::new();
        for input in inputs {
            let slot = self.boolean_input_slot(input.input)?;
            if bindings.insert(slot.id().index(), input.value).is_some() {
                return None;
            }
        }
        let mut operations = self.operations().to_vec();
        for op in &mut operations {
            let SolveOperation::Load { slot, destination } = op.operation else {
                continue;
            };
            if let Some(&value) = bindings.get(&slot.index()) {
                op.operation = SolveOperation::Constant {
                    destination,
                    value: SolveValue::boolean(value),
                };
            }
        }
        Some(Self::assemble(
            self.arithmetic(),
            self.slots().to_vec(),
            self.register_types().to_vec(),
            (
                self.runtime_tensor_count(),
                self.runtime_tensor_results().to_vec(),
            ),
            operations,
            self.assigned_states.clone(),
        ))
    }

    pub fn boolean_input_slot(&self, input: usize) -> Option<&SolveSlot> {
        self.slots()
            .iter()
            .filter(|slot| slot.storage() == SolveStorageClass::Input)
            .nth(input)
            .filter(|slot| {
                slot.access() == SolveSlotAccess::ReadOnly
                    && slot.value_type().element_type() == SolveScalarType::Boolean
                    && slot.value_type().dimensions().is_empty()
            })
    }
}

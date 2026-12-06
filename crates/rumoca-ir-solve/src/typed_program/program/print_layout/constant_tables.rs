//! Read-only literal aggregates that can use static data across calls.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::{SolveOperation, SolveRegisterId, TypedProgram};
use crate::{SolveConversionOperator, SolveRealFormat, SolveScalarType, SolveValueKind};

#[derive(Debug, Clone, Default, Serialize)]
pub(super) struct ConstantTables {
    values: BTreeMap<usize, Box<[SolveValueKind]>>,
    omitted_registers: BTreeMap<usize, bool>,
}

#[derive(Clone)]
enum Literal {
    Scalar(SolveValueKind),
    Table(Box<[SolveValueKind]>),
}

impl Literal {
    fn as_slice(&self) -> &[SolveValueKind] {
        match self {
            Self::Scalar(value) => std::slice::from_ref(value),
            Self::Table(values) => values,
        }
    }
}

impl ConstantTables {
    pub(super) fn of(program: &TypedProgram) -> Self {
        let operations = program.operations();
        let count = program.register_types().len();
        let mut readers = vec![0; count];
        let mut immutable = vec![true; count];
        let mut literals = vec![None; count];
        for issued in operations {
            let op = issued.operation();
            op.visit_input_registers(|register| {
                readers[register.index()] += 1;
                immutable[register.index()] &= reads_without_taking_storage(op, register);
            });
            match op {
                SolveOperation::Constant { destination, value } if finite_literal(value.kind()) => {
                    literals[destination.index()] = Some(Literal::Scalar(value.kind()));
                }
                SolveOperation::Convert {
                    destination,
                    operator: SolveConversionOperator::IntegerToReal,
                    operand,
                } => {
                    literals[destination.index()] = exact_integer_literal(
                        literals[operand.index()].as_ref(),
                        program.register_types()[destination.index()].element_type(),
                    );
                }
                SolveOperation::ConstructAggregate {
                    destination,
                    elements,
                } if elements.iter().all(|id| literals[id.index()].is_some()) => {
                    let values = elements
                        .iter()
                        .flat_map(|id| literals[id.index()].as_ref().unwrap().as_slice())
                        .copied()
                        .collect();
                    literals[destination.index()] = Some(Literal::Table(values));
                }
                _ => {}
            }
        }

        let mut plan = Self::default();
        // Larger packed arrays with readers that only borrow them need no
        // live frame cells. Keep immutable data private to the declaring body.
        for (id, literal) in literals.iter().enumerate() {
            if immutable[id]
                && readers[id] > 0
                && let Some(Literal::Table(values)) = literal
                && values.len() >= 16
            {
                plan.values.insert(id, values.clone());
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
                | SolveOperation::Convert { destination, .. }
                | SolveOperation::ConstructAggregate { destination, .. } => destination.index(),
                _ => continue,
            };
            if plan.values.contains_key(&destination) {
                op.visit_input_registers(|register| reads[register.index()] -= 1);
            } else if literals[destination].is_some()
                && readers[destination] > 0
                && reads[destination] == 0
            {
                plan.omitted_registers.insert(destination, true);
                op.visit_input_registers(|register| reads[register.index()] -= 1);
            }
        }
        plan
    }
}

fn exact_integer_literal(source: Option<&Literal>, target: SolveScalarType) -> Option<Literal> {
    let Some(Literal::Scalar(SolveValueKind::Integer(value))) = source else {
        return None;
    };
    let bits = match target {
        SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        } if value.unsigned_abs() <= 1 << 24 => SolveValueKind::Real32((*value as f32).to_bits()),
        SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        } if value.unsigned_abs() <= 1 << 53 => SolveValueKind::Real64((*value as f64).to_bits()),
        _ => return None,
    };
    Some(Literal::Scalar(bits))
}

fn finite_literal(value: SolveValueKind) -> bool {
    match value {
        SolveValueKind::Real32(bits) => f32::from_bits(bits).is_finite(),
        SolveValueKind::Real64(bits) => f64::from_bits(bits).is_finite(),
        SolveValueKind::Integer(_) | SolveValueKind::Boolean(_) => true,
    }
}

fn reads_without_taking_storage(op: &SolveOperation, register: SolveRegisterId) -> bool {
    match op {
        SolveOperation::ProjectElement { aggregate, .. }
        | SolveOperation::ProjectElementDynamic { aggregate, .. }
        | SolveOperation::ProjectSlice { aggregate, .. }
        | SolveOperation::ProjectView { aggregate, .. }
        | SolveOperation::SelectElement { aggregate, .. } => *aggregate == register,
        SolveOperation::Map { captures, .. } => captures.contains(&register),
        SolveOperation::Fold {
            initial, captures, ..
        } => !initial.contains(&register) && captures.contains(&register),
        _ => false,
    }
}

//! Exact SSA literal values shared by layout proofs and constant storage.
use super::{SolveOperation, TypedProgram};
use crate::{SolveConversionOperator, SolveRealFormat, SolveScalarType, SolveValueKind};
use std::sync::Arc;

#[derive(Clone, PartialEq, Eq)]
pub(super) enum Literal {
    Scalar(SolveValueKind),
    Table(Arc<[SolveValueKind]>),
}

impl Literal {
    fn as_slice(&self) -> &[SolveValueKind] {
        match self {
            Self::Scalar(value) => std::slice::from_ref(value),
            Self::Table(values) => values,
        }
    }
}

/// Record an aggregate's table when every element is a literal; otherwise
/// record nothing, as for any other operation.
fn record_aggregate(
    literals: &mut [Option<Literal>],
    destination: usize,
    elements: impl Iterator<Item = usize>,
) {
    if let Some(table) = aggregate_literal(elements, literals) {
        literals[destination] = Some(table);
    }
}

/// The table of an aggregate whose elements are all literals, in order.
fn aggregate_literal(
    elements: impl Iterator<Item = usize>,
    literals: &[Option<Literal>],
) -> Option<Literal> {
    let parts = elements
        .map(|index| literals[index].as_ref())
        .collect::<Option<Vec<_>>>()?;
    Some(Literal::Table(
        parts
            .into_iter()
            .flat_map(Literal::as_slice)
            .copied()
            .collect(),
    ))
}

impl TypedProgram {
    pub(super) fn literals_before(&self, before: usize) -> Vec<Option<Literal>> {
        let mut literals = vec![None; self.register_types().len()];
        for issued in self.operations().iter().take(before) {
            match issued.operation() {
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
                        self.register_types()[destination.index()].element_type(),
                    );
                }
                SolveOperation::ConstructAggregate {
                    destination,
                    elements,
                } => record_aggregate(
                    &mut literals,
                    destination.index(),
                    elements.iter().map(|id| id.index()),
                ),
                // Select is eager. Its operands and condition still run.
                // Compare literal bits, including the sign of zero.
                SolveOperation::Select {
                    destination,
                    if_true,
                    if_false,
                    ..
                } if literals[if_true.index()] == literals[if_false.index()] => {
                    literals[destination.index()] = literals[if_true.index()].clone();
                }
                _ => {}
            }
        }
        literals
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

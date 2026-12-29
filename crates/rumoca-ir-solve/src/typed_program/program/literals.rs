//! Exact SSA literal values shared by layout proofs and constant storage.
use std::sync::Arc;

use super::real_facts::shape::{self, Source, row_major_offset};
use super::{SolveOperation, SolveRegisterId, TypedProgram};
use crate::{
    SolveBinaryOperator, SolveConversionOperator, SolveRealFormat, SolveScalarType, SolveValueKind,
    fold_scalar_binary,
};

#[derive(Clone, PartialEq, Eq)]
pub(super) enum Literal {
    Scalar(SolveValueKind),
    Table(Arc<[SolveValueKind]>),
    // Keep fill compact even for tensors too large to materialize.
    IntegerFill(i64),
}

impl Literal {
    fn as_slice(&self) -> Option<&[SolveValueKind]> {
        match self {
            Self::Scalar(value) => Some(std::slice::from_ref(value)),
            Self::Table(values) => Some(values),
            Self::IntegerFill(_) => None,
        }
    }

    fn integer_at(&self, index: usize) -> Option<i64> {
        match self {
            Self::IntegerFill(value) => Some(*value),
            Self::Table(values) => match values.get(index)? {
                SolveValueKind::Integer(value) => Some(*value),
                _ => None,
            },
            _ => None,
        }
    }
}

// Fold only checked lanes of an explicitly sized table. Two compact fills
// must never cause a dense allocation, even if the operation is constant.
fn integer_table(
    element: SolveScalarType,
    operator: SolveBinaryOperator,
    lhs: &Literal,
    rhs: &Literal,
    remaining: &mut usize,
) -> Option<Literal> {
    let ((Literal::Table(values), _) | (_, Literal::Table(values))) = (lhs, rhs) else {
        return None;
    };
    if !matches!(element, SolveScalarType::Integer(_)) {
        return None;
    }
    *remaining = remaining.checked_sub(values.len())?;
    let entries = (0..values.len()).map(|i| {
        let operands = (lhs.integer_at(i)?, rhs.integer_at(i)?);
        fold_scalar_binary(element, operator, operands).map(SolveValueKind::Integer)
    });
    Some(Literal::Table(entries.collect::<Option<_>>()?))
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
        .map(|index| literals[index].as_ref()?.as_slice())
        .collect::<Option<Vec<_>>>()?;
    Some(Literal::Table(
        parts.into_iter().flatten().copied().collect(),
    ))
}

impl TypedProgram {
    pub(super) fn literals_before(&self, before: usize) -> Vec<Option<Literal>> {
        let mut literals = vec![None; self.register_types().len()];
        // Explicit references can pay for copying a concatenation. They must
        // not increase the work allowed for arithmetic or integer widening.
        let mut remaining = before.saturating_mul(4);
        let mut concat_remaining = remaining;
        for issued in self.operations().iter().take(before) {
            self.record_literal(
                issued.operation(),
                &mut literals,
                &mut remaining,
                &mut concat_remaining,
            );
        }
        literals
    }

    fn concatenated_literals(
        &self,
        literals: &[Option<Literal>],
        destination: SolveRegisterId,
        axis: u32,
        operands: &[SolveRegisterId],
        remaining: &mut usize,
    ) -> Option<Literal> {
        let types = self.register_types();
        let count = types[destination.index()].scalar_count() as usize;
        if count == 0
            || count > *remaining
            || operands.iter().any(|id| {
                literals[id.index()]
                    .as_ref()
                    .and_then(Literal::as_slice)
                    .is_none()
            })
        {
            return None;
        }
        *remaining -= count;
        let sources = shape::concatenate(types, destination, axis as usize, operands)?;
        let cells = sources.into_iter().map(|source| {
            let Source::Element(id, offset) = source else {
                return None;
            };
            literals[id.index()]
                .as_ref()?
                .as_slice()?
                .get(offset)
                .copied()
        });
        Some(Literal::Table(cells.collect::<Option<_>>()?))
    }

    fn record_literal(
        &self,
        operation: &SolveOperation,
        literals: &mut [Option<Literal>],
        remaining: &mut usize,
        concat_remaining: &mut usize,
    ) {
        match operation {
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
                    remaining,
                );
            }
            SolveOperation::ConstructAggregate {
                destination,
                elements,
            } => {
                // Explicit cells also occupy space in the program, even when
                // a repeated scalar needs just one constant register.
                *concat_remaining = concat_remaining.saturating_add(elements.len());
                record_aggregate(
                    literals,
                    destination.index(),
                    elements.iter().map(|id| id.index()),
                );
            }
            SolveOperation::Concatenate {
                destination,
                axis,
                operands,
            } => {
                // Count the operand list just as for an aggregate. A matrix
                // of explicit rows may store each cell once in its row and
                // once in the result. Repeating one row N times still only
                // contributes N references, regardless of the row width.
                *concat_remaining =
                    concat_remaining.saturating_add(operands.len().saturating_mul(2));
                literals[destination.index()] = self.concatenated_literals(
                    literals,
                    *destination,
                    *axis,
                    operands,
                    concat_remaining,
                );
            }
            SolveOperation::Fill { destination, value } => {
                if let Some(Literal::Scalar(SolveValueKind::Integer(n))) = literals[value.index()] {
                    literals[destination.index()] = Some(Literal::IntegerFill(n));
                }
            }
            SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                if let (Some(left), Some(right)) = (&literals[lhs.index()], &literals[rhs.index()])
                {
                    let ty = self.register_types()[destination.index()].element_type();
                    literals[destination.index()] =
                        integer_table(ty, *operator, left, right, remaining);
                }
            }
            SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                if let Some(Literal::Table(values)) = &literals[aggregate.index()] {
                    let dims = self.register_types()[aggregate.index()].dimensions();
                    let offset = row_major_offset(dims, indices.iter().copied().map(i64::from));
                    literals[destination.index()] = offset
                        .and_then(|i| values.get(i))
                        .copied()
                        .map(Literal::Scalar);
                }
            }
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
}

fn exact_integer_literal(
    source: Option<&Literal>,
    target: SolveScalarType,
    remaining: &mut usize,
) -> Option<Literal> {
    let convert = |value| exact_integer_value(value, target);
    match source? {
        Literal::Scalar(value) => convert(*value).map(Literal::Scalar),
        Literal::Table(values) => {
            *remaining = remaining.checked_sub(values.len())?;
            let entries = values.iter().copied().map(convert);
            Some(Literal::Table(entries.collect::<Option<_>>()?))
        }
        Literal::IntegerFill(_) => None,
    }
}

fn exact_integer_value(value: SolveValueKind, target: SolveScalarType) -> Option<SolveValueKind> {
    let SolveValueKind::Integer(value) = value else {
        return None;
    };
    match target {
        SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
        } if value.unsigned_abs() <= 1 << 24 => {
            Some(SolveValueKind::Real32((value as f32).to_bits()))
        }
        SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        } if value.unsigned_abs() <= 1 << 53 => {
            Some(SolveValueKind::Real64((value as f64).to_bits()))
        }
        _ => None,
    }
}

fn finite_literal(value: SolveValueKind) -> bool {
    match value {
        SolveValueKind::Real32(bits) => f32::from_bits(bits).is_finite(),
        SolveValueKind::Real64(bits) => f64::from_bits(bits).is_finite(),
        SolveValueKind::Integer(_) | SolveValueKind::Boolean(_) => true,
    }
}

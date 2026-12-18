//! Evaluate a row update's elementwise value inside the update's own loop.
//!
//! `A[i, :] := A[i, :] - s * A[j, :]` lowers to two row views of `A`, a
//! scale, a subtraction and the update, and a printer that stores every
//! register runs five loops through four temporaries. When those operations
//! sit directly before the update, each result is read once by the next, and
//! every row view reads the updated aggregate along the update's own span,
//! the plan issues the value as one expression per element: the update's loop
//! reads both rows at element `k`, combines them with the same operators in the
//! same order and writes element `k`. The result is bit-identical. Real
//! arithmetic cannot fault, so the only checks are the views' coordinate
//! checks, issued here in their original order to run before the update's own.
//!
//! Every row of the expression reads the aggregate at the update's element
//! `k`, so writing the result in the aggregate's own storage is exact even
//! when a read row is the updated row: element `k` is read before it is
//! written and no later element reads it. The omitted operations are adjacent
//! to the update, so no other operation runs between their reads and the
//! update, and no broadcast scalar can share the aggregate's storage.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveBinaryOperator, SolveOperation as Op, SolveRegisterId as Register, SolveSpannedOperation,
    SolveTensorViewAxis as Axis, SolveValueType,
};
use crate::{SolveRealFormat, SolveScalarType};

/// The longest chain issued as one expression.
const MAX_FUSED_OPERATIONS: usize = 16;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Default)]
pub(in crate::typed_program::program) struct RowUpdates {
    /// Per update operation: its fused value.
    kernels: BTreeMap<usize, RowUpdate>,
    /// The operations each kernel evaluates in place; printers skip them.
    omitted_operations: Vec<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct RowUpdate {
    /// Coordinate checks of the omitted row views, in their original order.
    checks: Vec<Check>,
    value: Expression,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Check {
    index: usize,
    extent: u32,
}

/// The value of element `k` of the update's span.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Expression {
    /// Element `origin + k` of the aggregate's row at the one-based
    /// coordinates `base`, each scaled by its row-major stride.
    Row {
        aggregate: usize,
        base: Vec<Stride>,
        origin: u32,
    },
    /// Element zero of a scalar register, for every `k`.
    Broadcast { register: usize },
    Binary {
        operator: SolveBinaryOperator,
        lhs: Box<Self>,
        rhs: Box<Self>,
    },
    /// `aggregate * scalar`, in that operand order.
    Scale { aggregate: Box<Self>, scalar: usize },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Stride {
    register: usize,
    stride: u64,
}

impl RowUpdates {
    pub(in crate::typed_program::program) fn of(
        types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
    ) -> Self {
        let mut rows = Self::default();
        let uses = RegisterUses::new(types.len(), operations);
        for (update, issued) in operations.iter().enumerate() {
            let Op::UpdateView {
                aggregate,
                value,
                axes,
                ..
            } = issued.operation()
            else {
                continue;
            };
            let Some(span) = RowSpan::of(types, *aggregate, axes) else {
                continue;
            };
            let mut chain = Chain {
                types,
                operations,
                uses: &uses,
                span,
                omitted: Vec::new(),
                checks: Vec::new(),
            };
            let Some(value) = chain.value(*value, update) else {
                continue;
            };
            if !chain.adjacent_to(update) {
                continue;
            }
            chain.checks.sort_by_key(|(operation, _)| *operation);
            rows.omitted_operations.extend(&chain.omitted);
            rows.kernels.insert(
                update,
                RowUpdate {
                    checks: chain.checks.into_iter().map(|(_, check)| check).collect(),
                    value,
                },
            );
        }
        rows.omitted_operations.sort_unstable();
        rows
    }

    pub(super) fn is_empty(&self) -> bool {
        self.kernels.is_empty()
    }

    /// Each omitted operation with the update that evaluates it. Its operands
    /// are read there, so their storage must live until that update: the
    /// fusion plan extends their last reads, and aliases and frame cells
    /// follow.
    pub(in crate::typed_program::program) fn deferred(
        &self,
    ) -> impl Iterator<Item = (usize, usize)> + '_ {
        self.omitted_operations.iter().filter_map(|&omitted| {
            let (&update, _) = self.kernels.range(omitted + 1..).next()?;
            Some((omitted, update))
        })
    }
}

/// The updated aggregate, its shape, and the update's trailing span.
#[derive(Clone, Copy)]
struct RowSpan<'a> {
    aggregate: Register,
    shape: &'a [u32],
    origin: u32,
    extent: u32,
}

impl<'a> RowSpan<'a> {
    /// A binary64 aggregate updated along one trailing span at scalar
    /// coordinates on every leading axis.
    fn of(types: &'a [SolveValueType], aggregate: Register, axes: &[Axis]) -> Option<Self> {
        let value_type = types.get(aggregate.index())?;
        let shape = value_type.dimensions();
        let (Axis::Span { origin, extent }, leading) = axes.split_last()? else {
            return None;
        };
        (binary64(value_type)
            && axes.len() == shape.len()
            && *extent > 0
            && leading.iter().all(|axis| matches!(axis, Axis::Index(_))))
        .then_some(Self {
            aggregate,
            shape,
            origin: *origin,
            extent: *extent,
        })
    }

    /// The row a view of the aggregate reads along the same span.
    fn row(self, aggregate: Register, axes: &[Axis]) -> Option<(Expression, Vec<Check>)> {
        let (Axis::Span { origin, extent }, leading) = axes.split_last()? else {
            return None;
        };
        if aggregate != self.aggregate
            || axes.len() != self.shape.len()
            || (*origin, *extent) != (self.origin, self.extent)
        {
            return None;
        }
        let mut base = Vec::with_capacity(leading.len());
        let mut checks = Vec::with_capacity(leading.len());
        for (axis, coordinate) in leading.iter().enumerate() {
            let Axis::Index(register) = coordinate else {
                return None;
            };
            let stride = self.shape[axis + 1..]
                .iter()
                .try_fold(1u64, |product, &extent| {
                    product.checked_mul(u64::from(extent))
                })?;
            base.push(Stride {
                register: register.index(),
                stride,
            });
            checks.push(Check {
                index: register.index(),
                extent: self.shape[axis],
            });
        }
        let row = Expression::Row {
            aggregate: aggregate.index(),
            base,
            origin: self.origin,
        };
        Some((row, checks))
    }
}

struct Chain<'a> {
    types: &'a [SolveValueType],
    operations: &'a [SolveSpannedOperation],
    uses: &'a RegisterUses,
    span: RowSpan<'a>,
    omitted: Vec<usize>,
    checks: Vec<(usize, Check)>,
}

impl Chain<'_> {
    /// The expression of `register`, read only by operation `consumer`, as
    /// element `k` of the span.
    fn value(&mut self, register: Register, consumer: usize) -> Option<Expression> {
        if self.omitted.len() >= MAX_FUSED_OPERATIONS || !self.uses.only_used_at(register, consumer)
        {
            return None;
        }
        let producer = self.uses.producer(register, consumer)?;
        let value_type = self.types.get(register.index())?;
        if !binary64(value_type) || value_type.scalar_count() != self.span.extent {
            return None;
        }
        self.omitted.push(producer);
        Some(match self.operations[producer].operation() {
            Op::ProjectView {
                aggregate, axes, ..
            } => {
                let (row, checks) = self.span.row(*aggregate, axes)?;
                self.checks
                    .extend(checks.into_iter().map(|check| (producer, check)));
                row
            }
            Op::Binary {
                operator, lhs, rhs, ..
            } if arithmetic(*operator) => {
                let lhs = self.value(*lhs, producer)?;
                let rhs = self.value(*rhs, producer)?;
                Expression::Binary {
                    operator: *operator,
                    lhs: Box::new(lhs),
                    rhs: Box::new(rhs),
                }
            }
            Op::BroadcastBinary {
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
                ..
            } if arithmetic(*operator) => {
                let element = self.value(*aggregate, producer)?;
                let broadcast = self.scalar(*scalar)?;
                let (lhs, rhs) = if *scalar_on_lhs {
                    (broadcast, element)
                } else {
                    (element, broadcast)
                };
                Expression::Binary {
                    operator: *operator,
                    lhs: Box::new(lhs),
                    rhs: Box::new(rhs),
                }
            }
            Op::Scale {
                aggregate, scalar, ..
            } => {
                let aggregate = self.value(*aggregate, producer)?;
                let Expression::Broadcast { register: scalar } = self.scalar(*scalar)? else {
                    return None;
                };
                Expression::Scale {
                    aggregate: Box::new(aggregate),
                    scalar,
                }
            }
            _ => return None,
        })
    }

    /// A binary64 scalar read at element zero; it cannot share the
    /// aggregate's storage.
    fn scalar(&self, register: Register) -> Option<Expression> {
        let value_type = self.types.get(register.index())?;
        (binary64(value_type) && value_type.scalar_count() == 1).then_some(Expression::Broadcast {
            register: register.index(),
        })
    }

    /// Whether the omitted operations are exactly the ones before `update`.
    fn adjacent_to(&self, update: usize) -> bool {
        let mut omitted = self.omitted.clone();
        omitted.sort_unstable();
        omitted.dedup();
        omitted.len() == self.omitted.len()
            && omitted
                .iter()
                .rev()
                .enumerate()
                .all(|(distance, &operation)| operation + distance + 1 == update)
    }
}

/// Arithmetic whose C spelling is one infix operator that cannot fault.
const fn arithmetic(operator: SolveBinaryOperator) -> bool {
    matches!(
        operator,
        SolveBinaryOperator::Add
            | SolveBinaryOperator::Subtract
            | SolveBinaryOperator::Multiply
            | SolveBinaryOperator::Divide
    )
}

fn binary64(value_type: &SolveValueType) -> bool {
    matches!(
        value_type.element_type(),
        SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
            ..
        }
    )
}

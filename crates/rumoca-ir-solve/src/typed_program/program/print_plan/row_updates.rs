//! Evaluate a row update's elementwise value inside the update's own loop.
//!
//! `A[i, :] := A[i, :] - s * A[j, :]` lowers to two row views of `A`, a
//! scale, a subtraction and the update, and a printer that stores every
//! register runs five loops through four temporaries. When those operations
//! sit directly before the update and every vector among them is an
//! elementwise function of rows along the update's own span, the plan issues
//! them as one loop over element `k`: it evaluates the operations at `k` in
//! their original order and writes element `k`. The result is bit-identical.
//! Real arithmetic cannot fault, so the only checks are the views' and the
//! updates' coordinate checks, issued in their original order before the loop.
//!
//! The run may hold earlier updates too. A directional elimination updates
//! `A` and then its tangent `dA` from the same pivot row of `A`. Its loop
//! reads both rows of both matrices at `k`, then writes `A` and `dA` at `k`.
//!
//! Evaluating the run element by element is exact because every view and
//! every update of the run addresses `origin + k` of a row of an aggregate of
//! one type. Two such accesses reach the same cell only at the same `k`, and
//! the loop performs the accesses at one `k` in program order. This holds
//! even when a read row is an updated row, or when an update writes the cells
//! its aggregate is read from. A vector the run defines is read only by the
//! run. A value read once is issued inside its reader's expression, unless an
//! earlier update of the run falls between them. Any other value read by the
//! run is a local of the loop. Scalars come from before the run.
//!
//! Only the run's last update is printed. Each omitted operation's operands
//! live until it, and so does the destination of each earlier update. An
//! earlier update's aggregate is a read-only view of an input buffer. No
//! update takes its cells, so extending those reads costs no in-place update.
//!
//! Storage must plan with these extended lifetimes. Frame cells do: they
//! are requested from `fusion.last_reads()`, which includes each loop's `reads`.
//! Only the fmi3 templates print row updates today. Any other storage plan
//! that comes to print them, such as embedded-c-galec's frame pools, must
//! read the same extended reads, or a destination may take cells that the
//! loop still reads.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveBinaryOperator, SolveOperation as Op, SolveRegisterId as Register, SolveSpannedOperation,
    SolveTensorViewAxis as Axis, SolveValueType,
};
use crate::{SolveRealFormat, SolveScalarType};

/// The longest run issued as one loop, its last update included.
const MAX_FUSED_OPERATIONS: usize = 16;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Default)]
pub(in crate::typed_program::program) struct RowUpdates {
    /// Per last update of a run: its fused loop.
    kernels: BTreeMap<usize, RowUpdate>,
    /// The operations each kernel evaluates in place; printers skip them.
    omitted_operations: Vec<usize>,
    /// Each register the loops read or write, with the last update it must
    /// live to.
    #[serde(skip)]
    reads: Vec<(Register, usize)>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct RowUpdate {
    /// Coordinate checks of the omitted views and updates, in their original
    /// order.
    checks: Vec<Check>,
    /// Locals and earlier updates at element `k`, in their original order.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    steps: Vec<Step>,
    value: Expression,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Check {
    index: usize,
    extent: u32,
}

/// One statement of the loop at element `k`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Step {
    /// Element `k` of a register read more than once, or read after an
    /// earlier update of the run.
    Local { register: usize, value: Expression },
    /// Element `k` of an earlier update: `target` is the destination's row.
    Store {
        update: usize,
        destination: usize,
        aggregate: usize,
        target: Expression,
        value: Expression,
    },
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
    /// A local of the loop, issued by an earlier step.
    Local { register: usize },
    Binary {
        operator: SolveBinaryOperator,
        lhs: Box<Self>,
        rhs: Box<Self>,
    },
    /// `aggregate * scalar`, in that operand order.
    Scale { aggregate: Box<Self>, scalar: usize },
}

impl Expression {
    /// The same row of `aggregate`, an aggregate of the same type.
    fn of(self, aggregate: Register) -> Self {
        match self {
            Self::Row { base, origin, .. } => Self::Row {
                aggregate: aggregate.index(),
                base,
                origin,
            },
            other => other,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Stride {
    register: usize,
    stride: u64,
}

impl RowUpdates {
    /// `views` marks the registers that read an input buffer in place.
    pub(in crate::typed_program::program) fn of(
        types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        views: &[bool],
    ) -> Self {
        let mut rows = Self::default();
        let uses = RegisterUses::new(types.len(), operations);
        let mut claimed = vec![false; operations.len()];
        for update in (0..operations.len()).rev() {
            let Op::UpdateView {
                aggregate, axes, ..
            } = operations[update].operation()
            else {
                continue;
            };
            if claimed[update] {
                continue;
            }
            let Some(span) = RowSpan::of(types, *aggregate, axes) else {
                continue;
            };
            let run = Run {
                types,
                operations,
                uses: &uses,
                views,
                span,
                update,
            };
            let Some(start) = run.start() else {
                continue;
            };
            let Some(kernel) = run.kernel(start) else {
                continue;
            };
            rows.reads.extend(run.reads(start));
            claimed[start..update].fill(true);
            rows.omitted_operations.extend(start..update);
            rows.kernels.insert(update, kernel);
        }
        rows.omitted_operations.sort_unstable();
        rows
    }

    pub(super) fn is_empty(&self) -> bool {
        self.kernels.is_empty()
    }

    /// Whether a fused loop prints update `operation`: as its run's last
    /// update, or as an earlier update the loop writes at element `k`. Its
    /// value register is then never stored, so only a printer that writes
    /// the loop's element expression may give the update a destination.
    pub(in crate::typed_program::program) fn claims(&self, operation: usize) -> bool {
        self.kernels.contains_key(&operation) || self.omitted_operations.contains(&operation)
    }

    /// Each register a loop reads or writes, with the operation it must live
    /// to: the fusion plan extends its last read there, and aliases and frame
    /// cells follow.
    pub(in crate::typed_program::program) fn reads(
        &self,
    ) -> impl Iterator<Item = (Register, usize)> + '_ {
        self.reads.iter().copied()
    }
}

/// The updated aggregate, its shape, and the update's trailing span.
#[derive(Clone, Copy)]
struct RowSpan<'a> {
    value_type: &'a SolveValueType,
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
            value_type,
            shape,
            origin: *origin,
            extent: *extent,
        })
    }

    /// The row a view or update of an aggregate of the updated type addresses
    /// along the same span.
    fn row(
        self,
        types: &[SolveValueType],
        aggregate: Register,
        axes: &[Axis],
    ) -> Option<(Expression, Vec<Check>)> {
        let (Axis::Span { origin, extent }, leading) = axes.split_last()? else {
            return None;
        };
        if types.get(aggregate.index()) != Some(self.value_type)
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

/// The operations before one update that its loop may evaluate.
struct Run<'a> {
    types: &'a [SolveValueType],
    operations: &'a [SolveSpannedOperation],
    uses: &'a RegisterUses,
    views: &'a [bool],
    span: RowSpan<'a>,
    update: usize,
}

impl Run<'_> {
    /// The first operation of the longest closed run before the update.
    fn start(&self) -> Option<usize> {
        let Op::UpdateView {
            aggregate, value, ..
        } = self.operations[self.update].operation()
        else {
            return None;
        };
        let mut start = self.update;
        while start > 0 && self.update - start < MAX_FUSED_OPERATIONS && self.elementwise(start - 1)
        {
            start -= 1;
        }
        // The updated aggregate comes from before the run.
        if let Some(producer) = self.uses.producer(*aggregate, self.update) {
            start = start.max(producer + 1);
        }
        while let Some(open) =
            (start..self.update).find(|&operation| !self.closed(start, operation))
        {
            start = open + 1;
        }
        let value_inside = self
            .uses
            .producer(*value, self.update)
            .is_some_and(|producer| producer >= start);
        (start < self.update && value_inside).then_some(start)
    }

    /// Whether operation `index` produces a binary64 vector along the span,
    /// elementwise in rows along the span and scalars.
    fn elementwise(&self, index: usize) -> bool {
        match self.operations[index].operation() {
            Op::ProjectView {
                destination,
                aggregate,
                axes,
            } => self.vector(*destination) && self.span.row(self.types, *aggregate, axes).is_some(),
            Op::Binary {
                destination,
                operator,
                ..
            } => arithmetic(*operator) && self.vector(*destination),
            Op::BroadcastBinary {
                destination,
                operator,
                scalar,
                ..
            } => arithmetic(*operator) && self.vector(*destination) && self.scalar(*scalar),
            Op::Scale {
                destination,
                scalar,
                ..
            } => self.vector(*destination) && self.scalar(*scalar),
            Op::Fill { destination, value } => self.vector(*destination) && self.scalar(*value),
            Op::UpdateView {
                aggregate,
                value,
                axes,
                ..
            } => {
                self.views.get(aggregate.index()) == Some(&true)
                    && self.vector(*value)
                    && self.span.row(self.types, *aggregate, axes).is_some()
            }
            _ => false,
        }
    }

    /// Whether operation `index`, before the last update of the run starting
    /// at `start`, reads its vectors from the run and its aggregates and
    /// scalars from before it, and defines a value only the run reads.
    fn closed(&self, start: usize, index: usize) -> bool {
        let inside = |register: Register| {
            self.uses
                .producer(register, index)
                .is_some_and(|producer| producer >= start)
        };
        let outside = |register: Register| !inside(register);
        let operation = self.operations[index].operation();
        let reads_closed = match operation {
            Op::ProjectView { aggregate, .. } => outside(*aggregate),
            Op::Binary { lhs, rhs, .. } => inside(*lhs) && inside(*rhs),
            Op::BroadcastBinary {
                aggregate, scalar, ..
            }
            | Op::Scale {
                aggregate, scalar, ..
            } => inside(*aggregate) && outside(*scalar),
            Op::Fill { value, .. } => outside(*value),
            Op::UpdateView {
                aggregate, value, ..
            } => outside(*aggregate) && inside(*value) && !self.updated_later(*aggregate, index),
            _ => false,
        };
        // An earlier update's destination is read after the run; a read
        // inside it would project an aggregate the run defines.
        reads_closed
            && (matches!(operation, Op::UpdateView { .. })
                || self
                    .destination(index)
                    .is_some_and(|defined| self.read_only_by_run(defined, index)))
    }

    /// Each register the loop of the run from `start` reads, with the
    /// operation it must live to. The loop runs at the last update, so its
    /// reads live to it, and so do the earlier updates' destinations it
    /// writes. An earlier update's aggregate is read in place up to that
    /// update and no further: it is an input view with no cells to reuse,
    /// and its own update may then be the in-place one the program plans.
    fn reads(&self, start: usize) -> Vec<(Register, usize)> {
        let mut reads = Vec::new();
        for index in start..self.update {
            let operation = self.operations[index].operation();
            operation.visit_input_registers(|register| {
                let point = self.update_of(register, start).unwrap_or(self.update);
                reads.push((register, point));
            });
            if let Op::UpdateView { destination, .. } = operation {
                reads.push((*destination, self.update));
            }
        }
        reads
    }

    /// The earlier update of the run from `start` that updates `aggregate`.
    fn update_of(&self, aggregate: Register, start: usize) -> Option<usize> {
        (start..self.update).find(|&earlier| {
            matches!(self.operations[earlier].operation(), Op::UpdateView { aggregate: updated, .. } if *updated == aggregate)
        })
    }

    /// Whether a later update of the run updates `aggregate` too.
    fn updated_later(&self, aggregate: Register, index: usize) -> bool {
        self.operations[index + 1..=self.update]
            .iter()
            .any(|issued| matches!(issued.operation(), Op::UpdateView { aggregate: other, .. } if *other == aggregate))
    }

    fn read_only_by_run(&self, register: Register, producer: usize) -> bool {
        self.uses
            .readers(register)
            .iter()
            .all(|&reader| reader > producer && reader <= self.update)
    }

    fn destination(&self, index: usize) -> Option<Register> {
        let mut destination = None;
        self.operations[index]
            .operation()
            .visit_output_registers(|register| destination = Some(register));
        destination
    }

    /// The loop of the run from `start`.
    fn kernel(&self, start: usize) -> Option<RowUpdate> {
        let mut local = BTreeMap::new();
        for index in start..self.update {
            if matches!(self.operations[index].operation(), Op::UpdateView { .. }) {
                continue;
            }
            let register = self.destination(index)?;
            let readers = self.uses.readers(register);
            let inlined = match readers {
                [] => continue,
                [reader] => !self.operations[index + 1..*reader]
                    .iter()
                    .any(|issued| matches!(issued.operation(), Op::UpdateView { .. })),
                _ => false,
            };
            if !inlined {
                local.insert(register.index(), index);
            }
        }
        let mut checks = Vec::new();
        let mut steps = Vec::new();
        for index in start..self.update {
            match self.operations[index].operation() {
                Op::ProjectView {
                    aggregate, axes, ..
                } => {
                    let (_, row_checks) = self.span.row(self.types, *aggregate, axes)?;
                    checks.extend(row_checks);
                }
                Op::UpdateView {
                    destination,
                    aggregate,
                    value,
                    axes,
                } => {
                    let (row, row_checks) = self.span.row(self.types, *aggregate, axes)?;
                    checks.extend(row_checks);
                    steps.push(Step::Store {
                        update: index,
                        destination: destination.index(),
                        aggregate: aggregate.index(),
                        target: row.of(*destination),
                        value: self.value(*value, &local)?,
                    });
                }
                _ => {}
            }
            if let Some(register) = self.destination(index)
                && local.contains_key(&register.index())
            {
                steps.push(Step::Local {
                    register: register.index(),
                    value: self.definition(index, &local)?,
                });
            }
        }
        let Op::UpdateView { value, .. } = self.operations[self.update].operation() else {
            return None;
        };
        Some(RowUpdate {
            checks,
            steps,
            value: self.value(*value, &local)?,
        })
    }

    /// Element `k` of a register the run defines.
    fn value(&self, register: Register, local: &BTreeMap<usize, usize>) -> Option<Expression> {
        if local.contains_key(&register.index()) {
            return Some(Expression::Local {
                register: register.index(),
            });
        }
        let producer = self.uses.producer(register, self.update)?;
        self.definition(producer, local)
    }

    /// Element `k` of operation `index`'s result.
    fn definition(&self, index: usize, local: &BTreeMap<usize, usize>) -> Option<Expression> {
        Some(match self.operations[index].operation() {
            Op::ProjectView {
                aggregate, axes, ..
            } => self.span.row(self.types, *aggregate, axes)?.0,
            Op::Binary {
                operator, lhs, rhs, ..
            } => Expression::Binary {
                operator: *operator,
                lhs: Box::new(self.value(*lhs, local)?),
                rhs: Box::new(self.value(*rhs, local)?),
            },
            Op::BroadcastBinary {
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
                ..
            } => {
                let element = self.value(*aggregate, local)?;
                let broadcast = Expression::Broadcast {
                    register: scalar.index(),
                };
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
            } => Expression::Scale {
                aggregate: Box::new(self.value(*aggregate, local)?),
                scalar: scalar.index(),
            },
            Op::Fill { value, .. } => Expression::Broadcast {
                register: value.index(),
            },
            _ => return None,
        })
    }

    /// A binary64 vector along the span.
    fn vector(&self, register: Register) -> bool {
        self.types.get(register.index()).is_some_and(|value_type| {
            binary64(value_type) && value_type.scalar_count() == self.span.extent
        })
    }

    /// A binary64 scalar.
    fn scalar(&self, register: Register) -> bool {
        self.types
            .get(register.index())
            .is_some_and(|value_type| binary64(value_type) && value_type.scalar_count() == 1)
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

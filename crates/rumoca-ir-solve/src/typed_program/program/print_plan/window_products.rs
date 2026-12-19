//! Update a matrix window by a product of two windows, in place.
//!
//! `M[w] := M[w] - A[wa] * B[wb]`, the trailing update of a blocked
//! factorization, lowers to three window views, a product, an elementwise
//! subtraction and the update. A printer that stores every register copies
//! each view out, allocates the product and the difference, and copies the
//! difference back. When those operations feed only one another, the plan
//! issues them as one kernel at the update. The printer computes the whole
//! product from the operands' cells in place into one temporary, then reads
//! and rewrites each destination cell once.
//!
//! The result is bit-identical. Every product element is still seeded with
//! +0.0 and accumulates in inner order, and every destination cell sees the
//! same operator on the same two operands. Every read of the operands
//! precedes every write of the destination, because the product is complete
//! before the first write. So the kernel is exact even when an operand
//! window overlaps the destination, and no disjointness proof is needed. A
//! destination cell is read just before it is written, and no cell is
//! written twice, so that read sees the value the omitted view copied.
//!
//! Real arithmetic cannot fault. The only faults are the windows' coordinate
//! checks. Each omitted view keeps its own checks at its own position
//! (`checks`), so any index arithmetic interleaved with the omitted
//! operations faults in the original order. The update's checks stay with
//! the update.
//!
//! The operands are read at the update, so each aggregate a window reads,
//! and each plain operand, lives until the update (`reads`). The storage
//! plan extends those last reads, as for row updates, so no in-place update
//! can take their cells first.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveBinaryOperator, SolveOperation as Op, SolveRegisterId as Register, SolveSpannedOperation,
    SolveTensorViewAxis as Axis, SolveValueType,
};
use crate::{SolveRealFormat, SolveScalarType};

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Default)]
pub(in crate::typed_program::program) struct WindowProducts {
    /// Per update: its kernel.
    kernels: BTreeMap<usize, WindowProduct>,
    /// The operations each kernel evaluates; printers skip them.
    omitted_operations: Vec<usize>,
    /// Per omitted view: its coordinate checks, printed at its position.
    checks: BTreeMap<usize, Vec<Check>>,
    /// Each register a kernel reads, with the update it must live to.
    #[serde(skip)]
    reads: Vec<(Register, usize)>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct WindowProduct {
    operator: SolveBinaryOperator,
    /// Whether the product is the binary's left operand.
    product_on_lhs: bool,
    rows: u32,
    inner: u32,
    columns: u32,
    /// The destination window: the update's own window of its aggregate.
    target: Window,
    lhs: Window,
    rhs: Window,
}

/// Cell `(i, j)` of a matrix read in place: element
/// `origin + Σ (register - 1) * stride + i * row_stride + j * column_stride`
/// of `aggregate`, with each coordinate register one-based.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct Window {
    aggregate: usize,
    base: Vec<Stride>,
    origin: u64,
    row_stride: u64,
    column_stride: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Stride {
    register: usize,
    stride: u64,
}

/// `1 <= index <= extent`: an index coordinate within its axis, or a window
/// start that keeps the window inside its axis.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct Check {
    index: usize,
    extent: u32,
}

impl WindowProducts {
    pub(in crate::typed_program::program) fn of(
        types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
    ) -> Self {
        let mut plan = Self::default();
        let uses = RegisterUses::new(types.len(), operations);
        for update in 0..operations.len() {
            let Some(kernel) = Pattern::find(types, operations, &uses, update) else {
                continue;
            };
            let Pattern {
                product,
                views,
                kernel,
                reads,
            } = kernel;
            for (view, checks) in views {
                plan.omitted_operations.push(view);
                plan.checks.insert(view, checks);
            }
            plan.omitted_operations.extend(product);
            plan.reads
                .extend(reads.into_iter().map(|read| (read, update)));
            plan.kernels.insert(update, kernel);
        }
        plan.omitted_operations.sort_unstable();
        plan
    }

    pub(super) fn is_empty(&self) -> bool {
        self.kernels.is_empty()
    }

    /// Each register a kernel reads, with the update it must live to.
    pub(in crate::typed_program::program) fn reads(
        &self,
    ) -> impl Iterator<Item = (Register, usize)> + '_ {
        self.reads.iter().copied()
    }
}

/// One matched update: the omitted product and binary, the omitted views with
/// their checks, the kernel, and the registers it reads in place.
struct Pattern {
    product: [usize; 2],
    views: Vec<(usize, Vec<Check>)>,
    kernel: WindowProduct,
    reads: Vec<Register>,
}

impl Pattern {
    fn find(
        types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        uses: &RegisterUses,
        update: usize,
    ) -> Option<Self> {
        let Op::UpdateView {
            aggregate,
            value,
            axes,
            ..
        } = operations[update].operation()
        else {
            return None;
        };
        let sole = |register: Register, reader: usize| uses.readers(register) == [reader];
        // The value: `t ∓ p` or `p + t`, read only by the update.
        let binary = uses.producer(*value, update)?;
        let Op::Binary {
            operator, lhs, rhs, ..
        } = operations[binary].operation()
        else {
            return None;
        };
        if !sole(*value, update)
            || !matches!(
                operator,
                SolveBinaryOperator::Add | SolveBinaryOperator::Subtract
            )
        {
            return None;
        }
        let is_target_view = |register: Register| {
            uses.producer(register, binary).is_some_and(|view| {
                matches!(operations[view].operation(),
                    Op::ProjectView { aggregate: viewed, axes: viewed_axes, .. }
                        if viewed == aggregate && viewed_axes == axes)
            })
        };
        let (current, product, product_on_lhs) = if is_target_view(*lhs) {
            (*lhs, *rhs, false)
        } else if *operator == SolveBinaryOperator::Add && is_target_view(*rhs) {
            (*rhs, *lhs, true)
        } else {
            return None;
        };
        let target_view = uses.producer(current, binary)?;
        let multiply = uses.producer(product, binary)?;
        let Op::MatrixMultiply {
            lhs: left,
            rhs: right,
            ..
        } = operations[multiply].operation()
        else {
            return None;
        };
        if !sole(current, binary) || !sole(product, binary) || left == right {
            return None;
        }
        let product_type = types.get(product.index())?;
        let [rows, columns] = matrix(product_type)?;
        let [left_rows, inner] = matrix(types.get(left.index())?)?;
        let [right_inner, right_columns] = matrix(types.get(right.index())?)?;
        if (left_rows, right_inner, right_columns) != (rows, inner, columns) {
            return None;
        }
        let (target, target_checks) = Window::of_view(types, *aggregate, axes)?;
        if (target.rows, target.columns) != (rows, columns) {
            return None;
        }
        let mut views = vec![(target_view, target_checks)];
        let operands = Operands {
            types,
            operations,
            uses,
            multiply,
        };
        let lhs_window = operands.window(*left, &mut views)?;
        let rhs_window = operands.window(*right, &mut views)?;
        // Every omitted operation sits before the update, and nothing between
        // an omitted view and the update writes what the kernel reads: the
        // registers are values, and `reads` keeps their cells until then.
        if views.iter().any(|(view, _)| *view >= update) || multiply >= update {
            return None;
        }
        // The kernel evaluates the omitted operations at the update, so every
        // register they read lives until it.
        let mut reads = Vec::new();
        let omitted = views.iter().map(|(view, _)| *view);
        for omitted in omitted.chain([multiply, binary]) {
            operations[omitted]
                .operation()
                .visit_input_registers(|register| reads.push(register));
        }
        Some(Self {
            product: [multiply, binary],
            views,
            kernel: WindowProduct {
                operator: *operator,
                product_on_lhs,
                rows,
                inner,
                columns,
                target: target.window,
                lhs: lhs_window,
                rhs: rhs_window,
            },
            reads,
        })
    }
}

/// The operands of the product at `multiply`.
struct Operands<'a> {
    types: &'a [SolveValueType],
    operations: &'a [SolveSpannedOperation],
    uses: &'a RegisterUses,
    multiply: usize,
}

impl Operands<'_> {
    /// The window operand `register` reads: a two-axis view only the product
    /// reads, whose position and checks join `views`, or a whole matrix.
    fn window(&self, register: Register, views: &mut Vec<(usize, Vec<Check>)>) -> Option<Window> {
        let producer = self.uses.producer(register, self.multiply);
        match producer.map(|view| (view, self.operations[view].operation())) {
            Some((
                view,
                Op::ProjectView {
                    aggregate, axes, ..
                },
            )) if self.uses.readers(register) == [self.multiply] => {
                let (window, checks) = Window::of_view(self.types, *aggregate, axes)?;
                views.push((view, checks));
                Some(window.window)
            }
            // A product operand belongs to `matrix_rows`' schedule.
            Some((_, Op::MatrixMultiply { .. })) => None,
            _ => Window::whole(register, self.types.get(register.index())?),
        }
    }
}

/// A window and the matrix shape it selects.
struct Shaped {
    window: Window,
    rows: u32,
    columns: u32,
}

impl Window {
    /// The window a view or update of a binary64 aggregate selects when it
    /// keeps exactly two axes, with the checks of its coordinates in axis
    /// order.
    fn of_view(
        types: &[SolveValueType],
        aggregate: Register,
        axes: &[Axis],
    ) -> Option<(Shaped, Vec<Check>)> {
        let value_type = types.get(aggregate.index())?;
        let shape = value_type.dimensions();
        if !binary64(value_type) || axes.len() != shape.len() {
            return None;
        }
        let mut base = Vec::new();
        let mut checks = Vec::new();
        let mut origin = 0u64;
        let mut kept = Vec::with_capacity(2);
        for (axis, coordinate) in axes.iter().enumerate() {
            let stride = shape[axis + 1..]
                .iter()
                .try_fold(1u64, |product, &extent| {
                    product.checked_mul(u64::from(extent))
                })?;
            match *coordinate {
                Axis::Index(register) => {
                    base.push(Stride {
                        register: register.index(),
                        stride,
                    });
                    checks.push(Check {
                        index: register.index(),
                        extent: shape[axis],
                    });
                }
                Axis::Window { start, extent } => {
                    base.push(Stride {
                        register: start.index(),
                        stride,
                    });
                    checks.push(Check {
                        index: start.index(),
                        extent: shape[axis].checked_sub(extent)?.checked_add(1)?,
                    });
                    kept.push((extent, stride));
                }
                Axis::Span {
                    origin: start,
                    extent,
                } => {
                    origin = origin.checked_add(u64::from(start).checked_mul(stride)?)?;
                    kept.push((extent, stride));
                }
            }
        }
        let [(rows, row_stride), (columns, column_stride)] = kept[..] else {
            return None;
        };
        Some((
            Shaped {
                window: Window {
                    aggregate: aggregate.index(),
                    base,
                    origin,
                    row_stride,
                    column_stride,
                },
                rows,
                columns,
            },
            checks,
        ))
    }

    /// A whole binary64 matrix register, read in place.
    fn whole(register: Register, value_type: &SolveValueType) -> Option<Self> {
        let [_, columns] = matrix(value_type)?;
        Some(Self {
            aggregate: register.index(),
            base: Vec::new(),
            origin: 0,
            row_stride: u64::from(columns),
            column_stride: 1,
        })
    }
}

/// The rows and columns of a binary64 matrix.
fn matrix(value_type: &SolveValueType) -> Option<[u32; 2]> {
    match value_type.dimensions() {
        [rows, columns] if binary64(value_type) => Some([*rows, *columns]),
        _ => None,
    }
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

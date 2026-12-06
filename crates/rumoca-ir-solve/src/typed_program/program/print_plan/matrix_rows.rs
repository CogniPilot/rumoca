//! Schedule `(A * B) * C + D` in rows when both products have a sole user.
//!
//! The row of the first product is complete before calculating the second,
//! including every rounded partial sum in the original order. The second
//! product is consumed one cell at a time by its addition.
use std::collections::BTreeMap;

use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    MAX_UNROLLED_OPERATIONS, MAX_UNROLLED_PASSES, SolveBinaryOperator, SolveOperation as Op,
    SolveRegisterId as Register, SolveSpannedOperation, SolveValueType,
};
use crate::SolveScalarType;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Default)]
pub(super) struct MatrixRows {
    kernels: BTreeMap<usize, RowProduct>,
    omitted_operations: Vec<usize>,
    omitted_registers: Vec<usize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct RowProduct {
    left: usize,
    middle: usize,
    right: usize,
    addend: usize,
    addend_first: bool,
    rows: u32,
    inner: u32,
    width: u32,
    columns: u32,
}

impl MatrixRows {
    pub(super) fn of(types: &[SolveValueType], operations: &[SolveSpannedOperation]) -> Self {
        let mut rows = Self::default();
        if operations
            .iter()
            .filter(|issued| matches!(issued.operation(), Op::MatrixMultiply { .. }))
            .take(2)
            .count()
            < 2
        {
            return rows;
        }
        let planner = Planner {
            types,
            operations,
            uses: RegisterUses::new(types.len(), operations),
        };
        for (index, issued) in operations.iter().enumerate() {
            let Op::Binary {
                operator: SolveBinaryOperator::Add,
                lhs,
                rhs,
                destination,
            } = issued.operation()
            else {
                continue;
            };
            if !matches!(
                types[destination.index()].element_type(),
                SolveScalarType::Real { .. }
            ) {
                continue;
            }
            let Some((kernel, first, second)) = planner
                .chain(index, (*lhs, *rhs, false))
                .or_else(|| planner.chain(index, (*rhs, *lhs, true)))
            else {
                continue;
            };
            rows.kernels.insert(index, kernel);
            rows.omitted_operations.extend([first.index, second.index]);
            rows.omitted_registers
                .extend([first.result.index(), second.result.index()]);
        }
        rows
    }

    pub(super) fn is_empty(&self) -> bool {
        self.kernels.is_empty()
    }
}

struct Planner<'a> {
    types: &'a [SolveValueType],
    operations: &'a [SolveSpannedOperation],
    uses: RegisterUses,
}

struct Product {
    index: usize,
    result: Register,
    lhs: Register,
    rhs: Register,
}

impl Planner<'_> {
    fn product(&self, result: Register, reader: usize) -> Option<Product> {
        if !self.uses.only_used_at(result, reader) {
            return None;
        }
        let index = self.uses.producer(result, reader)?;
        let Op::MatrixMultiply { lhs, rhs, .. } = self.operations[index].operation() else {
            return None;
        };
        Some(Product {
            index,
            result,
            lhs: *lhs,
            rhs: *rhs,
        })
    }

    fn chain(
        &self,
        addition: usize,
        (product, addend, addend_first): (Register, Register, bool),
    ) -> Option<(RowProduct, Product, Product)> {
        let second = self.product(product, addition)?;
        let first = self.product(second.lhs, second.index)?;
        // Only read-only operations may separate the stages. The C frame can
        // reuse consumed cells at updates and folds, which could change a
        // delayed operand. Keep intervening reads and checks in place.
        let gap = |start, end| {
            self.operations[start..end]
                .iter()
                .all(|operation| is_read_only(operation.operation()))
        };
        if !gap(first.index + 1, second.index) || !gap(second.index + 1, addition) {
            return None;
        }
        let [rows, inner] = self.types[first.lhs.index()].dimensions() else {
            return None;
        };
        let [_, width] = self.types[first.rhs.index()].dimensions() else {
            return None;
        };
        let [_, columns] = self.types[second.rhs.index()].dimensions() else {
            return None;
        };
        if !can_expand([*rows, *inner, *width, *columns]) {
            return None;
        }
        let product = RowProduct {
            left: first.lhs.index(),
            middle: first.rhs.index(),
            right: second.rhs.index(),
            addend: addend.index(),
            addend_first,
            rows: *rows,
            inner: *inner,
            width: *width,
            columns: *columns,
        };
        Some((product, first, second))
    }
}

fn is_read_only(operation: &Op) -> bool {
    matches!(
        operation,
        Op::Load { .. }
            | Op::Constant { .. }
            | Op::Transpose { .. }
            | Op::ProjectElement { .. }
            | Op::ProjectElementDynamic { .. }
            | Op::ProjectSlice { .. }
            | Op::ProjectView { .. }
    )
}

fn can_expand(extents: [u32; 4]) -> bool {
    let [rows, inner, width, columns] = extents.map(|extent| extent as usize);
    [rows, inner, width, columns]
        .into_iter()
        .all(|extent| (1..=MAX_UNROLLED_PASSES).contains(&extent))
        && 2 * rows * width * (inner + columns) + rows * columns <= MAX_UNROLLED_OPERATIONS
}

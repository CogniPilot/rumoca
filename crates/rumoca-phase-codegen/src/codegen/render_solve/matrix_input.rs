//! Borrow dense input matrices when each register reads the next storage cell.

use super::super::solve_lazy::SolveOpListObject;
use minijinja::Value;
use rumoca_ir_solve::LinearOp;
use std::fmt::Write;

pub(super) struct MatrixInput {
    storage: &'static str,
    offset: usize,
}

fn load(op: &LinearOp) -> Option<(&'static str, usize, usize)> {
    match op {
        LinearOp::LoadY { dst, index } => Some(("y", *dst as usize, *index)),
        LinearOp::LoadP { dst, index } => Some(("p", *dst as usize, *index)),
        _ => None,
    }
}

impl MatrixInput {
    pub(super) fn from_loads(
        ops: &Value,
        start: usize,
        rows: usize,
        columns: usize,
    ) -> Option<Self> {
        let ops = ops.downcast_object_ref::<SolveOpListObject>()?.ops();
        let (storage, _, offset) = load(ops.first()?)?;
        if ops.len() != rows.checked_mul(columns)? {
            return None;
        }
        for (i, op) in ops.iter().enumerate() {
            if load(op)? != (storage, start.checked_add(i)?, offset.checked_add(i)?) {
                return None;
            }
        }
        Some(Self { storage, offset })
    }

    pub(super) fn emit(&self, out: &mut String, name: &str, rows: usize, columns: usize) -> String {
        let Self { storage, offset } = self;
        let count = rows * columns;
        let flat = format!("memref<{count}xf64, strided<[1], offset: {offset}>>");
        let matrix =
            format!("memref<{rows}x{columns}xf64, strided<[{columns}, 1], offset: {offset}>>");
        writeln!(out, "    %{name}_flat = memref.subview %{storage}[{offset}] [{count}] [1] : memref<?xf64> to {flat}").unwrap();
        writeln!(
            out,
            "    %{name} = memref.expand_shape %{name}_flat [[0, 1]] : {flat} into {matrix}"
        )
        .unwrap();
        matrix
    }
}

//! Emit MLIR views for operands identified by Solve IR.
use rumoca_ir_solve::TensorInputKind;
use std::fmt::Write;

pub(super) fn emit_matrix_view(
    out: &mut String,
    name: &str,
    (kind, offset): (TensorInputKind, usize),
    rows: usize,
    columns: usize,
) -> String {
    let storage = match kind {
        TensorInputKind::Y => "y",
        TensorInputKind::P => "p",
    };
    let count = rows * columns;
    let flat = format!("memref<{count}xf64, strided<[1], offset: {offset}>>");
    let matrix = if offset == 0 {
        format!("memref<{rows}x{columns}xf64>")
    } else {
        format!("memref<{rows}x{columns}xf64, strided<[{columns}, 1], offset: {offset}>>")
    };
    writeln!(out, "    %{name}_flat = memref.subview %{storage}[{offset}] [{count}] [1] : memref<?xf64> to {flat}").unwrap();
    writeln!(
        out,
        "    %{name} = memref.expand_shape %{name}_flat [[0, 1]] : {flat} into {matrix}"
    )
    .unwrap();
    matrix
}

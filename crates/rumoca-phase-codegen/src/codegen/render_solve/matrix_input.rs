//! Emit MLIR views for operands identified by Solve IR.
use rumoca_ir_solve::{MatrixInputView, TensorInputKind};
use std::fmt::Write;

pub(super) fn emit_matrix_view(
    out: &mut String,
    name: &str,
    view: MatrixInputView,
    rows: usize,
    columns: usize,
) -> String {
    let offset = view.offset;
    let storage = match view.input {
        TensorInputKind::Y => "y",
        TensorInputKind::P => "p",
    };
    let count = rows * columns;
    let flat = format!("memref<{count}xf64, strided<[1], offset: {offset}>>");
    let (outer, inner) = if view.transposed {
        (columns, rows)
    } else {
        (rows, columns)
    };
    let matrix = if offset == 0 {
        format!("memref<{outer}x{inner}xf64>")
    } else {
        format!("memref<{outer}x{inner}xf64, strided<[{inner}, 1], offset: {offset}>>")
    };
    writeln!(out, "    %{name}_flat = memref.subview %{storage}[{offset}] [{count}] [1] : memref<?xf64> to {flat}").unwrap();
    let dense_name = if view.transposed {
        format!("{name}_storage")
    } else {
        name.to_owned()
    };
    writeln!(
        out,
        "    %{dense_name} = memref.expand_shape %{name}_flat [[0, 1]] : {flat} into {matrix}"
    )
    .unwrap();
    if !view.transposed {
        return matrix;
    }
    let layout = format!("memref<{rows}x{columns}xf64, strided<[1, {rows}], offset: {offset}>>");
    writeln!(
        out,
        "    %{name} = memref.transpose %{dense_name} (d0, d1) -> (d1, d0) : {matrix} to {layout}"
    )
    .unwrap();
    layout
}

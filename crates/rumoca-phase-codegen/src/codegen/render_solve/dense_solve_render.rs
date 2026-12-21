use super::super::solve_lazy::lazy_seq;
use super::template_partition::SolveNativeDenseNodeValue;
use super::*;
use minijinja::context;
use solve::MatrixStorage;

fn target_layout(
    dense: &Value,
    kind: &str,
    bits: u32,
) -> Result<solve::MatrixLayout, minijinja::Error> {
    binary64_dense_node(kind, bits)?;
    let layout = dense
        .downcast_object_ref::<SolveNativeDenseNodeValue>()
        .ok_or_else(|| render_err("expected a typed dense Solve node"))?
        .layout()?;
    i64::try_from(layout.maximum_index())
        .map_err(|_| render_err("dense layout exceeds MLIR i64 index range"))?;
    Ok(layout)
}

fn enumerated(count: usize, context: &str) -> Result<usize, minijinja::Error> {
    const LIMIT: usize = 1_000_000;
    if count > LIMIT {
        return Err(render_err(format!(
            "{context} ({count}) exceeds render enumeration limit {LIMIT}"
        )));
    }
    Ok(count)
}

fn matrix_cells(matrix: solve::RegisterMatrix, context: &str) -> Result<Value, minijinja::Error> {
    let count = enumerated(matrix.registers().len(), context)?;
    Ok(lazy_seq(count, move |i| {
        Value::from_serialize(matrix.cell(i))
    }))
}

pub(in crate::codegen) fn solve_matmul_plan(
    dense: Value,
    bits: u32,
) -> Result<Value, minijinja::Error> {
    let layout = target_layout(&dense, "MatMul", bits)?;
    let solve::MatrixProductShape {
        rows: m,
        inner: k,
        columns: n,
        ..
    } = layout.shape();
    let output = layout.output();
    let count = output.len();
    let operands = match layout.into_storage() {
        MatrixStorage::Borrowed([lhs, rhs]) => context! { lhs_view => lhs, rhs_view => rhs },
        MatrixStorage::Registers([lhs, rhs]) => context! {
            lhs => matrix_cells(lhs, "MatMul lhs element count")?,
            rhs => matrix_cells(rhs, "MatMul rhs element count")?,
        },
        MatrixStorage::Diagonal(diag) => {
            enumerated(count, "MatMul diagonal output count")?;
            context! { diagonal => lazy_seq(count, move |i| Value::from_serialize(diag.cell(i))) }
        }
        MatrixStorage::Sparse(sparse) => {
            enumerated(count, "MatMul output count")?;
            let nonzeros = sparse.nonzeros();
            context! { nonzeros, cells => lazy_seq(count, move |i| Value::from_serialize(sparse.cell(i))) }
        }
        MatrixStorage::LinearSystem(_) => return Err(render_err("expected MatMul")),
    };
    Ok(context! { m, k, n, offset => output.start, end_offset => output.end, count, operands })
}

fn indices(range: std::ops::Range<usize>) -> Value {
    lazy_seq(range.len(), move |i| Value::from(range.start + i))
}

pub(in crate::codegen) fn solve_linsolve_plan(
    dense: Value,
    bits: u32,
) -> Result<Value, minijinja::Error> {
    let layout = target_layout(&dense, "LinSolve", bits)?;
    let output = layout.output();
    let MatrixStorage::LinearSystem([matrix, rhs]) = layout.into_storage() else {
        return Err(render_err("expected LinSolve"));
    };
    enumerated(matrix.registers().len(), "LinSolve matrix element count")?;
    Ok(context! {
        n => output.len(), offset => output.start, end_offset => output.end,
        matrix => indices(matrix.registers()), rhs => indices(rhs.registers()),
        outputs => indices(output),
    })
}

fn required_usize_arg(value: &Value, context: &'static str) -> Result<usize, minijinja::Error> {
    value
        .as_usize()
        .ok_or_else(|| render_err(format!("{context} must be a non-negative integer")))
}

pub(in crate::codegen) fn required_usize_field(
    value: &Value,
    field: &'static str,
) -> Result<usize, minijinja::Error> {
    let field_value =
        get_field(value, field).map_err(|err| render_err(format!("missing `{field}`: {err}")))?;
    required_usize_arg(&field_value, field)
}

pub(in crate::codegen) fn required_bool_field(
    value: &Value,
    field: &'static str,
) -> Result<bool, minijinja::Error> {
    let field_value =
        get_field(value, field).map_err(|err| render_err(format!("missing `{field}`: {err}")))?;
    bool::try_from(field_value).map_err(|_| render_err(format!("`{field}` must be a boolean")))
}

pub(in crate::codegen) fn required_string_field(
    value: &Value,
    field: &'static str,
) -> Result<String, minijinja::Error> {
    let field_value =
        get_field(value, field).map_err(|err| render_err(format!("missing `{field}`: {err}")))?;
    field_value
        .as_str()
        .map(str::to_string)
        .ok_or_else(|| render_err(format!("`{field}` must be a string")))
}

/// Whether MLIR's native dense-node emitter can lower every setup operation.
///
/// Unsupported operations must retain the shared scalarized program. Marking
/// only part of a tensor setup stream as native would filter out that fallback
/// and silently omit the node's outputs from generated MLIR.
pub(in crate::codegen) fn mlir_native_dense_node_supported(node: &solve::ComputeNode) -> bool {
    match node {
        solve::ComputeNode::MatMul { lhs_pattern, .. }
            if matches!(lhs_pattern.view(), solve::StructuralPatternView::Full)
                && node.matrix_input_views().is_some() =>
        {
            true
        }
        solve::ComputeNode::MatMul {
            lhs_ops, rhs_ops, ..
        } => lhs_ops
            .iter()
            .chain(rhs_ops)
            .all(mlir_native_linear_op_supported),
        solve::ComputeNode::LinSolve { setup_ops, .. } => {
            setup_ops.iter().all(mlir_native_linear_op_supported)
        }
        solve::ComputeNode::ScalarPrograms(_)
        | solve::ComputeNode::Map { .. }
        | solve::ComputeNode::AffineStencil { .. } => false,
    }
}

fn mlir_native_linear_op_supported(op: &solve::LinearOp) -> bool {
    match op {
        solve::LinearOp::Const { .. }
        | solve::LinearOp::LoadY { .. }
        | solve::LinearOp::LoadP { .. }
        | solve::LinearOp::LoadIndexedP { .. }
        | solve::LinearOp::Move { .. }
        | solve::LinearOp::StoreOutput { .. } => true,
        solve::LinearOp::Unary { op, .. } => matches!(
            op,
            solve::UnaryOp::Neg
                | solve::UnaryOp::Abs
                | solve::UnaryOp::Sqrt
                | solve::UnaryOp::Floor
                | solve::UnaryOp::Ceil
                | solve::UnaryOp::Trunc
                | solve::UnaryOp::Sin
                | solve::UnaryOp::Cos
                | solve::UnaryOp::Tan
                | solve::UnaryOp::Exp
                | solve::UnaryOp::Log
        ),
        solve::LinearOp::Binary { op, .. } => matches!(
            op,
            solve::BinaryOp::Add
                | solve::BinaryOp::Sub
                | solve::BinaryOp::Mul
                | solve::BinaryOp::Div
                | solve::BinaryOp::Pow
                | solve::BinaryOp::Min
                | solve::BinaryOp::Max
        ),
        solve::LinearOp::LoadTime { .. }
        | solve::LinearOp::LoadSeed { .. }
        | solve::LinearOp::LoadIndexedSeed { .. }
        | solve::LinearOp::LoadIndexedRegister { .. }
        | solve::LinearOp::LoadIndexedFoldCarried { .. }
        | solve::LinearOp::LoadIndexedFoldCapture { .. }
        | solve::LinearOp::LoadFoldCarried { .. }
        | solve::LinearOp::LoadFoldIndex { .. }
        | solve::LinearOp::LoadFoldCapture { .. }
        | solve::LinearOp::LoadFunctionConditionalCapture { .. }
        | solve::LinearOp::LoadFunctionConditionalCaptureRange { .. }
        | solve::LinearOp::FunctionFold { .. }
        | solve::LinearOp::GuardedFunctionFold { .. }
        | solve::LinearOp::FunctionConditional { .. }
        | solve::LinearOp::PureCall { .. }
        | solve::LinearOp::PureCallObservation { .. }
        | solve::LinearOp::PureCallDirectional { .. }
        | solve::LinearOp::StoreOutputFoldTensorUpdate { .. }
        | solve::LinearOp::StoreOutputFunctionFold { .. }
        | solve::LinearOp::StoreOutputRange { .. }
        | solve::LinearOp::LinearSolveComponent { .. }
        | solve::LinearOp::DotProduct { .. }
        | solve::LinearOp::MatrixMultiply { .. }
        | solve::LinearOp::TensorBinary { .. }
        | solve::LinearOp::TensorIntegerPower { .. }
        | solve::LinearOp::TensorCross { .. }
        | solve::LinearOp::TensorTranspose { .. }
        | solve::LinearOp::TensorConcatenate { .. }
        | solve::LinearOp::TensorUpdate { .. }
        | solve::LinearOp::TensorFill { .. }
        | solve::LinearOp::TensorIdentity { .. }
        | solve::LinearOp::TensorLoad { .. }
        | solve::LinearOp::TableBounds { .. }
        | solve::LinearOp::TableLookup { .. }
        | solve::LinearOp::TableLookupSlope { .. }
        | solve::LinearOp::TableNextEvent { .. }
        | solve::LinearOp::RandomInitialState { .. }
        | solve::LinearOp::RandomResult { .. }
        | solve::LinearOp::RandomState { .. }
        | solve::LinearOp::ImpureRandomInit { .. }
        | solve::LinearOp::ImpureRandom { .. }
        | solve::LinearOp::ImpureRandomInteger { .. }
        | solve::LinearOp::Compare { .. }
        | solve::LinearOp::Select { .. } => false,
    }
}

pub(in crate::codegen) fn render_solve_row_wgsl_function(
    state: &minijinja::State,
    row: Value,
    config: Value,
) -> RenderResult {
    let cfg = SolveRowCConfig::from_value(&config);
    render_solve_row_for(
        &row,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::of(state)),
    )
}

pub(in crate::codegen) fn render_solve_row_output_wgsl_function(
    state: &minijinja::State,
    row: Value,
    output_ordinal: Value,
    config: Value,
) -> RenderResult {
    let output_ordinal = output_ordinal
        .as_usize()
        .ok_or_else(|| render_err("solve row output ordinal must be a non-negative integer"))?;
    let cfg = SolveRowCConfig::from_value(&config);
    render_solve_row_output_for(
        &row,
        output_ordinal,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::of(state)),
    )
}

/// The dense MLIR printers print binary64 only; a binary32 problem with a
/// dense node is refused by name rather than printed in the wrong type.
fn binary64_dense_node(node: &str, bits: u32) -> Result<(), minijinja::Error> {
    if bits == 64 {
        return Ok(());
    }
    Err(render_err(format!(
        "unsupported-feature:mlir.binary{bits}.{node}: dense MLIR nodes print binary64 only"
    )))
}

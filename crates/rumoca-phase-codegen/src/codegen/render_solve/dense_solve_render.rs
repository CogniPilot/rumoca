use super::super::solve_lazy::MatrixInputViews;
use super::super::solve_lazy::lazy_seq;
use super::*;
use minijinja::context;

#[derive(Clone, Copy)]
pub(in crate::codegen) struct MatMulRenderShape {
    pub(in crate::codegen) lhs_start: usize,
    pub(in crate::codegen) rhs_start: usize,
    pub(in crate::codegen) m: usize,
    pub(in crate::codegen) k: usize,
    pub(in crate::codegen) n: usize,
    pub(in crate::codegen) offset: usize,
}

const MATMUL_RENDER_ENUMERATION_LIMIT: usize = 1_000_000;

impl MatMulRenderShape {
    pub(in crate::codegen) fn output_count(self) -> Result<usize, minijinja::Error> {
        checked_matmul_product(self.m, self.n, "MatMul output count")
    }

    fn dense_lhs_count(self) -> Result<usize, minijinja::Error> {
        let count = checked_matmul_product(self.m, self.k, "MatMul lhs element count")?;
        checked_matmul_render_count(count, "MatMul lhs element count")
    }

    fn dense_rhs_count(self) -> Result<usize, minijinja::Error> {
        let count = checked_matmul_product(self.k, self.n, "MatMul rhs element count")?;
        checked_matmul_render_count(count, "MatMul rhs element count")
    }

    fn diagonal_output_count(self) -> Result<usize, minijinja::Error> {
        checked_matmul_render_count(self.m, "MatMul diagonal output count")
    }

    pub(in crate::codegen) fn end_offset(self) -> Result<usize, minijinja::Error> {
        checked_matmul_sum(
            self.offset,
            self.output_count()?,
            "MatMul output end offset",
        )
    }

    pub(in crate::codegen) fn output_index(self, slot: usize) -> Result<usize, minijinja::Error> {
        checked_matmul_sum(self.offset, slot, "MatMul output index")
    }

    fn lhs_matrix_reg(self, row: usize, col: usize) -> Result<usize, minijinja::Error> {
        let row_offset = checked_matmul_product(row, self.k, "MatMul lhs row offset")?;
        checked_matmul_sum(
            self.lhs_start,
            checked_matmul_sum(row_offset, col, "MatMul lhs cell offset")?,
            "MatMul lhs register index",
        )
    }

    fn rhs_matrix_reg(self, row: usize, col: usize) -> Result<usize, minijinja::Error> {
        let row_offset = checked_matmul_product(row, self.n, "MatMul rhs row offset")?;
        checked_matmul_sum(
            self.rhs_start,
            checked_matmul_sum(row_offset, col, "MatMul rhs cell offset")?,
            "MatMul rhs register index",
        )
    }

    fn diagonal_lhs_reg(self, index: usize) -> Result<usize, minijinja::Error> {
        let stride = checked_matmul_sum(self.m, 1, "MatMul diagonal stride")?;
        let offset = checked_matmul_product(index, stride, "MatMul diagonal lhs offset")?;
        checked_matmul_sum(self.lhs_start, offset, "MatMul diagonal lhs register index")
    }

    fn rhs_vector_reg(self, index: usize) -> Result<usize, minijinja::Error> {
        checked_matmul_sum(self.rhs_start, index, "MatMul rhs vector register index")
    }
}

fn validate_matmul_enumeration(
    shape: MatMulRenderShape,
    is_diagonal_matvec: bool,
    is_explicit_sparse: bool,
) -> Result<(), minijinja::Error> {
    if is_diagonal_matvec {
        shape.diagonal_output_count()?;
    } else if is_explicit_sparse {
        checked_matmul_render_count(shape.output_count()?, "MatMul output count")?;
    } else {
        shape.dense_lhs_count()?;
        shape.dense_rhs_count()?;
    }
    Ok(())
}

fn checked_matmul_product(
    lhs: usize,
    rhs: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    lhs.checked_mul(rhs)
        .ok_or_else(|| render_err(format!("{context} overflows host index range")))
}

fn checked_matmul_sum(
    lhs: usize,
    rhs: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    lhs.checked_add(rhs)
        .ok_or_else(|| render_err(format!("{context} overflows host index range")))
}

fn checked_matmul_render_count(
    count: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    if count > MATMUL_RENDER_ENUMERATION_LIMIT {
        return Err(render_err(format!(
            "{context} ({count}) exceeds render enumeration limit {MATMUL_RENDER_ENUMERATION_LIMIT}"
        )));
    }
    Ok(count)
}

/// Describe storage and placement once, keeping borrowed matrix operands compact.
pub(in crate::codegen) fn solve_matmul_plan(
    node: Value,
    output_offset: Value,
    bits: u32,
) -> Result<Value, minijinja::Error> {
    binary64_dense_node("MatMul", bits)?;
    let offset = required_usize_arg(&output_offset, "MatMul output_offset")?;

    let lhs_start = required_usize_field(&node, "lhs_start")?;
    let rhs_start = required_usize_field(&node, "rhs_start")?;
    let m = required_usize_field(&node, "m")?;
    let k = required_usize_field(&node, "k")?;
    let n = required_usize_field(&node, "n")?;

    let pattern_kind = get_field(&node, "lhs_pattern_kind")
        .map_err(|err| render_err(format!("MatMul missing lhs_pattern_kind: {err}")))?
        .as_str()
        .ok_or_else(|| render_err("MatMul lhs_pattern_kind must be a string"))?
        .to_owned();
    let is_diagonal_matvec = pattern_kind == "diagonal" && n == 1 && m == k;
    let explicit_nnz = if !is_diagonal_matvec && pattern_kind == "csr" {
        Some(extract_pattern_nonzeros(&node)?)
    } else {
        None
    };
    let shape = MatMulRenderShape {
        lhs_start,
        rhs_start,
        m,
        k,
        n,
        offset,
    };
    let end_offset = shape.end_offset()?;

    let count = shape.output_count()?;
    let operands = if !is_diagonal_matvec
        && explicit_nnz.is_none()
        && let Some(views) = node
            .get_attr("input_views")?
            .downcast_object_ref::<MatrixInputViews>()
    {
        context! {
            lhs_view => matrix_layout(views.0[0], m, k)?,
            rhs_view => matrix_layout(views.0[1], k, n)?,
        }
    } else {
        validate_matmul_enumeration(shape, is_diagonal_matvec, explicit_nnz.is_some())?;
        if is_diagonal_matvec {
            diagonal_inputs(shape)?
        } else if let Some(nnz) = explicit_nnz {
            sparse_inputs(shape, nnz)?
        } else {
            context! {
                lhs => matrix_cells(m, k, shape.lhs_start)?,
                rhs => matrix_cells(k, n, shape.rhs_start)?,
            }
        }
    };
    Ok(context! { m, k, n, offset, end_offset, count, operands })
}

fn matrix_layout(
    view: solve::MatrixInputView,
    rows: usize,
    columns: usize,
) -> Result<Value, minijinja::Error> {
    let count = checked_matmul_product(rows, columns, "MatMul borrowed input size")?;
    checked_matmul_sum(view.offset, count, "MatMul borrowed input end")?;
    let (outer, inner) = if view.transposed {
        (columns, rows)
    } else {
        (rows, columns)
    };
    Ok(context! {
        input => view.input, offset => view.offset, transposed => view.transposed,
        rows, columns, outer, inner, count,
    })
}

fn matrix_cells(rows: usize, columns: usize, start: usize) -> Result<Value, minijinja::Error> {
    let count = checked_matmul_product(rows, columns, "MatMul register count")?;
    if let Some(last) = count.checked_sub(1) {
        checked_matmul_sum(start, last, "MatMul final register")?;
    }
    Ok(lazy_seq(count, move |slot| {
        Value::from_serialize((slot / columns, slot % columns, start + slot))
    }))
}

fn diagonal_inputs(shape: MatMulRenderShape) -> Result<Value, minijinja::Error> {
    let mut diagonal = render_vec_with_capacity(shape.m, "MatMul diagonal products")?;
    for i in 0..shape.m {
        diagonal.push((
            shape.diagonal_lhs_reg(i)?,
            shape.rhs_vector_reg(i)?,
            shape.output_index(i)?,
        ));
    }
    Ok(context! { diagonal })
}

/// Group structural nonzeros once per row, preserving accumulation order.
fn sparse_inputs(
    shape: MatMulRenderShape,
    nnz: Vec<(usize, usize)>,
) -> Result<Value, minijinja::Error> {
    let mut rows = render_vec_with_capacity(shape.m, "MatMul sparse rows")?;
    rows.resize_with(shape.m, Vec::new);
    let count = nnz.len();
    for (row, k) in nnz {
        if row >= shape.m || k >= shape.k {
            return Err(render_err("MatMul nonzero outside operand shape"));
        }
        let a = shape.lhs_matrix_reg(row, k)?;
        let b = shape.rhs_matrix_reg(k, 0)?;
        if let Some(last) = shape.n.checked_sub(1) {
            shape.rhs_matrix_reg(k, last)?;
        }
        rows[row].push((a, b));
    }
    let cells = lazy_seq(shape.output_count()?, move |slot| {
        let row = slot / shape.n;
        let col = slot % shape.n;
        let products = rows[row]
            .iter()
            .map(|&(a, b)| Value::from_serialize((a, b + col)))
            .collect::<Value>();
        context! { row, col, output => shape.offset + slot, products }
    });
    Ok(context! { nonzeros => count, cells })
}

#[derive(Clone, Copy)]
pub(in crate::codegen) struct LinSolveRenderShape {
    pub(in crate::codegen) matrix_start: usize,
    pub(in crate::codegen) rhs_start: usize,
    pub(in crate::codegen) n: usize,
    pub(in crate::codegen) output_offset: usize,
}

const LIN_SOLVE_RENDER_ENUMERATION_LIMIT: usize = 1_000_000;

impl LinSolveRenderShape {
    pub(in crate::codegen) fn matrix_count(self) -> Result<usize, minijinja::Error> {
        let count = checked_linsolve_product(self.n, self.n, "LinSolve matrix element count")?;
        checked_linsolve_render_count(count, "LinSolve matrix element count")
    }

    pub(in crate::codegen) fn rhs_count(self) -> Result<usize, minijinja::Error> {
        checked_linsolve_render_count(self.n, "LinSolve RHS element count")
    }

    pub(in crate::codegen) fn output_count(self) -> Result<usize, minijinja::Error> {
        checked_linsolve_render_count(self.n, "LinSolve output count")
    }

    pub(in crate::codegen) fn end_offset(self) -> Result<usize, minijinja::Error> {
        checked_linsolve_sum(
            self.output_offset,
            self.output_count()?,
            "LinSolve output end offset",
        )
    }

    pub(in crate::codegen) fn output_index(
        self,
        component: usize,
    ) -> Result<usize, minijinja::Error> {
        checked_linsolve_sum(self.output_offset, component, "LinSolve output index")
    }

    pub(in crate::codegen) fn matrix_reg(self, offset: usize) -> Result<usize, minijinja::Error> {
        checked_linsolve_sum(self.matrix_start, offset, "LinSolve matrix register index")
    }

    pub(in crate::codegen) fn rhs_reg(self, offset: usize) -> Result<usize, minijinja::Error> {
        checked_linsolve_sum(self.rhs_start, offset, "LinSolve RHS register index")
    }
}

pub(in crate::codegen) fn validate_linsolve_render_shape(
    shape: LinSolveRenderShape,
) -> Result<(usize, usize, usize), minijinja::Error> {
    let matrix_count = shape.matrix_count()?;
    let rhs_count = shape.rhs_count()?;
    let end_offset = shape.end_offset()?;
    Ok((matrix_count, rhs_count, end_offset))
}

pub(in crate::codegen) fn checked_linsolve_product(
    lhs: usize,
    rhs: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    lhs.checked_mul(rhs)
        .ok_or_else(|| render_err(format!("{context} overflows host index range")))
}

pub(in crate::codegen) fn checked_linsolve_sum(
    lhs: usize,
    rhs: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    lhs.checked_add(rhs)
        .ok_or_else(|| render_err(format!("{context} overflows host index range")))
}

pub(in crate::codegen) fn checked_linsolve_render_count(
    count: usize,
    context: &'static str,
) -> Result<usize, minijinja::Error> {
    if count > LIN_SOLVE_RENDER_ENUMERATION_LIMIT {
        return Err(render_err(format!(
            "{context} ({count}) exceeds render enumeration limit {LIN_SOLVE_RENDER_ENUMERATION_LIMIT}"
        )));
    }
    Ok(count)
}

pub(in crate::codegen) fn solve_linsolve_plan(
    node: Value,
    output_offset: Value,
    bits: u32,
) -> Result<Value, minijinja::Error> {
    binary64_dense_node("LinSolve", bits)?;
    let offset = required_usize_arg(&output_offset, "LinSolve output_offset")?;
    let shape = LinSolveRenderShape {
        matrix_start: required_usize_field(&node, "matrix_start")?,
        rhs_start: required_usize_field(&node, "rhs_start")?,
        n: required_usize_field(&node, "n")?,
        output_offset: offset,
    };
    let (matrix_count, rhs_count, end_offset) = validate_linsolve_render_shape(shape)?;
    if let Some(last) = matrix_count.checked_sub(1) {
        shape.matrix_reg(last)?;
    }
    if let Some(last) = rhs_count.checked_sub(1) {
        shape.rhs_reg(last)?;
        shape.output_index(last)?;
    }
    Ok(context! {
        n => shape.n, offset, end_offset,
        matrix => lazy_seq(matrix_count, move |i| Value::from(shape.matrix_start + i)),
        rhs => lazy_seq(rhs_count, move |i| Value::from(shape.rhs_start + i)),
        outputs => lazy_seq(rhs_count, move |i| Value::from(offset + i)),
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

fn extract_pattern_nonzeros(node: &Value) -> Result<Vec<(usize, usize)>, minijinja::Error> {
    let nonzeros = get_field(node, "lhs_pattern_nonzeros")
        .map_err(|err| render_err(format!("MatMul missing lhs_pattern_nonzeros: {err}")))?;
    let count = nonzeros
        .len()
        .ok_or_else(|| render_err("MatMul lhs_pattern_nonzeros must be an array"))?;
    let mut entries = render_vec_with_capacity(count, "MatMul structural nonzero count")?;
    for position in 0..count {
        let pair = nonzeros
            .get_item(&Value::from(position))
            .map_err(|err| render_err(format!("MatMul nonzero[{position}]: {err}")))?;
        let row = pair
            .get_item(&Value::from(0))
            .map_err(|err| render_err(format!("MatMul nonzero[{position}] row: {err}")))?
            .as_usize()
            .ok_or_else(|| render_err("MatMul nonzero row must be an integer"))?;
        let column = pair
            .get_item(&Value::from(1))
            .map_err(|err| render_err(format!("MatMul nonzero[{position}] column: {err}")))?
            .as_usize()
            .ok_or_else(|| render_err("MatMul nonzero column must be an integer"))?;
        entries.push((row, column));
    }
    Ok(entries)
}

pub(in crate::codegen) fn render_solve_row_wgsl_function(
    row: Value,
    config: Value,
) -> RenderResult {
    let cfg = SolveRowCConfig::from_value(&config);
    render_solve_row_for(&row, &cfg, SolveRowDialect::Wgsl)
}

pub(in crate::codegen) fn render_solve_row_output_wgsl_function(
    row: Value,
    output_ordinal: Value,
    config: Value,
) -> RenderResult {
    let output_ordinal = output_ordinal
        .as_usize()
        .ok_or_else(|| render_err("solve row output ordinal must be a non-negative integer"))?;
    let cfg = SolveRowCConfig::from_value(&config);
    render_solve_row_output_for(&row, output_ordinal, &cfg, SolveRowDialect::Wgsl)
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

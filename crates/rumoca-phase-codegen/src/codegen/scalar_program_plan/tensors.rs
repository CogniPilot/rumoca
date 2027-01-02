//! Lazy tensor projection. Only an explicit request for steps or shape metadata materializes it.

use minijinja::Value;
use rumoca_ir_solve::{self as solve, LinearOp};

pub(super) fn product_field(op: &LinearOp, key: &str) -> Option<Value> {
    match *op {
        LinearOp::LinearSolveComponent {
            matrix_start,
            rhs_start,
            n,
            component,
            ..
        } => match key {
            "matrix_start" => Some(Value::from(matrix_start as usize)),
            "rhs_start" => Some(Value::from(rhs_start as usize)),
            "n" => Some(Value::from(n)),
            "component" => Some(Value::from(component)),
            _ => None,
        },
        LinearOp::DotProduct {
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            ..
        } => match key {
            "lhs_start" => Some(Value::from(lhs_start as usize)),
            "rhs_start" => Some(Value::from(rhs_start as usize)),
            "count" => Some(Value::from(count)),
            "lhs_stride" => Some(Value::from(lhs_stride)),
            "rhs_stride" => Some(Value::from(rhs_stride)),
            _ => None,
        },
        LinearOp::MatrixMultiply {
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes,
            ..
        } => match key {
            "lhs_start" => Some(Value::from(lhs_start as usize)),
            "rhs_start" => Some(Value::from(rhs_start as usize)),
            "rows" => Some(Value::from(rows)),
            "inner" => Some(Value::from(inner)),
            "columns" => Some(Value::from(columns)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorBinary {
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
            ..
        } => match key {
            "operator" => Some(Value::from(op.kind_name())),
            "lhs_start" => Some(Value::from(lhs_start as usize)),
            "rhs_start" => Some(Value::from(rhs_start as usize)),
            "count" => Some(Value::from(count)),
            "lhs_stride" => Some(Value::from(lhs_stride)),
            "rhs_stride" => Some(Value::from(rhs_stride)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorIntegerPower {
            src_start,
            count,
            power,
            lanes,
            ..
        } => match key {
            "src_start" => Some(Value::from(src_start as usize)),
            "count" => Some(Value::from(count)),
            "exponent" => Some(Value::from(power.exponent())),
            "reciprocal" => Some(Value::from(power.reciprocal())),
            // The plan's steps in order: `Seed` (`result = base`), `Multiply`
            // (`result = result * base`) and `Square` (`base = base * base`).
            "steps" => Some(power_steps(power)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorCross {
            lhs_start,
            rhs_start,
            lanes,
            ..
        } => match key {
            "lhs_start" => Some(Value::from(lhs_start as usize)),
            "rhs_start" => Some(Value::from(rhs_start as usize)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        _ => None,
    }
}

pub(super) fn layout_field(op: &LinearOp, key: &str) -> Option<Value> {
    match *op {
        LinearOp::TensorTranspose {
            src_start,
            rows,
            columns,
            element_width,
            lanes,
            ..
        } => match key {
            "src_start" => Some(Value::from(src_start as usize)),
            "rows" => Some(Value::from(rows)),
            "columns" => Some(Value::from(columns)),
            "element_width" => Some(Value::from(element_width)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorConcatenate {
            ref sources,
            ref dimensions,
            axis,
            lanes,
            ..
        } => match key {
            "sources" => Some(Value::from_serialize(sources)),
            "dimensions" => Some(Value::from_serialize(dimensions)),
            "axis" => Some(Value::from(axis)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorUpdate {
            base_start,
            value_start,
            ref dimensions,
            ref subscripts,
            lanes,
            ..
        } => match key {
            "base_start" => Some(Value::from(base_start as usize)),
            "value_start" => Some(Value::from(value_start as usize)),
            "dimensions" => Some(Value::from_serialize(dimensions)),
            "subscripts" => Some(Value::from_serialize(subscripts)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorFill {
            value_start,
            count,
            lanes,
            ..
        } => match key {
            "value_start" => Some(Value::from(value_start as usize)),
            "count" => Some(Value::from(count)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorIdentity { size, lanes, .. } => match key {
            "size" => Some(Value::from(size)),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        LinearOp::TensorLoad {
            input,
            input_start,
            count,
            seed_start,
            lanes,
            ..
        } => match key {
            "input" => Some(Value::from_serialize(input)),
            "input_start" => Some(Value::from(input_start)),
            "count" => Some(Value::from(count)),
            "seed_start" => seed_start.map(Value::from),
            "lanes" => Some(Value::from(lanes)),
            _ => None,
        },
        _ => None,
    }
}

fn power_steps(power: solve::IntegerPower) -> Value {
    Value::from(
        power
            .steps()
            .map(|step| match step {
                solve::IntegerPowerStep::Seed => "Seed",
                solve::IntegerPowerStep::Multiply => "Multiply",
                solve::IntegerPowerStep::Square => "Square",
            })
            .collect::<Vec<_>>(),
    )
}

pub(super) const LINEAR_SOLVE_COMPONENT: super::OpKeys =
    &["kind", "dst", "matrix_start", "rhs_start", "n", "component"];

pub(super) const DOT_PRODUCT: super::OpKeys = &[
    "kind",
    "dst",
    "lhs_start",
    "rhs_start",
    "count",
    "lhs_stride",
    "rhs_stride",
];

pub(super) const MATRIX_MULTIPLY: super::OpKeys = &[
    "kind",
    "dst",
    "lhs_start",
    "rhs_start",
    "rows",
    "inner",
    "columns",
    "lanes",
];

pub(super) const TENSOR_BINARY: super::OpKeys = &[
    "kind",
    "dst",
    "operator",
    "lhs_start",
    "rhs_start",
    "count",
    "lhs_stride",
    "rhs_stride",
    "lanes",
];

pub(super) const TENSOR_INTEGER_POWER: super::OpKeys = &[
    "kind",
    "dst",
    "src_start",
    "count",
    "exponent",
    "reciprocal",
    "steps",
    "lanes",
];

pub(super) const TENSOR_TRANSPOSE: super::OpKeys = &[
    "kind",
    "dst",
    "src_start",
    "rows",
    "columns",
    "element_width",
    "lanes",
];

pub(super) const TENSOR_CONCATENATE: super::OpKeys =
    &["kind", "dst", "sources", "dimensions", "axis", "lanes"];

pub(super) const TENSOR_UPDATE: super::OpKeys = &[
    "kind",
    "dst",
    "base_start",
    "value_start",
    "dimensions",
    "subscripts",
    "lanes",
];

pub(super) const TENSOR_LOAD: super::OpKeys = &[
    "kind",
    "dst",
    "input",
    "input_start",
    "count",
    "seed_start",
    "lanes",
];

//! Nested scalar regions share their checked program and expose child views only on demand.

use std::sync::Arc;

use minijinja::Value;
use rumoca_ir_solve::{self as solve, LinearOp};

use crate::codegen::{event_conditional_regions, scalar_region_plan};

fn fold_field(
    program: &Arc<solve::FunctionFoldProgram>,
    capture_start: solve::Reg,
    key: &str,
) -> Option<Value> {
    match key {
        "capture_start" => Some(Value::from(capture_start as usize)),
        "carried_count" => Some(Value::from(program.carried_count)),
        "capture_count" => Some(Value::from(program.capture_count)),
        "register_count" => Some(Value::from(program.register_count)),
        "domain" => Some(Value::from_serialize(&program.domain)),
        "update" => Some(scalar_region_plan::fold_update_value(program)),
        "continuation" => Some(scalar_region_plan::fold_continuation_value(program)),
        _ => None,
    }
}

pub(super) fn field(op: &LinearOp, key: &str) -> Option<Value> {
    match *op {
        LinearOp::GuardedFunctionFold { activation, .. } if key == "activation" => {
            Some(Value::from(activation as usize))
        }
        LinearOp::FunctionFold {
            initial_start,
            capture_start,
            ref program,
            ..
        }
        | LinearOp::GuardedFunctionFold {
            initial_start,
            capture_start,
            ref program,
            ..
        } => match key {
            "initial_start" => Some(Value::from(initial_start as usize)),
            _ => fold_field(program, capture_start, key),
        },
        LinearOp::FunctionConditional {
            capture_start,
            ref program,
            ..
        } => match key {
            "capture_start" => Some(Value::from(capture_start as usize)),
            "capture_count" => Some(Value::from(program.capture_count)),
            "conditional_region" => Some(Value::from_object(
                event_conditional_regions::ConditionalOccurrence(Arc::clone(program)),
            )),
            "target_widths" => Some(Value::from_serialize(&program.target_widths)),
            "result_count" => Some(Value::from(program.result_count)),
            "result_extent" => Some(Value::from(program.result_count.max(1))),
            "arms" => Some(Value::from_object(scalar_region_plan::PlanArmsValue {
                program: Arc::clone(program),
            })),
            "fallback_register_count" => Some(Value::from(program.fallback_register_count)),
            "fallback" => Some(scalar_region_plan::region_value(
                program,
                scalar_region_plan::RegionPart::Fallback,
            )),
            _ => None,
        },
        LinearOp::StoreOutputFoldTensorUpdate(ref store) => match key {
            "source_base" => Some(Value::from(store.source_base)),
            "source_stride" => Some(Value::from(store.source_stride)),
            "dimensions" => Some(Value::from_serialize(&store.dimensions)),
            "updates" => Some(Value::from_serialize(&store.updates)),
            "nodes" => Some(Value::from_serialize(&store.nodes)),
            "result" => Some(Value::from(store.result as usize)),
            "lanes" => Some(Value::from(store.lanes)),
            _ => None,
        },
        LinearOp::StoreOutputFunctionFold {
            ref initial,
            capture_start,
            ref program,
            result_base,
            count,
            condition,
            nested_when_true,
        } => match key {
            "initial" => Some(Value::from_serialize(initial)),
            "result_base" => Some(Value::from(result_base)),
            "count" => Some(Value::from(count)),
            "condition" => condition.map(|condition| Value::from(condition as usize)),
            "nested_when_true" => Some(Value::from(nested_when_true)),
            _ => fold_field(program, capture_start, key),
        },
        _ => None,
    }
}

pub(super) const FUNCTION_FOLD: super::OpKeys = &[
    "kind",
    "dst",
    "initial_start",
    "capture_start",
    "carried_count",
    "capture_count",
    "register_count",
    "domain",
    "update",
    "continuation",
];

pub(super) const GUARDED_FUNCTION_FOLD: super::OpKeys = &[
    "kind",
    "dst",
    "initial_start",
    "capture_start",
    "activation",
    "carried_count",
    "capture_count",
    "register_count",
    "domain",
    "update",
    "continuation",
];

pub(super) const FUNCTION_CONDITIONAL: super::OpKeys = &[
    "kind",
    "dst",
    "capture_start",
    "capture_count",
    "conditional_region",
    "target_widths",
    "result_count",
    "result_extent",
    "arms",
    "fallback_register_count",
    "fallback",
];

pub(super) const STORE_OUTPUT_FOLD_TENSOR_UPDATE: super::OpKeys = &[
    "kind",
    "output_start",
    "source_base",
    "source_stride",
    "dimensions",
    "updates",
    "nodes",
    "result",
    "lanes",
    "output_indices",
];

pub(super) const STORE_OUTPUT_FUNCTION_FOLD: super::OpKeys = &[
    "kind",
    "output_start",
    "initial",
    "capture_start",
    "carried_count",
    "capture_count",
    "register_count",
    "domain",
    "update",
    "continuation",
    "result_base",
    "count",
    "condition",
    "nested_when_true",
    "output_indices",
];

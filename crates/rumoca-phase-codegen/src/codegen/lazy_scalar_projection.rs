//! One demand-built scalar fallback shared by the legacy and plan views.

use super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use super::solve_lazy::SolveProgramsObject;
use crate::errors::{CodegenError, render_err};
use minijinja::{
    Value,
    value::{Enumerator, Object, ObjectRepr},
};
use rumoca_ir_solve as solve;
use std::sync::{Arc, OnceLock};

#[derive(Debug)]
enum Source {
    Compute(Arc<solve::ComputeBlock>),
    Visible(Arc<solve::SolveModel>),
    Scalar(Arc<solve::ScalarProgramBlock>),
}

#[derive(Debug)]
pub(super) struct LazyScalarProjection {
    source: Source,
    numbering: RegisterNumbering,
    scalar: OnceLock<Result<Arc<solve::ScalarProgramBlock>, CodegenError>>,
    plan: OnceLock<Result<Value, CodegenError>>,
}

impl LazyScalarProjection {
    fn new(source: Source, numbering: RegisterNumbering) -> Self {
        Self {
            source,
            numbering,
            scalar: OnceLock::new(),
            plan: OnceLock::new(),
        }
    }
    fn scalar(&self) -> Result<&Arc<solve::ScalarProgramBlock>, &CodegenError> {
        self.scalar
            .get_or_init(|| match &self.source {
                Source::Compute(block) => rumoca_eval_solve::to_scalar_program_block(block)
                    .map(Arc::new)
                    .map_err(CodegenError::from),
                Source::Visible(model) => model
                    .visible_projection()
                    .scalar_rows()
                    .map(Arc::new)
                    .map_err(|error| CodegenError::template(error.detail)),
                Source::Scalar(block) => Ok(block.clone()),
            })
            .as_ref()
    }
    fn plan(&self) -> Result<&Value, &CodegenError> {
        self.plan
            .get_or_init(|| {
                let scalar = self.scalar().map_err(Clone::clone)?;
                ScalarProgramPlan::new(scalar.clone(), self.numbering).map(Value::from_object)
            })
            .as_ref()
    }
    /// Apply the IR's register-version and fault analysis *after* expanding
    /// structured nodes. A linear solve can leave a factor unused even when
    /// none of its input rows contained a dead operation. Only consumers
    /// asking for the live scalar plan pay for this projection.
    fn live_plan(&self) -> Result<Value, CodegenError> {
        use solve::ScalarOutputPlacementView as Placement;
        let source = self.scalar().map_err(Clone::clone)?;
        let mut changed = false;
        let programs = source
            .programs()
            .iter()
            .map(|program| {
                let live = solve::prune_unread_pure_operations(program.clone());
                changed |= live.len() != program.len();
                live
            })
            .collect();
        if !changed {
            return self.plan().cloned().map_err(Clone::clone);
        }
        let spans = source.program_spans().to_vec();
        let block = match source.output_placements() {
            Placement::Dense { .. } => {
                solve::ScalarProgramBlock::with_program_spans(programs, spans)
            }
            Placement::Explicit(indices) => {
                solve::ScalarProgramBlock::with_output_indices(programs, spans, indices.to_vec())
            }
            Placement::ProgramRanges(ranges) => {
                solve::ScalarProgramBlock::with_program_output_placements(
                    programs,
                    spans,
                    ranges.to_vec(),
                )
            }
        }
        .map_err(|error| CodegenError::template(error.to_string()))?;
        ScalarProgramPlan::new(Arc::new(block), self.numbering).map(Value::from_object)
    }

    #[cfg(test)]
    pub(super) fn initialized(&self) -> bool {
        self.scalar.get().is_some()
    }
}

fn invalid(error: &CodegenError) -> Value {
    Value::from(render_err(error.to_string()).with_source(error.clone()))
}

impl Object for LazyScalarProjection {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["programs", "program_spans", "output_indices"])
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let key = key.as_str()?;
        if !matches!(key, "programs" | "program_spans" | "output_indices") {
            return None;
        }
        let scalar = match self.scalar() {
            Ok(scalar) => scalar,
            Err(error) => return Some(invalid(error)),
        };
        match key {
            "programs" => Some(Value::from_object(SolveProgramsObject {
                block: scalar.clone(),
            })),
            "program_spans" => Some(Value::from_serialize(scalar.program_spans())),
            "output_indices" => Some(Value::from_serialize(scalar.output_indices())),
            _ => None,
        }
    }
}

#[derive(Debug)]
struct LazyScalarPlan(Arc<LazyScalarProjection>);
impl Object for LazyScalarPlan {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&[
            "programs",
            "device_runs",
            "output_count",
            "stored_output_count",
            "uses_linear_solve_component",
        ])
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str()? == "live" {
            return Some(self.0.live_plan().unwrap_or_else(|error| invalid(&error)));
        }
        if !matches!(
            key.as_str()?,
            "programs"
                | "device_runs"
                | "output_count"
                | "stored_output_count"
                | "uses_linear_solve_component"
        ) {
            return None;
        }
        Some(match self.0.plan() {
            Ok(plan) => plan.get_item(key).unwrap_or_else(Value::from),
            Err(error) => invalid(error),
        })
    }
}

pub(super) fn views(
    block: Arc<solve::ComputeBlock>,
    numbering: RegisterNumbering,
) -> (Value, Value) {
    projection_views(Source::Compute(block), numbering)
}

pub(super) fn visible_views(model: Arc<solve::SolveModel>) -> (Value, Value) {
    projection_views(Source::Visible(model), RegisterNumbering::Issued)
}

pub(super) fn scalar_views(
    block: &solve::ScalarProgramBlock,
    numbering: RegisterNumbering,
) -> (Value, Value) {
    projection_views(Source::Scalar(Arc::new(block.clone())), numbering)
}

fn projection_views(source: Source, numbering: RegisterNumbering) -> (Value, Value) {
    let projection = Arc::new(LazyScalarProjection::new(source, numbering));
    (
        Value::from_dyn_object(projection.clone()),
        Value::from_object(LazyScalarPlan(projection)),
    )
}

/// Check compact metadata before rendering without constructing scalar rows.
pub(super) fn validate(block: &solve::ComputeBlock) -> Result<(), CodegenError> {
    block
        .validate_shape_contract("scalarize compute block")
        .map_err(rumoca_eval_solve::ScalarizeError::from)
        .map_err(CodegenError::from)
}

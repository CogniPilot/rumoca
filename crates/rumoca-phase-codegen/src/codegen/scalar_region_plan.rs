//! Template view of the regions of checked function-conditional and
//! function-fold programs.
//!
//! Each arm condition, arm result, conditional fallback, and fold update is its
//! own scalar program with a private register file. A region's `StoreOutput`/`StoreOutputRange`
//! write the region's outputs in order, so each is attached to its local
//! output ordinals, and every region operation is viewed exactly as a block
//! operation is.

use std::sync::Arc;

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;

/// The arms of one function-conditional program.
#[derive(Debug)]
pub(super) struct PlanArmsValue {
    pub(super) program: Arc<solve::FunctionConditionalProgram>,
}

impl Object for PlanArmsValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let arm = key.as_usize()?;
        (arm < self.program.arms.len()).then(|| {
            Value::from_object(PlanArmValue {
                program: Arc::clone(&self.program),
                arm,
            })
        })
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.program.arms.len())
    }
}

#[derive(Debug)]
struct PlanArmValue {
    program: Arc<solve::FunctionConditionalProgram>,
    arm: usize,
}

impl Object for PlanArmValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let part = match key.as_str()? {
            "condition" => RegionPart::Condition(self.arm),
            "result" => RegionPart::Result(self.arm),
            _ => return None,
        };
        Some(region_value(&self.program, part))
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["condition", "result"])
    }
}

#[derive(Debug, Clone, Copy)]
pub(super) enum RegionPart {
    Condition(usize),
    Result(usize),
    Fallback,
}

/// The template view of one region of `program`.
pub(super) fn region_value(
    program: &Arc<solve::FunctionConditionalProgram>,
    part: RegionPart,
) -> Value {
    planned(RegionSource::Conditional(Arc::clone(program), part))
}

/// The template view of the one-iteration update region of a fold `program`;
/// its stores write the next carried tuple in order.
pub(super) fn fold_update_value(program: &Arc<solve::FunctionFoldProgram>) -> Value {
    planned(RegionSource::FoldUpdate(Arc::clone(program)))
}

/// The template view of a bounded `while` fold's continuation region, or
/// none; its one store is the predicate checked before each pass.
pub(super) fn fold_continuation_value(program: &Arc<solve::FunctionFoldProgram>) -> Value {
    if program.continuation.is_none() {
        return Value::from(());
    }
    planned(RegionSource::FoldContinuation(Arc::clone(program)))
}

fn planned(source: RegionSource) -> Value {
    let region = PlanRegionValue { source };
    let targets = local_output_targets(region.ops());
    Value::from_object(region.with_targets(targets))
}

#[derive(Debug)]
enum RegionSource {
    Conditional(Arc<solve::FunctionConditionalProgram>, RegionPart),
    FoldUpdate(Arc<solve::FunctionFoldProgram>),
    FoldContinuation(Arc<solve::FunctionFoldProgram>),
}

#[derive(Debug)]
struct PlanRegionValue {
    source: RegionSource,
}

impl PlanRegionValue {
    fn ops(&self) -> &[solve::LinearOp] {
        match &self.source {
            RegionSource::Conditional(program, RegionPart::Condition(arm)) => {
                &program.arms[*arm].condition
            }
            RegionSource::Conditional(program, RegionPart::Result(arm)) => {
                &program.arms[*arm].result
            }
            RegionSource::Conditional(program, RegionPart::Fallback) => &program.fallback,
            RegionSource::FoldUpdate(program) => &program.update,
            RegionSource::FoldContinuation(program) => program
                .continuation
                .as_ref()
                .map_or(&[], |continuation| continuation.ops.as_slice()),
        }
    }

    fn register_count(&self) -> usize {
        match &self.source {
            RegionSource::Conditional(program, RegionPart::Condition(arm)) => {
                program.arms[*arm].condition_register_count
            }
            RegionSource::Conditional(program, RegionPart::Result(arm)) => {
                program.arms[*arm].result_register_count
            }
            RegionSource::Conditional(program, RegionPart::Fallback) => {
                program.fallback_register_count
            }
            RegionSource::FoldUpdate(program) => program.register_count,
            RegionSource::FoldContinuation(program) => program
                .continuation
                .as_ref()
                .map_or(0, |continuation| continuation.register_count),
        }
    }

    fn with_targets(self, targets: Vec<Option<Box<[usize]>>>) -> PlanRegionWithTargets {
        PlanRegionWithTargets {
            boolean_calls: solve::ScalarBooleanCall::in_program(self.ops()),
            region: self,
            targets: Arc::new(targets),
        }
    }
}

#[derive(Debug)]
struct PlanRegionWithTargets {
    region: PlanRegionValue,
    targets: Arc<Vec<Option<Box<[usize]>>>>,
    boolean_calls: std::collections::BTreeMap<usize, solve::ScalarBooleanCall>,
}

impl Object for PlanRegionWithTargets {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        match key.as_str()? {
            "ops" => Some(Value::from_object(PlanRegionOpsValue {
                region: Arc::clone(self),
            })),
            "register_count" => Some(Value::from(self.region.register_count())),
            _ => None,
        }
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["ops", "register_count"])
    }
}

#[derive(Debug)]
struct PlanRegionOpsValue {
    region: Arc<PlanRegionWithTargets>,
}

impl Object for PlanRegionOpsValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let index = key.as_usize()?;
        (index < self.region.region.ops().len()).then(|| {
            Value::from_object(PlanRegionOpValue {
                region: Arc::clone(&self.region),
                index,
            })
        })
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.region.region.ops().len())
    }
}

#[derive(Debug)]
struct PlanRegionOpValue {
    region: Arc<PlanRegionWithTargets>,
    index: usize,
}

impl Object for PlanRegionOpValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str()? == "boolean_call" {
            return self
                .region
                .boolean_calls
                .get(&self.index)
                .map(super::pure_call_families::scalar_boolean_call_value);
        }
        super::scalar_program_plan::op_field(
            &self.region.region.ops()[self.index],
            self.region.targets[self.index].as_deref(),
            key.as_str()?,
        )
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(super::scalar_program_plan::op_keys(
            &self.region.region.ops()[self.index],
        ))
    }
}

/// Each store's region-local output ordinals, in program order.
fn local_output_targets(ops: &[solve::LinearOp]) -> Vec<Option<Box<[usize]>>> {
    let mut next = 0usize;
    ops.iter()
        .map(|op| {
            let count = match op {
                solve::LinearOp::StoreOutput { .. } => 1,
                solve::LinearOp::StoreOutputRange { count, .. }
                | solve::LinearOp::StoreOutputFunctionFold { count, .. } => *count,
                solve::LinearOp::StoreOutputFoldTensorUpdate {
                    dimensions, lanes, ..
                } => dimensions
                    .iter()
                    .fold(*lanes, |count, extent| count * *extent as usize),
                _ => return None,
            };
            let targets = (next..next + count).collect::<Box<[usize]>>();
            next += count;
            Some(targets)
        })
        .collect()
}

#[cfg(test)]
mod tests {
    mod solve_program_fixtures;
    use super::*;

    /// `if y[1] > 0 then 2 else y[2]`: one arm and a fallback, one output.
    fn program() -> Arc<solve::FunctionConditionalProgram> {
        let condition = vec![
            solve::LinearOp::LoadY { dst: 0, index: 1 },
            solve::LinearOp::Const { dst: 1, value: 0.0 },
            solve::LinearOp::Compare {
                dst: 2,
                op: solve::CompareOp::Gt,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ];
        let result = vec![
            solve::LinearOp::Const { dst: 0, value: 2.0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let fallback = vec![
            solve::LinearOp::LoadY { dst: 0, index: 2 },
            solve::LinearOp::StoreOutput { src: 0 },
        ];
        let program =
            solve::FunctionConditionalProgram::checked(0, [1], [(condition, result)], fallback)
                .expect("the fixture conditional is checked");
        Arc::new(program)
    }

    fn render(template: &str) -> String {
        let program = program();
        let mut environment = minijinja::Environment::new();
        environment
            .add_template("regions", template)
            .expect("the fixture template parses");
        let context = minijinja::context! {
            arms => Value::from_object(PlanArmsValue { program: Arc::clone(&program) }),
            fallback => region_value(&program, RegionPart::Fallback),
        };
        environment
            .get_template("regions")
            .expect("the fixture template is registered")
            .render(context)
            .expect("the region views render")
    }

    /// A template walks the arms as a sequence, each arm and region as a map,
    /// and each region's operations as a sequence of maps, and every store
    /// carries its region-local output ordinal.
    #[test]
    fn region_views_enumerate_as_sequences_and_maps() {
        assert_eq!(
            render(
                "{{ arms|length }}\
                 {% for arm in arms %}|{{ arm|list|join(',') }}\
                 {% for part in arm %}|{{ arm[part]|list|join(',') }}:{{ arm[part].register_count }}\
                 {% for op in arm[part].ops %};{{ op|list|length > 0 }}{% endfor %}\
                 {% endfor %}{% endfor %}|{{ fallback.ops|length }}\
                 |{{ arms[0].result.ops[1].output_index }}|{{ arms[5] is undefined }}"
            ),
            "1|condition,result|ops,register_count:3;true;true;true;true\
             |ops,register_count:1;true;true|2|0|true"
        );
    }
}

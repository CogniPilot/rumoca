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
use rumoca_phase_solve::scalar_boolean_calls::ScalarBooleanCall;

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
        let demands = rumoca_phase_solve::status_call_demands::scalar_demands(self.ops());
        PlanRegionWithTargets {
            boolean_calls: ScalarBooleanCall::with_demands(self.ops(), &demands),
            call_demands: super::scalar_program_plan::scalar_call_symbols(demands),
            packed_calls: rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs::in_program(
                self.ops(),
            ),
            passed: solve::passed_pure_call_inputs(self.ops()),
            passed_constants: solve::passed_constant_call_inputs(self.ops()),
            region: self,
            targets: Arc::new(targets),
        }
    }
}

#[derive(Debug)]
struct PlanRegionWithTargets {
    region: PlanRegionValue,
    targets: Arc<Vec<Option<Box<[usize]>>>>,
    boolean_calls: std::collections::BTreeMap<usize, ScalarBooleanCall>,
    call_demands: std::collections::BTreeMap<usize, String>,
    packed_calls: std::collections::BTreeMap<
        usize,
        rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs,
    >,
    passed: Vec<solve::PassedCallInput>,
    /// Literal call inputs passed as immutable tables; their `Const`
    /// definitions are not emitted.
    passed_constants: Vec<solve::PassedConstantInput>,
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
            "register_extent" => Some(Value::from(self.region.register_count().max(1))),
            _ => None,
        }
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&["ops", "register_count", "register_extent"])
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
        let op = &self.region.region.ops()[self.index];
        let targets = self.region.targets[self.index].as_deref();
        match key.as_str()? {
            "boolean_call" => self
                .region
                .boolean_calls
                .get(&self.index)
                .map(super::pure_call_families::scalar_boolean_call_value),
            "call_demand" => self
                .region
                .call_demands
                .get(&self.index)
                .map(|suffix| Value::from(suffix.as_str())),
            "packed_call" => self
                .region
                .packed_calls
                .get(&self.index)
                .map(super::pure_call_families::scalar_packed_call_value),
            "passed_away" => Some(Value::from(
                self.region
                    .passed
                    .iter()
                    .any(|input| input.definitions.contains(&self.index))
                    || self
                        .region
                        .passed_constants
                        .iter()
                        .any(|input| input.definitions.contains(&self.index)),
            )),
            "passed_inputs" => Some(super::scalar_program_plan::passed_inputs(
                &self.region.passed,
                &self.region.passed_constants,
                self.index,
                op,
            )),
            "output_span" if matches!(op, solve::LinearOp::StoreOutputRange { .. }) => {
                let targets = targets?;
                Some(minijinja::context! {
                    start => *targets.first()?,
                    stride => 1,
                    descending => false,
                    count => targets.len(),
                })
            }
            field => super::scalar_program_plan::op_field(op, targets, field),
        }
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
    use std::num::NonZeroU64;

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

    fn render(program: Arc<solve::FunctionConditionalProgram>, template: &str) -> String {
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
                program(),
                "{{ arms|length }}\
                 {% for arm in arms %}|{{ arm|list|join(',') }}\
                 {% for part in arm %}|{{ arm[part]|list|join(',') }}:{{ arm[part].register_count }}\
                 {% for op in arm[part].ops %};{{ op|list|length > 0 }}{% endfor %}\
                 {% endfor %}{% endfor %}|{{ fallback.ops|length }}\
                 |{{ arms[0].result.ops[1].output_index }}|{{ arms[5] is undefined }}"
            ),
            "1|condition,result|ops,register_count,register_extent:3;true;true;true;true\
             |ops,register_count,register_extent:1;true;true|2|0|true"
        );
    }

    #[test]
    fn nested_ranges_issue_compact_local_output_spans() {
        use solve::LinearOp as Op;

        let condition = vec![Op::Const { dst: 0, value: 1.0 }, Op::StoreOutput { src: 0 }];
        let result = vec![
            Op::TensorLoad {
                dst_start: 0,
                input: solve::TensorInputKind::P,
                input_start: 0,
                count: 16,
                seed_start: None,
                lanes: 1,
            },
            Op::StoreOutput { src: 1 },
            Op::StoreOutputRange {
                start: 0,
                count: 8,
                stride: 2,
            },
        ];
        let program = solve::FunctionConditionalProgram::checked(
            0,
            [9],
            [(condition, result.clone())],
            result,
        )
        .unwrap();
        assert_eq!(
            render(
                Arc::new(program),
                concat!(
                    "{% for region in [arms[0].result, fallback] %}",
                    "{% set op = region.ops[2] %}",
                    "{{ region.ops[1].output_span is undefined }}:{{ op.output_span.start }}",
                    ":{{ op.output_span.stride }}:{{ op.output_span.descending }}",
                    ":{{ op.output_span.count }}:{{ op.stride }};",
                    "{% endfor %}",
                )
            ),
            "true:1:1:false:8:2;true:1:1:false:8:2;"
        );
    }

    #[test]
    fn branch_pure_calls_borrow_only_exclusively_read_parameter_ranges() {
        type Op = solve::LinearOp;
        let arithmetic = solve::SolveArithmeticProfile::BINARY64;
        let ty = solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![3])
            .unwrap();
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("guarded_parameter_range.mo"),
            0,
            1,
        );
        let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
            table.add_owner(
                solve::SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![ty.clone()],
                vec![solve::SolvePureCallOutput::result(ty)],
                span,
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        for (last_output, expected) in [(4, "true|12|true|true"), (0, "false|register|true|true")] {
            let condition = vec![Op::LoadP { dst: 0, index: 1 }, Op::StoreOutput { src: 0 }];
            let result = vec![
                Op::TensorLoad {
                    dst_start: 0,
                    input: solve::TensorInputKind::P,
                    input_start: 12,
                    count: 3,
                    seed_start: None,
                    lanes: 1,
                },
                Op::PureCall {
                    dst_start: 3,
                    input_starts: vec![0].into_boxed_slice(),
                    site: table.owners()[0].call_site(),
                },
                Op::StoreOutput { src: 3 },
                Op::StoreOutput { src: last_output },
            ];
            let fallback = vec![
                Op::Const { dst: 0, value: 0.0 },
                Op::StoreOutput { src: 0 },
                Op::StoreOutput { src: 0 },
            ];
            let program =
                solve::FunctionConditionalProgram::checked(0, [2], [(condition, result)], fallback)
                    .unwrap();
            assert_eq!(
                render(
                    Arc::new(program),
                    "{% set ops = arms[0].result.ops %}{{ ops[0].passed_away }}|\
                     {{ ops[1].passed_inputs[0].parameters|default('register') }}|\
                     {{ ops[1].packed_call is defined }}|{{ ops[0].packed_call is undefined }}",
                ),
                expected
            );
        }
    }
}

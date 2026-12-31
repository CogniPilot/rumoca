//! Target-neutral, lazy template view of scalar Solve programs.
//!
//! The plan preserves Solve-IR operation vocabulary and dense register
//! references. It validates and attaches each `StoreOutput` to its checked
//! output slot, but deliberately contains no target-language text.

use std::collections::{BTreeMap, BTreeSet};
use std::num::NonZeroUsize;
use std::ops::Range;
use std::sync::{Arc, OnceLock};

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;
use rumoca_phase_solve::call_result_views::CallResultViews;
use rumoca_phase_solve::scalar_boolean_calls::ScalarBooleanCall;

use crate::errors::CodegenError;

const ASSIGNMENT_STORE_GROUP: usize = 16;
const ASSIGNMENT_STORE_MAX_RANGE: usize = 64;
const DEVICE_MIN_BORROWED_RESULT_CELLS: usize = 16;

/// Estimate device printer expansion before enumerating each tensor cell.
pub(super) fn device_scalar_cost(program: &[solve::LinearOp]) -> usize {
    program
        .iter()
        .map(|op| match op {
            solve::LinearOp::StoreOutputRange { count, .. } => *count,
            _ => op.dst_register_count().max(1),
        })
        .fold(0usize, usize::saturating_add)
}

/// How a plan numbers the registers of its programs, chosen by the renderer
/// that prints them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum RegisterNumbering {
    /// As Solve issued them, for a renderer that emits every operation and
    /// reads every call input from its registers.
    Issued,
    /// For the C kernel (`scalar_op` of `fmi-c-kernel.jinja`) alone, which
    /// passes each proven pure-call input where its values are
    /// (`passed_inputs`) and does not emit the operation that defines it
    /// (`passed_away`): only the registers the emitted operations name,
    /// packed by lifetime (`rumoca_pass_workspace::pack_emitted_registers`).
    CKernel,
}

#[derive(Debug)]
struct ProgramMetadata {
    output_targets: Vec<Option<Range<usize>>>,
    call_demands: BTreeMap<usize, String>,
    boolean_calls: std::collections::BTreeMap<usize, ScalarBooleanCall>,
    packed_calls: std::collections::BTreeMap<
        usize,
        rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs,
    >,
    call_inputs: solve::BorrowedCallInputs,
    matrix_inputs: OnceLock<solve::BorrowedCallInputs>,
    lane_coordinates: OnceLock<BTreeMap<usize, Vec<Option<usize>>>>,
    call_results: OnceLock<CallResultViews>,
    output_count: usize,
    /// The width of the register file the program's operations name, in the
    /// plan's numbering.
    temporary_count: usize,
    /// The operations renumbered for the plan's numbering; `None` serves
    /// them as issued.
    renumbered: Option<Vec<solve::LinearOp>>,
    /// Per operation, the argument slot a shared row function's load reads
    /// its index from; empty for a program that is not shared.
    load_slots: Vec<Option<usize>>,
    /// The pure-call inputs the program passes where their values already
    /// are (`solve::passed_pure_call_inputs`); the operations that define
    /// them are not emitted.
    passed: Vec<solve::PassedCallInput>,
    /// The pure-call inputs the program passes as immutable literal tables
    /// (`solve::passed_constant_call_inputs`), and the `Const` operations
    /// that define them, which are not emitted.
    passed_constants: Vec<solve::PassedConstantInput>,
    omitted_input_definitions: BTreeSet<usize>,
    /// Store groups issued from the checked assignment when first requested.
    deferred: OnceLock<Option<solve::DeferredStores>>,
}

impl ProgramMetadata {
    /// The operations of program `index` of `block` in the plan's numbering.
    fn ops<'a>(
        &'a self,
        block: &'a solve::ScalarProgramBlock,
        index: usize,
    ) -> &'a [solve::LinearOp] {
        self.renumbered
            .as_deref()
            .unwrap_or(&block.programs()[index])
    }

    fn deferred(
        &self,
        block: &solve::ScalarProgramBlock,
        index: usize,
    ) -> Option<&solve::DeferredStores> {
        self.deferred
            .get_or_init(|| {
                block.deferred_assignment_stores(
                    index,
                    self.ops(block, index),
                    &self.load_slots,
                    NonZeroUsize::new(ASSIGNMENT_STORE_GROUP)?,
                    ASSIGNMENT_STORE_MAX_RANGE,
                )
            })
            .as_ref()
    }
}

#[derive(Debug)]
pub(super) struct ScalarProgramPlan {
    block: Arc<solve::ScalarProgramBlock>,
    metadata: Arc<Vec<ProgramMetadata>>,
}

impl ScalarProgramPlan {
    pub(super) fn new(
        block: Arc<solve::ScalarProgramBlock>,
        numbering: RegisterNumbering,
    ) -> Result<Self, CodegenError> {
        let metadata = Arc::new(build_metadata(&block, numbering)?);
        Ok(Self { block, metadata })
    }

    /// The register file one buffer reused across the plan's programs needs.
    pub(super) fn register_capacity(&self) -> usize {
        self.metadata
            .iter()
            .map(|program| program.temporary_count)
            .max()
            .unwrap_or(0)
    }

    /// The plan of shared row functions: per program, the argument slot of
    /// each load whose index the function reads from its argument table
    /// (`load_arg` on that operation).
    pub(super) fn with_load_slots(
        block: Arc<solve::ScalarProgramBlock>,
        slots: Vec<Vec<Option<usize>>>,
        numbering: RegisterNumbering,
    ) -> Result<Self, CodegenError> {
        let mut metadata = build_metadata(&block, numbering)?;
        if slots.len() != metadata.len() {
            return Err(CodegenError::template(
                "shared row slots do not match their programs",
            ));
        }
        for (program, slots) in metadata.iter_mut().zip(slots) {
            if slots.iter().any(Option::is_some) {
                program.boolean_calls.clear();
            }
            program.load_slots = slots;
        }
        Ok(Self {
            block,
            metadata: Arc::new(metadata),
        })
    }

    fn programs_value(&self, range: Range<usize>) -> Value {
        Value::from_object(PlanProgramsValue {
            block: self.block.clone(),
            metadata: self.metadata.clone(),
            range,
        })
    }

    /// Separate long device refreshes at checked program boundaries. A
    /// compact tensor operation contributes the number of scalar lanes the
    /// printer expands. Each run preserves the original assignment order.
    fn device_runs(&self) -> Vec<Value> {
        let mut runs = Vec::new();
        let mut start = 0;
        let mut cost = 0usize;
        for (index, program) in self.block.programs().iter().enumerate() {
            let program_cost = device_scalar_cost(program);
            if index > start
                && cost.saturating_add(program_cost) > super::me_projection::DEVICE_CHUNK_MAX_OPS
            {
                runs.push(self.programs_value(start..index));
                start = index;
                cost = 0;
            }
            cost = cost.saturating_add(program_cost);
        }
        if start < self.block.row_count() {
            runs.push(self.programs_value(start..self.block.row_count()));
        }
        runs
    }
}

impl Object for ScalarProgramPlan {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        match key.as_str()? {
            "programs" => Some(self.programs_value(0..self.block.row_count())),
            "device_runs" => Some(Value::from(self.device_runs())),
            "output_count" => Some(Value::from(self.block.output_count())),
            "stored_output_count" => Some(Value::from(self.block.stored_output_count())),
            "uses_linear_solve_component" => {
                Some(Value::from(self.block.uses_linear_solve_component()))
            }
            _ => None,
        }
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
}

#[derive(Debug)]
struct PlanProgramsValue {
    block: Arc<solve::ScalarProgramBlock>,
    metadata: Arc<Vec<ProgramMetadata>>,
    range: Range<usize>,
}

impl Object for PlanProgramsValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let index = key.as_usize()?;
        (index < self.range.len()).then(|| {
            Value::from_object(PlanProgramValue {
                block: self.block.clone(),
                metadata: self.metadata.clone(),
                index: self.range.start + index,
            })
        })
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.range.len())
    }
}

#[derive(Debug)]
struct PlanProgramValue {
    block: Arc<solve::ScalarProgramBlock>,
    metadata: Arc<Vec<ProgramMetadata>>,
    index: usize,
}

impl Object for PlanProgramValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let metadata = &self.metadata[self.index];
        match key.as_str()? {
            "ops" => Some(Value::from_object(PlanOpsValue {
                block: self.block.clone(),
                metadata: self.metadata.clone(),
                program_index: self.index,
            })),
            "span" => self
                .block
                .program_span(self.index)
                .map(Value::from_serialize),
            "output_count" => Some(Value::from(metadata.output_count)),
            "output_indices" => Some(Value::from_serialize(
                metadata
                    .output_targets
                    .iter()
                    .flatten()
                    .flat_map(|range| self.block.output_indices()[range.clone()].iter().copied())
                    .collect::<Vec<_>>(),
            )),
            "temporary_count" => Some(Value::from(metadata.temporary_count)),
            "temporary_extent" => Some(Value::from(metadata.temporary_count.max(1))),
            "flush_end" => metadata
                .deferred(&self.block, self.index)
                .map(|plan| Value::from_serialize(plan.end())),
            _ => None,
        }
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&[
            "ops",
            "span",
            "output_count",
            "output_indices",
            "temporary_count",
            "temporary_extent",
        ])
    }
}

#[derive(Debug)]
struct PlanOpsValue {
    block: Arc<solve::ScalarProgramBlock>,
    metadata: Arc<Vec<ProgramMetadata>>,
    program_index: usize,
}

impl Object for PlanOpsValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let op_index = key.as_usize()?;
        (op_index < self.block.programs()[self.program_index].len()).then(|| {
            Value::from_object(PlanOpValue {
                block: self.block.clone(),
                metadata: self.metadata.clone(),
                program_index: self.program_index,
                op_index,
            })
        })
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.block.programs()[self.program_index].len())
    }
}

#[derive(Debug)]
struct PlanOpValue {
    block: Arc<solve::ScalarProgramBlock>,
    metadata: Arc<Vec<ProgramMetadata>>,
    program_index: usize,
    op_index: usize,
}

impl PlanOpValue {
    fn call_result_field(&self, borrowed: bool) -> Option<Value> {
        if !matches!(self.op(), solve::LinearOp::PureCall { .. }) {
            return None;
        }
        let views = self.metadata[self.program_index]
            .call_results
            .get_or_init(|| {
                CallResultViews::prepare(
                    &self.block.programs()[self.program_index],
                    DEVICE_MIN_BORROWED_RESULT_CELLS,
                )
            });
        if borrowed {
            views.arguments(self.op_index).map(Value::from_serialize)
        } else {
            views
                .retains_result(self.op_index)
                .then(|| Value::from(self.op_index))
        }
    }

    fn op(&self) -> &solve::LinearOp {
        &self.metadata[self.program_index].ops(&self.block, self.program_index)[self.op_index]
    }

    fn scalar_field(&self, key: &str) -> Option<Value> {
        if key == "load_arg" {
            return self.metadata[self.program_index]
                .load_slots
                .get(self.op_index)
                .copied()
                .flatten()
                .map(Value::from);
        }
        if key == "output_span" {
            let span = self
                .block
                .program_output_span(self.program_index, self.op_index)?;
            return Some(minijinja::context! {
                start => span.start(),
                stride => span.stride(),
                descending => span.descending(),
                count => span.count(),
            });
        }
        op_field(
            self.op(),
            self.metadata[self.program_index].output_targets[self.op_index]
                .as_ref()
                .map(|range| &self.block.output_indices()[range.clone()]),
            key,
        )
    }

    fn deferral(&self) -> Option<&solve::DeferredStores> {
        self.metadata[self.program_index].deferred(&self.block, self.program_index)
    }
}

impl Object for PlanOpValue {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        if key.as_str()? == "boolean_call" {
            return self.metadata[self.program_index]
                .boolean_calls
                .get(&self.op_index)
                .map(super::pure_call_families::scalar_boolean_call_value);
        }
        if key.as_str()? == "call_demand" {
            return self.metadata[self.program_index]
                .call_demands
                .get(&self.op_index)
                .map(|s| Value::from(s.as_str()));
        }
        let metadata = &self.metadata[self.program_index];
        match key.as_str()? {
            "borrowed_matrix_inputs" | "borrowed_matrix_load" => {
                let matrices = metadata.matrix_inputs.get_or_init(|| {
                    solve::BorrowedCallInputs::derive_matrices(
                        &self.block.programs()[self.program_index],
                    )
                });
                return if key.as_str()? == "borrowed_matrix_inputs" {
                    matrices.arguments(self.op_index).map(Value::from_serialize)
                } else {
                    Some(Value::from(matrices.skips(self.op_index)))
                };
            }
            "packed_call" => {
                return metadata
                    .packed_calls
                    .get(&self.op_index)
                    .map(super::pure_call_families::scalar_packed_call_value);
            }
            "borrowed_call_inputs" => {
                return metadata
                    .call_inputs
                    .arguments(self.op_index)
                    .map(Value::from_serialize);
            }
            "lane_coordinate_inputs" => {
                if !matches!(self.op(), solve::LinearOp::PureCall { .. }) {
                    return None;
                }
                return metadata
                    .lane_coordinates
                    .get_or_init(|| {
                        super::scalar_lane_inputs::coordinates(
                            &self.block.programs()[self.program_index],
                        )
                    })
                    .get(&self.op_index)
                    .map(Value::from_serialize);
            }
            "borrowed_call_results" | "retained_call_result" => {
                return self.call_result_field(key.as_str()? == "borrowed_call_results");
            }
            "borrowed_tensor_load" => {
                return Some(Value::from(metadata.call_inputs.skips(self.op_index)));
            }
            "passed_away" => {
                return Some(Value::from(
                    metadata.omitted_input_definitions.contains(&self.op_index),
                ));
            }
            "passed_inputs" => {
                return Some(passed_inputs(
                    &metadata.passed,
                    &metadata.passed_constants,
                    self.op_index,
                    self.op(),
                ));
            }
            "flush" => {
                return self
                    .deferral()?
                    .flush_before(self.op_index)
                    .map(Value::from_serialize);
            }
            "held" => {
                return self
                    .deferral()?
                    .held_at(self.op_index)
                    .map(Value::from_serialize);
            }
            _ => {}
        }
        self.scalar_field(key.as_str()?)
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(op_keys(self.op()))
    }
}

/// Per input of the call `op` at `call`, how the renderer passes it: `none`
/// for its registers, else the proven parameter, coordinate, zero or literal
/// range; empty for an operation that is no pure call. A literal range names
/// the table the renderer declares before the call and lists its values.
pub(super) fn passed_inputs(
    passed: &[solve::PassedCallInput],
    constants: &[solve::PassedConstantInput],
    call: usize,
    op: &solve::LinearOp,
) -> Value {
    let count = match op {
        solve::LinearOp::PureCall { input_starts, .. }
        | solve::LinearOp::PureCallObservation { input_starts, .. }
        | solve::LinearOp::PureCallDirectional { input_starts, .. } => input_starts.len(),
        _ => 0,
    };
    let mut inputs = vec![Value::from(()); count];
    for input in passed.iter().filter(|input| input.call == call) {
        inputs[input.input] = match input.source {
            solve::PassedCallInputSource::Parameters { start } => {
                minijinja::context! { parameters => start }
            }
            solve::PassedCallInputSource::Coordinates { start } => {
                minijinja::context! { coordinates => start }
            }
            solve::PassedCallInputSource::Zeros => minijinja::context! { zeros => input.count },
        };
    }
    let site_inputs = match op {
        solve::LinearOp::PureCall { site, .. } => site.inputs(),
        _ => &[],
    };
    for input in constants.iter().filter(|input| input.call == call) {
        let real32 = binary32_literal(site_inputs.get(input.input), &input.values);
        let values: Vec<Value> = input
            .values
            .iter()
            .map(|&value| {
                minijinja::context! {
                    value => value.is_finite().then_some(value),
                    value_class => float_class(value),
                }
            })
            .collect();
        inputs[input.input] = minijinja::context! {
            constants => format!("rmc_call_literal_{}_{}", input.call, input.input),
            values => values,
            real32 => real32,
        };
    }
    Value::from(inputs)
}

/// The callee's Binary32 image of a literal Real input, when every value is
/// finite: the same rounding the wrapper's `(float)` import performs, done
/// once at generation so the call passes the image without converting it.
pub(super) fn binary32_literal(
    ty: Option<&solve::SolveValueType>,
    values: &[f64],
) -> Option<Vec<u32>> {
    let solve::SolveScalarType::Real {
        format: solve::SolveRealFormat::Binary32,
    } = ty?.element_type()
    else {
        return None;
    };
    values
        .iter()
        .map(|&value| {
            let rounded = value as f32;
            rounded.is_finite().then_some(rounded.to_bits())
        })
        .collect()
}

fn build_metadata(
    block: &solve::ScalarProgramBlock,
    numbering: RegisterNumbering,
) -> Result<Vec<ProgramMetadata>, CodegenError> {
    let mut output_ordinal = 0usize;
    let mut metadata = Vec::new();
    reserve_metadata(&mut metadata, block.programs().len())?;
    for (index, program) in block.programs().iter().enumerate() {
        metadata.push(build_program_metadata(
            program,
            block.output_indices(),
            &mut output_ordinal,
            block.program_register_count(index).ok_or_else(|| {
                CodegenError::template("scalar program has no register-capacity certificate")
            })?,
            numbering,
        )?);
    }
    validate_output_count(output_ordinal, block.output_indices().len())?;
    Ok(metadata)
}

fn reserve_metadata(
    metadata: &mut Vec<ProgramMetadata>,
    program_count: usize,
) -> Result<(), CodegenError> {
    metadata.try_reserve_exact(program_count).map_err(|_| {
        CodegenError::template("scalar program plan metadata exceeds host memory limits")
    })
}

fn build_program_metadata(
    program: &[solve::LinearOp],
    output_indices: &[usize],
    output_ordinal: &mut usize,
    issued_count: usize,
    numbering: RegisterNumbering,
) -> Result<ProgramMetadata, CodegenError> {
    let mut output_targets = Vec::new();
    output_targets
        .try_reserve_exact(program.len())
        .map_err(|_| {
            CodegenError::template("scalar program plan operation metadata exceeds host limits")
        })?;
    let mut output_count = 0usize;
    for op in program {
        output_targets.push(take_output_target(
            op,
            output_indices,
            output_ordinal,
            &mut output_count,
        )?);
    }
    let demands = rumoca_phase_solve::status_call_demands::scalar_demands(program);
    let passed_constants = solve::passed_constant_call_inputs(program);
    // Every analysis below reads the issued registers; the renumbering keeps
    // each operation at its index, so its results hold for either numbering.
    let passed = solve::passed_pure_call_inputs(program);
    let (renumbered, temporary_count) = match numbering {
        RegisterNumbering::Issued => (None, issued_count),
        RegisterNumbering::CKernel => {
            rumoca_pass_workspace::pack_emitted_registers(program, &passed)
                .unwrap_or((None, issued_count))
        }
    };
    let metadata = ProgramMetadata {
        output_targets,
        output_count,
        temporary_count,
        renumbered,
        load_slots: Vec::new(),
        call_inputs: solve::BorrowedCallInputs::derive(program),
        matrix_inputs: OnceLock::new(),
        lane_coordinates: OnceLock::new(),
        call_results: OnceLock::new(),
        boolean_calls: ScalarBooleanCall::with_demands(program, &demands),
        packed_calls: rumoca_phase_solve::literal_call_inputs::ScalarLiteralInputs::in_program(
            program,
        ),
        call_demands: scalar_call_symbols(demands),
        omitted_input_definitions: passed
            .iter()
            .flat_map(|input| input.definitions.clone())
            .chain(
                passed_constants
                    .iter()
                    .flat_map(|input| input.definitions.iter().copied()),
            )
            .collect(),
        passed,
        passed_constants,
        deferred: OnceLock::new(),
    };
    Ok(metadata)
}

pub(super) fn scalar_call_symbols(
    demands: BTreeMap<usize, solve::ScalarCallDemand>,
) -> BTreeMap<usize, String> {
    demands
        .into_iter()
        .map(|(index, demand)| {
            (
                index,
                super::pure_call_families::demand_suffix(&demand.reads),
            )
        })
        .collect()
}

fn take_output_target(
    op: &solve::LinearOp,
    output_indices: &[usize],
    output_ordinal: &mut usize,
    output_count: &mut usize,
) -> Result<Option<Range<usize>>, CodegenError> {
    let count = output_arity(op);
    if count == 0 {
        return no_output_target();
    }
    let end = output_ordinal
        .checked_add(count)
        .ok_or_else(|| CodegenError::template("scalar program plan output ordinal overflow"))?;
    output_indices.get(*output_ordinal..end).ok_or_else(|| {
        CodegenError::template(format!(
            "scalar program plan is missing output mappings #{}..{}",
            *output_ordinal, end
        ))
    })?;
    let targets = *output_ordinal..end;
    *output_ordinal = end;
    *output_count = output_count
        .checked_add(count)
        .ok_or_else(|| CodegenError::template("scalar program output count exceeds host range"))?;
    Ok(Some(targets))
}

/// Width of one checked output instruction, shared by blocks and nested regions.
pub(super) fn output_arity(op: &solve::LinearOp) -> usize {
    match op {
        solve::LinearOp::StoreOutput { .. } => 1,
        solve::LinearOp::StoreOutputRange { count, .. }
        | solve::LinearOp::StoreOutputFunctionFold { count, .. } => *count,
        solve::LinearOp::StoreOutputFoldTensorUpdate {
            dimensions, lanes, ..
        } => {
            dimensions
                .iter()
                .map(|extent| *extent as usize)
                .product::<usize>()
                * lanes
        }
        _ => 0,
    }
}

fn no_output_target() -> Result<Option<Range<usize>>, CodegenError> {
    Ok(Option::None)
}

fn validate_output_count(store_count: usize, mapping_count: usize) -> Result<(), CodegenError> {
    if store_count == mapping_count {
        Ok(())
    } else {
        Err(CodegenError::template(format!(
            "scalar program plan has {store_count} stores but {mapping_count} output mappings"
        )))
    }
}

pub(super) fn op_field(
    op: &solve::LinearOp,
    output_targets: Option<&[usize]>,
    key: &str,
) -> Option<Value> {
    match key {
        "kind" => return Some(Value::from(op.kind_name())),
        "dst" => return op.dst_register().map(|value| Value::from(value as usize)),
        // First region-local output a multi-output fold store writes.
        "output_start" => {
            return output_targets
                .and_then(<[usize]>::first)
                .map(|v| Value::from(*v));
        }
        _ => {}
    }
    if key == "output_indices" && output_arity(op) > 0 {
        return output_targets.map(Value::from_serialize);
    }
    load_field(op, key)
        .or_else(|| match op {
            solve::LinearOp::PureCallObservation {
                input_starts, site, ..
            } => match key {
                "input_starts" => Some(Value::from_serialize(input_starts)),
                "owner" => Some(Value::from(site.value_site().owner().index())),
                "predicate_outputs" => Some(Value::from_serialize(site.predicate_outputs())),
                _ => None,
            },
            solve::LinearOp::PureCall {
                input_starts, site, ..
            } => match key {
                "input_starts" => Some(Value::from_serialize(input_starts)),
                "owner" => Some(Value::from(site.owner().index())),
                _ => None,
            },
            solve::LinearOp::PureCallDirectional {
                input_starts, site, ..
            } => match key {
                "input_starts" => Some(Value::from_serialize(input_starts)),
                "owner" => Some(Value::from(site.owner().index())),
                _ => None,
            },
            _ => None,
        })
        .or_else(|| stateful_field(op, key))
        .or_else(|| {
            if let solve::LinearOp::LoadFunctionConditionalCaptureRange {
                index_start, count, ..
            } = op
            {
                return match key {
                    "index_start" => Some(Value::from(*index_start)),
                    "count" => Some(Value::from(*count)),
                    _ => None,
                };
            }
            if let solve::LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } = op
            {
                return match key {
                    "start" => Some(Value::from(*start as usize)),
                    "count" => Some(Value::from(*count)),
                    "stride" => Some(Value::from(*stride)),
                    "output_indices" => output_targets.map(Value::from_serialize),
                    _ => None,
                };
            }
            arithmetic_field(
                op,
                output_targets.and_then(|targets| targets.first().copied()),
                key,
            )
        })
}

// SPEC_0021: Exception - exhaustive LinearOp field dispatch keeps the template
// object schema auditable beside the equally exhaustive key catalog below.
// SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
#[allow(clippy::too_many_lines)]
fn load_field(op: &solve::LinearOp, key: &str) -> Option<Value> {
    use solve::LinearOp;
    match *op {
        LinearOp::Const { value, .. } => match key {
            "value" if value.is_finite() => Some(Value::from(value)),
            "bits" => Some(Value::from(value.to_bits())),
            "value_class" => Some(Value::from(float_class(value))),
            _ => None,
        },
        LinearOp::LoadY { index, .. }
        | LinearOp::LoadP { index, .. }
        | LinearOp::LoadSeed { index, .. }
        | LinearOp::LoadFoldCarried { index, .. }
        | LinearOp::LoadFoldCapture { index, .. }
        | LinearOp::LoadFunctionConditionalCapture { index, .. }
            if key == "index" =>
        {
            Some(Value::from(index))
        }
        LinearOp::LoadIndexedP {
            base, count, index, ..
        }
        | LinearOp::LoadIndexedSeed {
            base, count, index, ..
        } => match key {
            "base" => Some(Value::from(base)),
            "count" => Some(Value::from(count)),
            "index_ref" => Some(Value::from(index as usize)),
            _ => None,
        },
        LinearOp::LoadIndexedRegister {
            base,
            stride,
            ref dimensions,
            ref indices,
            ..
        } => match key {
            "base" => Some(Value::from(base)),
            "stride" => Some(Value::from(stride)),
            "dimensions" => Some(Value::from_serialize(dimensions)),
            "indices" => Some(Value::from_serialize(indices)),
            _ => None,
        },
        LinearOp::LoadIndexedFoldCarried {
            base,
            stride,
            ref dimensions,
            ref indices,
            ..
        }
        | LinearOp::LoadIndexedFoldCapture {
            base,
            stride,
            ref dimensions,
            ref indices,
            ..
        } => match key {
            "base" => Some(Value::from(base)),
            "stride" => Some(Value::from(stride)),
            "dimensions" => Some(Value::from_serialize(dimensions)),
            "indices" => Some(Value::from_serialize(indices)),
            _ => None,
        },
        LinearOp::Move { src, .. } if key == "src" => Some(Value::from(src as usize)),
        LinearOp::LoadFoldIndex { dimension, .. } if key == "dimension" => {
            Some(Value::from(dimension))
        }
        LinearOp::FunctionFold {
            initial_start,
            capture_start,
            ref program,
            ..
        } => match key {
            "initial_start" => Some(Value::from(initial_start as usize)),
            "capture_start" => Some(Value::from(capture_start as usize)),
            "carried_count" => Some(Value::from(program.carried_count)),
            "capture_count" => Some(Value::from(program.capture_count)),
            "register_count" => Some(Value::from(program.register_count)),
            "domain" => Some(Value::from_serialize(&program.domain)),
            "update" => Some(super::scalar_region_plan::fold_update_value(program)),
            "continuation" => Some(super::scalar_region_plan::fold_continuation_value(program)),
            _ => None,
        },
        LinearOp::GuardedFunctionFold {
            initial_start,
            capture_start,
            activation,
            ref program,
            ..
        } => match key {
            "initial_start" => Some(Value::from(initial_start as usize)),
            "capture_start" => Some(Value::from(capture_start as usize)),
            "activation" => Some(Value::from(activation as usize)),
            "carried_count" => Some(Value::from(program.carried_count)),
            "capture_count" => Some(Value::from(program.capture_count)),
            "register_count" => Some(Value::from(program.register_count)),
            "domain" => Some(Value::from_serialize(&program.domain)),
            "update" => Some(super::scalar_region_plan::fold_update_value(program)),
            "continuation" => Some(super::scalar_region_plan::fold_continuation_value(program)),
            _ => None,
        },
        LinearOp::FunctionConditional {
            capture_start,
            ref program,
            ..
        } => match key {
            "capture_start" => Some(Value::from(capture_start as usize)),
            "capture_count" => Some(Value::from(program.capture_count)),
            "conditional_region" => Some(Value::from_object(
                super::event_conditional_regions::ConditionalOccurrence(Arc::clone(program)),
            )),
            "target_widths" => Some(Value::from_serialize(&program.target_widths)),
            "result_count" => Some(Value::from(program.result_count)),
            "result_extent" => Some(Value::from(program.result_count.max(1))),
            "arms" => Some(Value::from_object(
                super::scalar_region_plan::PlanArmsValue {
                    program: Arc::clone(program),
                },
            )),
            "fallback_register_count" => Some(Value::from(program.fallback_register_count)),
            "fallback" => Some(super::scalar_region_plan::region_value(
                program,
                super::scalar_region_plan::RegionPart::Fallback,
            )),
            _ => None,
        },
        LinearOp::StoreOutputFoldTensorUpdate {
            source_base,
            source_stride,
            ref dimensions,
            ref updates,
            ref nodes,
            result,
            lanes,
        } => match key {
            "source_base" => Some(Value::from(source_base)),
            "source_stride" => Some(Value::from(source_stride)),
            "dimensions" => Some(Value::from_serialize(dimensions)),
            "updates" => Some(Value::from_serialize(updates)),
            "nodes" => Some(Value::from_serialize(nodes)),
            "result" => Some(Value::from(result as usize)),
            "lanes" => Some(Value::from(lanes)),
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
            "capture_start" => Some(Value::from(capture_start as usize)),
            "carried_count" => Some(Value::from(program.carried_count)),
            "capture_count" => Some(Value::from(program.capture_count)),
            "register_count" => Some(Value::from(program.register_count)),
            "domain" => Some(Value::from_serialize(&program.domain)),
            "update" => Some(super::scalar_region_plan::fold_update_value(program)),
            "continuation" => Some(super::scalar_region_plan::fold_continuation_value(program)),
            "result_base" => Some(Value::from(result_base)),
            "count" => Some(Value::from(count)),
            "condition" => condition.map(|condition| Value::from(condition as usize)),
            "nested_when_true" => Some(Value::from(nested_when_true)),
            _ => None,
        },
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
            "steps" => Some(Value::from(
                power
                    .steps()
                    .map(|step| match step {
                        solve::IntegerPowerStep::Seed => "Seed",
                        solve::IntegerPowerStep::Multiply => "Multiply",
                        solve::IntegerPowerStep::Square => "Square",
                    })
                    .collect::<Vec<_>>(),
            )),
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

fn float_class(value: f64) -> &'static str {
    match (
        value.is_nan(),
        value.is_infinite(),
        value.is_sign_negative(),
    ) {
        (true, _, _) => "nan",
        (false, true, true) => "negative_infinity",
        (false, true, false) => "positive_infinity",
        (false, false, _) => "finite",
    }
}

fn stateful_field(op: &solve::LinearOp, key: &str) -> Option<Value> {
    use solve::LinearOp;
    match *op {
        LinearOp::TableBounds { table_id, max, .. } => match key {
            "table_id" => Some(Value::from(table_id as usize)),
            "max" => Some(Value::from(max)),
            _ => None,
        },
        LinearOp::TableLookup {
            table_id,
            column,
            input,
            clock,
            ..
        } => match key {
            "start" => clock.map(|c| Value::from(c.start as usize)),
            "shift" => clock.map(|c| Value::from(c.shift as usize)),
            "table_id" => Some(Value::from(table_id as usize)),
            "column" => Some(Value::from(column as usize)),
            "input" => Some(Value::from(input as usize)),
            _ => None,
        },
        LinearOp::TableNextEvent {
            table_id,
            time,
            clock,
            ..
        } => match key {
            "start" => clock.map(|c| Value::from(c.start as usize)),
            "shift" => clock.map(|c| Value::from(c.shift as usize)),
            "table_id" => Some(Value::from(table_id as usize)),
            "time" => Some(Value::from(time as usize)),
            _ => None,
        },
        LinearOp::RandomInitialState {
            generator,
            local_seed,
            global_seed,
            state_len,
            state_index,
            ..
        } => match key {
            "generator" => Some(Value::from(random_generator_tag(generator))),
            "local_seed" => Some(Value::from(local_seed as usize)),
            "global_seed" => Some(Value::from(global_seed as usize)),
            "state_len" => Some(Value::from(state_len)),
            "state_index" => Some(Value::from(state_index)),
            _ => None,
        },
        LinearOp::RandomResult {
            generator,
            state_start,
            state_len,
            ..
        } => match key {
            "generator" => Some(Value::from(random_generator_tag(generator))),
            "state_start" => Some(Value::from(state_start as usize)),
            "state_len" => Some(Value::from(state_len)),
            _ => None,
        },
        LinearOp::RandomState {
            generator,
            state_start,
            state_len,
            state_index,
            ..
        } => match key {
            "generator" => Some(Value::from(random_generator_tag(generator))),
            "state_start" => Some(Value::from(state_start as usize)),
            "state_len" => Some(Value::from(state_len)),
            "state_index" => Some(Value::from(state_index)),
            _ => None,
        },
        LinearOp::ImpureRandomInit { seed, .. } if key == "seed" => {
            Some(Value::from(seed as usize))
        }
        LinearOp::ImpureRandom { id, call_site, .. } => match key {
            "id" => Some(Value::from(id as usize)),
            "call_site" => Some(Value::from(call_site)),
            _ => None,
        },
        LinearOp::ImpureRandomInteger {
            id,
            imin,
            imax,
            call_site,
            ..
        } => match key {
            "id" => Some(Value::from(id as usize)),
            "imin" => Some(Value::from(imin as usize)),
            "imax" => Some(Value::from(imax as usize)),
            "call_site" => Some(Value::from(call_site)),
            _ => None,
        },
        _ => None,
    }
}

fn arithmetic_field(
    op: &solve::LinearOp,
    output_target: Option<usize>,
    key: &str,
) -> Option<Value> {
    use solve::LinearOp;
    match *op {
        LinearOp::Unary { op, arg, .. } => match key {
            "operator" => Some(Value::from(op.kind_name())),
            "arg" => Some(Value::from(arg as usize)),
            _ => None,
        },
        LinearOp::Binary { op, lhs, rhs, .. } => match key {
            "operator" => Some(Value::from(op.kind_name())),
            "lhs" => Some(Value::from(lhs as usize)),
            "rhs" => Some(Value::from(rhs as usize)),
            _ => None,
        },
        LinearOp::Compare { op, lhs, rhs, .. } => match key {
            "operator" => Some(Value::from(op.kind_name())),
            "lhs" => Some(Value::from(lhs as usize)),
            "rhs" => Some(Value::from(rhs as usize)),
            _ => None,
        },
        LinearOp::Select {
            cond,
            if_true,
            if_false,
            ..
        } => match key {
            "cond" => Some(Value::from(cond as usize)),
            "if_true" => Some(Value::from(if_true as usize)),
            "if_false" => Some(Value::from(if_false as usize)),
            _ => None,
        },
        LinearOp::StoreOutput { src } => match key {
            "src" => Some(Value::from(src as usize)),
            "output_index" => output_target.map(Value::from),
            _ => None,
        },
        _ => None,
    }
}

// SPEC_0021: Exception - exhaustive LinearOp key dispatch is the single catalog
// used to enumerate every field exposed by the typed template object.
// SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
#[allow(clippy::too_many_lines)]
pub(super) fn op_keys(op: &solve::LinearOp) -> &'static [&'static str] {
    use solve::LinearOp;
    match op {
        LinearOp::Const { .. } => &["kind", "dst", "value", "value_class", "bits"],
        LinearOp::LoadTime { .. } => &["kind", "dst"],
        LinearOp::LoadY { .. } | LinearOp::LoadP { .. } | LinearOp::LoadSeed { .. } => {
            &["kind", "dst", "index"]
        }
        LinearOp::LoadFoldCarried { .. } => &["kind", "dst", "index"],
        LinearOp::LoadFoldIndex { .. } => &["kind", "dst", "dimension"],
        LinearOp::LoadFoldCapture { .. } => &["kind", "dst", "index"],
        LinearOp::LoadFunctionConditionalCapture { .. } => &["kind", "dst", "index"],
        LinearOp::LoadFunctionConditionalCaptureRange { .. } => {
            &["kind", "dst", "index_start", "count"]
        }
        LinearOp::LoadIndexedP { .. } | LinearOp::LoadIndexedSeed { .. } => {
            &["kind", "dst", "base", "count", "index_ref"]
        }
        LinearOp::LoadIndexedRegister { .. }
        | LinearOp::LoadIndexedFoldCarried { .. }
        | LinearOp::LoadIndexedFoldCapture { .. } => {
            &["kind", "dst", "base", "stride", "dimensions", "indices"]
        }
        LinearOp::Move { .. } => &["kind", "dst", "src"],
        LinearOp::LinearSolveComponent { .. } => {
            &["kind", "dst", "matrix_start", "rhs_start", "n", "component"]
        }
        LinearOp::DotProduct { .. } => &[
            "kind",
            "dst",
            "lhs_start",
            "rhs_start",
            "count",
            "lhs_stride",
            "rhs_stride",
        ],
        LinearOp::MatrixMultiply { .. } => &[
            "kind",
            "dst",
            "lhs_start",
            "rhs_start",
            "rows",
            "inner",
            "columns",
            "lanes",
        ],
        LinearOp::TensorBinary { .. } => &[
            "kind",
            "dst",
            "operator",
            "lhs_start",
            "rhs_start",
            "count",
            "lhs_stride",
            "rhs_stride",
            "lanes",
        ],
        LinearOp::TensorIntegerPower { .. } => &[
            "kind",
            "dst",
            "src_start",
            "count",
            "exponent",
            "reciprocal",
            "steps",
            "lanes",
        ],
        LinearOp::TensorCross { .. } => &["kind", "dst", "lhs_start", "rhs_start", "lanes"],
        LinearOp::TensorTranspose { .. } => &[
            "kind",
            "dst",
            "src_start",
            "rows",
            "columns",
            "element_width",
            "lanes",
        ],
        LinearOp::TensorConcatenate { .. } => {
            &["kind", "dst", "sources", "dimensions", "axis", "lanes"]
        }
        LinearOp::TensorUpdate { .. } => &[
            "kind",
            "dst",
            "base_start",
            "value_start",
            "dimensions",
            "subscripts",
            "lanes",
        ],
        LinearOp::TensorFill { .. } => &["kind", "dst", "value_start", "count", "lanes"],
        LinearOp::TensorIdentity { .. } => &["kind", "dst", "size", "lanes"],
        LinearOp::TensorLoad { .. } => &[
            "kind",
            "dst",
            "input",
            "input_start",
            "count",
            "seed_start",
            "lanes",
        ],
        LinearOp::Unary { .. } => &["kind", "dst", "operator", "arg"],
        LinearOp::Binary { .. } | LinearOp::Compare { .. } => {
            &["kind", "dst", "operator", "lhs", "rhs"]
        }
        LinearOp::Select { .. } => &["kind", "dst", "cond", "if_true", "if_false"],
        LinearOp::StoreOutput { .. } => &["kind", "src", "output_index"],
        LinearOp::StoreOutputRange { .. } => &[
            "kind",
            "start",
            "count",
            "stride",
            "output_indices",
            "output_span",
        ],
        LinearOp::TableBounds { .. } => &["kind", "dst", "table_id", "max"],
        LinearOp::TableLookup { clock: Some(_), .. } => &[
            "kind", "dst", "table_id", "column", "input", "start", "shift",
        ],
        LinearOp::TableNextEvent { clock: Some(_), .. } => {
            &["kind", "dst", "table_id", "time", "start", "shift"]
        }
        LinearOp::TableLookup { .. } => &["kind", "dst", "table_id", "column", "input"],
        LinearOp::TableNextEvent { .. } => &["kind", "dst", "table_id", "time"],
        LinearOp::RandomInitialState { .. } => &[
            "kind",
            "dst",
            "generator",
            "local_seed",
            "global_seed",
            "state_len",
            "state_index",
        ],
        LinearOp::RandomResult { .. } => &["kind", "dst", "generator", "state_start", "state_len"],
        LinearOp::RandomState { .. } => &[
            "kind",
            "dst",
            "generator",
            "state_start",
            "state_len",
            "state_index",
        ],
        LinearOp::ImpureRandomInit { .. } => &["kind", "dst", "seed"],
        LinearOp::ImpureRandom { .. } => &["kind", "dst", "id", "call_site"],
        LinearOp::ImpureRandomInteger { .. } => &["kind", "dst", "id", "imin", "imax", "call_site"],
        LinearOp::FunctionFold { .. } => &[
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
        ],
        LinearOp::GuardedFunctionFold { .. } => &[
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
        ],
        LinearOp::FunctionConditional { .. } => &[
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
        ],
        LinearOp::PureCallObservation { .. } => {
            &["kind", "dst", "input_starts", "owner", "predicate_outputs"]
        }
        LinearOp::PureCall { .. } | LinearOp::PureCallDirectional { .. } => {
            &["kind", "dst", "input_starts", "owner"]
        }
        LinearOp::StoreOutputFoldTensorUpdate { .. } => &[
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
        ],
        LinearOp::StoreOutputFunctionFold { .. } => &[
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
        ],
    }
}

fn random_generator_tag(generator: solve::RandomGenerator) -> &'static str {
    match generator {
        solve::RandomGenerator::Xorshift64Star => "Xorshift64Star",
        solve::RandomGenerator::Xorshift128Plus => "Xorshift128Plus",
        solve::RandomGenerator::Xorshift1024Star => "Xorshift1024Star",
    }
}

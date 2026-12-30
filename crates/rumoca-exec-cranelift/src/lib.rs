//! Cranelift compiled execution adapter for Solve-IR row blocks.
//!
//! This crate compiles already-lowered Solve-IR through Cranelift and exposes
//! callable residual/JVP functions. It does not use Jinja templates because
//! Cranelift is a programmatic JIT API rather than a textual-code target, and
//! it must not own Modelica semantics, DAE lowering, or structural rewrites.

mod checked_observation;
mod compute_block;
mod model_jacobian;
mod selected_program;
pub use checked_observation::{CompiledEventObservation, compile_event_observation};
pub mod compiler_cache;
mod emit;
pub mod fp_env;
pub use emit::typed_program::{CompiledCheckedF64Call, CompiledF64Call};
pub use model_jacobian::CompiledModelStateJacobian;
mod expansion;
pub use expansion::{
    EXPANSION_FLOOR, ExpansionCopy, ExpansionEntry, ExpansionReport, ExpansionSource,
    ForcedExpansion, record_expansion_report,
};

pub use compute_block::{
    CompiledComputeExpression, CompiledComputeJacobian, compile_expression_compute_block,
    compile_jacobian_compute_block,
};

use emit::typed_program::is_binary64;
use rumoca_core::ExternalTableData;
use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};
use std::{cell::RefCell, rc::Rc};

#[derive(Debug)]
pub enum CompileError {
    NonFinite {
        check: rumoca_ir_solve::SolveFiniteCheck,
        element: usize,
        span: Option<rumoca_core::Span>,
    },
    Backend(String),
    Input(String),
    MessageFormatting(rumoca_eval_solve::EvalSolveError),
    SourceOperation {
        kind: NativeSourceFault,
        message: String,
        span: Option<rumoca_core::Span>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeSourceFault {
    TensorIndex,
    LinearSolve,
    IntegerQuotient,
    ForeignBody,
    RecursionDepth,
    ScalarPayload,
    IntegerArithmetic,
    IntegerConversion,
    ExternalTable,
    RuntimeTensor,
}

impl std::fmt::Display for CompileError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NonFinite { check, element, .. } => {
                write!(f, "nonfinite {check:?} element {element}")
            }
            Self::Backend(msg) => write!(f, "cranelift execution error: {msg}"),
            Self::Input(msg) => write!(f, "invalid input: {msg}"),
            Self::MessageFormatting(error) => std::fmt::Display::fmt(error, f),
            Self::SourceOperation { message, .. } => write!(f, "invalid input: {message}"),
        }
    }
}

impl std::error::Error for CompileError {}

impl CompiledPureCallTable {
    /// The admission of `owner`, decided once when the table was built.
    pub fn owner_support(
        &self,
        owner: rumoca_ir_solve::SolvePureCallOwnerId,
    ) -> Option<&NativeOwnerSupport> {
        self.jit.owner_support(owner)
    }

    /// Whether the native helpers run the form `site` invokes; a form without
    /// one runs in the typed interpreter.
    pub fn executes(&self, site: rumoca_eval_solve::PureCallInvocation<'_>) -> bool {
        self.jit.executes(site)
    }

    /// Invoke one exact checked owner from flattened runtime storage values.
    ///
    /// `input_cells` and `output_cells` are caller-owned reusable final-ABI
    /// buffers; aggregate shapes remain in `site` and are not scalar IR.
    pub fn call_scalar_payload(
        &self,
        site: rumoca_eval_solve::PureCallInvocation<'_>,
        input: &[f64],
        output: &mut [f64],
        input_cells: &mut Vec<u64>,
        output_cells: &mut Vec<u64>,
    ) -> Result<(), CompileError> {
        Self::encode_payload(site, input, output, input_cells, output_cells)?;
        self.jit.call_cells(site, input_cells, output_cells)?;
        Self::decode_payload(site, output, output_cells)
    }

    /// Bind both the issued site and its native form before entering the solver.
    pub fn prepare_event_transaction(
        &self,
        program: &rumoca_ir_solve::EventTransactionProgram,
    ) -> Result<CompiledEventTransaction, CompileError> {
        Ok(CompiledEventTransaction {
            calls: self.clone(),
            transaction: self.jit.bind_transaction(program)?,
            cells: RefCell::default(),
        })
    }

    fn encode_payload(
        site: rumoca_eval_solve::PureCallInvocation<'_>,
        input: &[f64],
        output: &[f64],
        input_cells: &mut Vec<u64>,
        output_cells: &mut Vec<u64>,
    ) -> Result<(), CompileError> {
        let input_count = site.inputs().iter().try_fold(0usize, |count, value_type| {
            count
                .checked_add(value_type.scalar_count() as usize)
                .ok_or_else(|| CompileError::Input("typed input payload count overflows".into()))
        })?;
        let output_count = site
            .output_scalar_count()
            .ok_or_else(|| CompileError::Input("typed output payload count overflows".into()))?;
        if input.len() != input_count || output.len() != output_count {
            return Err(CompileError::Input(format!(
                "typed scalar payload has {}/{} values; expected {input_count}/{output_count}",
                input.len(),
                output.len()
            )));
        }
        input_cells.clear();
        input_cells.reserve(input_count);
        let mut input_offset = 0usize;
        for value_type in site.inputs() {
            let end = input_offset + value_type.scalar_count() as usize;
            encode_typed_cells(value_type, &input[input_offset..end], input_cells)?;
            input_offset = end;
        }
        output_cells.clear();
        output_cells.resize(output_count, 0);
        Ok(())
    }

    fn decode_payload(
        site: rumoca_eval_solve::PureCallInvocation<'_>,
        output: &mut [f64],
        output_cells: &[u64],
    ) -> Result<(), CompileError> {
        let mut checked_offset = 0;
        for value in site.outputs() {
            let value_type = value.value_type();
            let start = checked_offset;
            checked_offset += value_type.scalar_count() as usize;
            // Every Binary64 pattern is transportable. Validate the other
            // results before publishing any part of a mixed call.
            if is_binary64(value_type.element_type()) {
                continue;
            }
            for &cell in &output_cells[start..checked_offset] {
                checked_typed_scalar(value_type, cell)?;
            }
        }
        let mut output_offset = 0usize;
        for value in site.outputs() {
            let count = value.value_type().scalar_count() as usize;
            let end = output_offset + count;
            decode_typed_cells(
                value.value_type(),
                &output_cells[output_offset..end],
                &mut output[output_offset..end],
            )?;
            output_offset = end;
        }
        Ok(())
    }
}

fn encode_typed_cells(
    value_type: &rumoca_ir_solve::SolveValueType,
    values: &[f64],
    cells: &mut Vec<u64>,
) -> Result<(), CompileError> {
    use rumoca_ir_solve::SolveValueKind;
    if is_binary64(value_type.element_type()) {
        cells.extend(values.iter().copied().map(f64::to_bits));
        return Ok(());
    }
    for &value in values {
        let value = rumoca_eval_solve::typed_kind_from_scalar(value, value_type)
            .map_err(|error| CompileError::Input(error.to_string()))?;
        cells.push(match value {
            SolveValueKind::Real32(bits) => u64::from(bits),
            SolveValueKind::Real64(bits) => bits,
            SolveValueKind::Integer(integer) => integer as u64,
            SolveValueKind::Boolean(value) => u64::from(value),
        });
    }
    Ok(())
}

fn decode_typed_cells(
    value_type: &rumoca_ir_solve::SolveValueType,
    cells: &[u64],
    values: &mut [f64],
) -> Result<(), CompileError> {
    let pairs = values.iter_mut().zip(cells);
    if is_binary64(value_type.element_type()) {
        for (value, &bits) in pairs {
            *value = f64::from_bits(bits);
        }
    } else {
        for (value, &cell) in pairs {
            *value = checked_typed_scalar(value_type, cell)?;
        }
    }
    Ok(())
}

fn checked_typed_scalar(
    value_type: &rumoca_ir_solve::SolveValueType,
    cell: u64,
) -> Result<f64, CompileError> {
    use rumoca_ir_solve::{SolveRealFormat, SolveScalarType, SolveValueKind};
    let value = match value_type.element_type() {
        SolveScalarType::Real {
            format: SolveRealFormat::Binary32,
            ..
        } => SolveValueKind::Real32(cell as u32),
        SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
            ..
        } => SolveValueKind::Real64(cell),
        SolveScalarType::Integer(_) => SolveValueKind::Integer(cell as i64),
        SolveScalarType::Boolean => SolveValueKind::Boolean(cell != 0),
    };
    rumoca_eval_solve::checked_scalar_payload_value(value)
        .map_err(|error| CompileError::Input(error.to_string()))
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct CompiledInputRequirements {
    pub y_len: usize,
    pub p_len: usize,
    pub seed_len: usize,
}

impl CompiledInputRequirements {
    fn from_emit(requirements: emit::EmitInputRequirements) -> Self {
        Self {
            y_len: requirements.y_len,
            p_len: requirements.p_len,
            seed_len: requirements.seed_len,
        }
    }
}

/// Receives one program's staged outputs and may write the seed later
/// programs read; see [`CompiledJacobianV::call_selected_programs_committing`].
pub type ProgramCommit<'a, E> = dyn FnMut(usize, &[f64], &mut [f64]) -> Result<(), E> + 'a;

pub struct CompiledJacobianV {
    jit: Rc<emit::CompiledJacobianRows>,
    source: ScalarProgramBlock,
    output_placement: Option<OutputPlacement>,
    /// One JIT module for every projection application prepared from this
    /// source.
    projections: emit::SharedProjectionModule,
}

pub use emit::projection_jacobian::CompiledProjectionJacobian;
pub use emit::typed_program::{NativeFormDecline, NativeFormSupport, NativeOwnerSupport};

impl CompiledJacobianV {
    /// Retain one exact colored application of this compiled source owner.
    pub fn prepare_projection(
        &self,
        application: &rumoca_ir_solve::ProjectionJacobianApplication,
    ) -> Result<CompiledProjectionJacobian, CompileError> {
        let mut prepared = self.prepare_projections(&[application])?;
        Ok(prepared.remove(0))
    }

    /// Retain exact colored applications of this compiled source owner.
    /// Reuse single program entries and finalize the fused batches together.
    pub fn prepare_projections(
        &self,
        applications: &[&rumoca_ir_solve::ProjectionJacobianApplication],
    ) -> Result<Vec<CompiledProjectionJacobian>, CompileError> {
        if applications.is_empty() {
            return Ok(Vec::new());
        }
        let prepared = applications
            .iter()
            .map(|application| {
                if !self
                    .source
                    .shares_program_owner(application.canonical_source())
                {
                    return Err(CompileError::Input(
                        "projection application belongs to a different scalar-program owner".into(),
                    ));
                }
                Ok((*application).clone())
            })
            .collect::<Result<Vec<_>, _>>()?;
        CompiledProjectionJacobian::new_all(prepared, &self.source, &self.jit, &self.projections)
    }
    /// Execute one existing program once, retaining all local outputs.
    pub fn call_program_outputs(
        &self,
        program: usize,
        inputs: rumoca_eval_solve::JacobianEvalInputs<'_>,
        external_tables: &[ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<(), CompileError> {
        self.jit
            .call_program_outputs(program, inputs, external_tables, out)
    }

    /// Run only the listed programs in list order, committing each one's
    /// outputs before the next reads its seed. A failing program commits
    /// nothing and stops the sequence with earlier commits standing.
    pub fn call_selected_programs_committing<E: From<CompileError>>(
        &self,
        programs: &[usize],
        inputs: (&[f64], &[f64], f64),
        seed: &mut [f64],
        external_tables: &[ExternalTableData],
        commit: &mut ProgramCommit<'_, E>,
    ) -> Result<(), E> {
        self.jit
            .call_selected_programs_committing(programs, inputs, seed, external_tables, commit)
    }

    /// Output `offset` of each program at `coordinates`, in order, into `out`:
    /// what [`Self::call_program_output`] returns one call at a time.
    pub fn call_program_outputs_at(
        &self,
        coordinates: &[(usize, usize)],
        inputs: rumoca_eval_solve::JacobianEvalInputs<'_>,
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        self.jit
            .call_program_outputs_at(coordinates, inputs, external_tables, out)
    }

    /// Execute one output of one compiled program, using the prepared scalar
    /// view's `(program index, output offset)`. Sparse visible-output indices
    /// do not change this coordinate, and unrelated programs do not execute.
    pub fn call_program_output(
        &self,
        coordinate: (usize, usize),
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        external_tables: &[ExternalTableData],
    ) -> Result<f64, CompileError> {
        self.jit
            .call_program_output(coordinate, y, p, t, v, external_tables)
    }

    pub fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        self.call_with_external_tables(y, p, t, v, &[], out)
    }

    pub fn call_with_external_tables(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        call_with_output_placement(self.output_placement.as_ref(), out, |dense| {
            self.jit
                .call_with_external_tables(y, p, t, v, external_tables, dense)
        })
    }

    pub fn rows(&self) -> usize {
        self.jit.rows()
    }

    pub fn input_requirements(&self) -> CompiledInputRequirements {
        CompiledInputRequirements::from_emit(self.jit.input_requirements())
    }
}

pub struct CompiledExpressionRows {
    jit: Rc<emit::CompiledResidualRows>,
    source: ScalarProgramBlock,
    output_placement: Option<OutputPlacement>,
}

pub use selected_program::{CompiledExpressionProgram, CompiledJacobianProgram};

struct OutputPlacement {
    indices: Box<[usize]>,
    required_output_len: usize,
    scratch: RefCell<Vec<f64>>,
}

impl OutputPlacement {
    fn for_block(block: &ScalarProgramBlock) -> Option<Self> {
        let indices = block.output_indices();
        if indices.iter().copied().eq(0..indices.len()) {
            return None;
        }
        Some(Self {
            required_output_len: indices
                .iter()
                .copied()
                .max()
                .map_or(0, |index| index.saturating_add(1)),
            indices: indices.to_vec().into_boxed_slice(),
            scratch: RefCell::new(Vec::new()),
        })
    }
}

fn call_with_output_placement(
    placement: Option<&OutputPlacement>,
    out: &mut [f64],
    call: impl FnOnce(&mut [f64]) -> Result<(), CompileError>,
) -> Result<(), CompileError> {
    let Some(placement) = placement else {
        return call(out);
    };
    if out.len() < placement.required_output_len {
        return Err(CompileError::Input(format!(
            "compiled sparse output requires {} values, got {}",
            placement.required_output_len,
            out.len()
        )));
    }
    let mut scratch = placement.scratch.borrow_mut();
    scratch.resize(placement.indices.len(), 0.0);
    call(&mut scratch)?;
    for (&index, &value) in placement.indices.iter().zip(scratch.iter()) {
        out[index] = value;
    }
    Ok(())
}

/// Native machine-code helpers for one checked model-level typed pure-call
/// table. Clones share the one JIT module and therefore never recompile owners.
#[derive(Clone)]
pub struct CompiledPureCallTable {
    jit: Rc<emit::typed_program::CompiledPureCallTable>,
}

pub fn compile_pure_call_table(
    table: &rumoca_ir_solve::SolvePureCallTable,
) -> Result<CompiledPureCallTable, CompileError> {
    emit::typed_program::CompiledPureCallTable::compile(table)
        .map(|jit| CompiledPureCallTable { jit: Rc::new(jit) })
}

/// A checked event owner with reusable private buffers.
pub struct CompiledEventTransaction {
    calls: CompiledPureCallTable,
    transaction: emit::observation_carrier::Transaction,
    cells: RefCell<(Vec<u64>, Vec<u64>)>,
}

impl CompiledEventTransaction {
    /// A stop exposes only failed predicates.
    pub fn call(
        &self,
        input: &[f64],
        output: &mut [f64],
    ) -> Result<rumoca_eval_solve::EventTransactionOutcome, CompileError> {
        let site = rumoca_eval_solve::PureCallInvocation::Primal(self.transaction.site());
        let mut cells = self.cells.borrow_mut();
        let (arguments, results) = &mut *cells;
        CompiledPureCallTable::encode_payload(site, input, output, arguments, results)?;
        let outcome =
            self.calls
                .jit
                .call_transaction_cells(&self.transaction, arguments, results)?;
        if matches!(
            outcome,
            rumoca_eval_solve::EventTransactionOutcome::Returned(())
        ) {
            CompiledPureCallTable::decode_payload(site, output, results)?;
        }
        Ok(outcome)
    }
}

/// One native function containing an ordered sequence of exact algebraic
/// assignments. Each row writes directly to its compiler-owned solver-Y slot,
/// so later rows observe earlier writes exactly as in the causal interpreter.
pub struct CompiledAssignmentSchedule {
    jit: emit::CompiledAssignmentSchedule,
}

impl CompiledAssignmentSchedule {
    pub fn call(&self, y: &mut [f64], p: &[f64], t: f64) -> Result<(), CompileError> {
        self.jit.call(y, p, t)
    }

    pub fn call_with_external_tables(
        &self,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
    ) -> Result<(), CompileError> {
        self.jit.call_with_external_tables(y, p, t, external_tables)
    }

    pub fn rows(&self) -> usize {
        self.jit.rows()
    }
}

impl CompiledExpressionRows {
    /// Execute one retained source program and return all its local outputs.
    /// Products without independent program entries decline before execution.
    pub fn call_program_outputs(
        &self,
        program: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<bool, CompileError> {
        self.jit
            .call_program_outputs(program, y, p, t, external_tables, out)
    }

    /// Output `offset` of each program at `coordinates`, in order, into `out`:
    /// what [`Self::call_program_output`] returns one call at a time. `false`
    /// declines before any execution exactly when those calls would decline.
    pub fn call_program_outputs_at(
        &self,
        coordinates: &[(usize, usize)],
        inputs: (&[f64], &[f64], f64),
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<bool, CompileError> {
        self.jit
            .call_program_outputs_at(coordinates, inputs, external_tables, out)
    }

    /// Execute a complete source program and select its local output offset.
    /// Batched products without an independent program entry return `None`.
    pub fn call_program_output(
        &self,
        coordinate: (usize, usize),
        y: &[f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
    ) -> Result<Option<f64>, CompileError> {
        self.jit
            .call_program_output(coordinate, y, p, t, external_tables)
    }

    pub fn call(&self, y: &[f64], p: &[f64], t: f64, out: &mut [f64]) -> Result<(), CompileError> {
        self.call_with_external_tables(y, p, t, &[], out)
    }

    pub fn call_with_external_tables(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        call_with_output_placement(self.output_placement.as_ref(), out, |dense| {
            self.jit
                .call_with_external_tables(y, p, t, external_tables, dense)
        })
    }

    pub fn rows(&self) -> usize {
        self.jit.rows()
    }

    pub fn input_requirements(&self) -> CompiledInputRequirements {
        CompiledInputRequirements::from_emit(self.jit.input_requirements())
    }
}

pub fn compile_jacobian_scalar_program_block(
    rows: &ScalarProgramBlock,
) -> Result<CompiledJacobianV, CompileError> {
    let jit = emit::compile_jacobian_rows(rows.programs())?;
    Ok(CompiledJacobianV {
        jit: Rc::new(jit),
        source: rows.clone(),
        output_placement: OutputPlacement::for_block(rows),
        projections: emit::SharedProjectionModule::default(),
    })
}

pub fn compile_expression_scalar_program_block(
    rows: &ScalarProgramBlock,
) -> Result<CompiledExpressionRows, CompileError> {
    let jit = emit::compile_residual_rows(rows.programs())?;
    Ok(CompiledExpressionRows {
        jit: Rc::new(jit),
        source: rows.clone(),
        output_placement: OutputPlacement::for_block(rows),
    })
}

/// Compile independent residual program entries for algebraic projection.
/// Whole-block calls use the same entries, so program bodies are emitted once.
/// A block with shared conditional owners retains its aggregate batch instead.
pub fn compile_selectable_expression_scalar_program_block(
    rows: &ScalarProgramBlock,
    pure_calls: Option<&CompiledPureCallTable>,
) -> Result<CompiledExpressionRows, CompileError> {
    let jit = emit::compile_selectable_residual_rows(
        rows.programs(),
        pure_calls.map(|table| table.jit.clone()),
    )?;
    Ok(CompiledExpressionRows {
        jit: Rc::new(jit),
        source: rows.clone(),
        output_placement: OutputPlacement::for_block(rows),
    })
}

pub fn compile_expression_scalar_program_block_with_pure_calls(
    rows: &ScalarProgramBlock,
    pure_calls: &CompiledPureCallTable,
) -> Result<CompiledExpressionRows, CompileError> {
    let jit = emit::compile_residual_rows_with_pure_calls(rows.programs(), pure_calls.jit.clone())?;
    Ok(CompiledExpressionRows {
        jit: Rc::new(jit),
        source: rows.clone(),
        output_placement: OutputPlacement::for_block(rows),
    })
}

pub fn compile_jacobian_scalar_program_block_with_pure_calls(
    rows: &ScalarProgramBlock,
    pure_calls: &CompiledPureCallTable,
) -> Result<CompiledJacobianV, CompileError> {
    let jit = emit::compile_jacobian_rows_with_pure_calls(rows.programs(), pure_calls.jit.clone())?;
    Ok(CompiledJacobianV {
        jit: Rc::new(jit),
        source: rows.clone(),
        output_placement: OutputPlacement::for_block(rows),
        projections: emit::SharedProjectionModule::default(),
    })
}

pub fn compile_assignment_schedule(
    rows: &[Vec<LinearOp>],
    target_y_indices: &[usize],
) -> Result<CompiledAssignmentSchedule, CompileError> {
    emit::compile_assignment_schedule(rows, target_y_indices)
        .map(|jit| CompiledAssignmentSchedule { jit })
}

/// Compile ordered assignment rows over one slot vector; with `seed`, the rows
/// are forward-mode programs reading their AD seed from the slots starting
/// there, in place.
pub fn compile_assignment_schedule_with_pure_calls(
    rows: &[Vec<LinearOp>],
    target_y_indices: &[usize],
    seed: Option<usize>,
    pure_calls: &CompiledPureCallTable,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    emit::compile_assignment_schedule_with_pure_calls(
        rows,
        target_y_indices,
        seed,
        pure_calls.jit.clone(),
    )
    .map(|jit| CompiledAssignmentSchedule { jit })
}

pub fn compile_exact_assignment_schedule(
    source: &rumoca_ir_solve::ComputeBlock,
    owners: &rumoca_ir_solve::ContinuousRefreshOwners,
    schedule: &rumoca_ir_solve::ExactRefreshAssignmentSchedule,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    emit::compile_exact_assignment_schedule(source, owners, schedule, None)
        .map(|jit| CompiledAssignmentSchedule { jit })
}

/// Compile `schedules` together: a run of segments several of them hold is
/// compiled once. The results keep the order of `schedules`.
pub fn compile_exact_assignment_schedules_with_pure_calls(
    source: &rumoca_ir_solve::ComputeBlock,
    owners: &rumoca_ir_solve::ContinuousRefreshOwners,
    schedules: &[rumoca_ir_solve::ExactRefreshAssignmentSchedule],
    pure_calls: &CompiledPureCallTable,
) -> Result<Vec<CompiledAssignmentSchedule>, CompileError> {
    emit::compile_exact_assignment_schedules(
        source,
        owners,
        schedules,
        Some(pure_calls.jit.clone()),
    )
    .map(|schedules| {
        schedules
            .into_iter()
            .map(|jit| CompiledAssignmentSchedule { jit })
            .collect()
    })
}

#[cfg(test)]
mod tangent_lane_refusal_tests;

#[cfg(test)]
mod tests {
    mod assertions;
    mod integer_power;
    mod observation;
    mod owner_admission;
    mod projection_jacobian;
    mod recursive_groups;
    mod register_constants;
    mod scalar_integer_payload;
    mod selected_faults;
    mod selected_jvp;
    mod selected_residual;
    mod tensor_cross_order;
    mod torn_tangent_schedule;

    use super::*;
    use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};
    use std::num::NonZeroU64;

    fn fixture_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("exec_cranelift_source_53.mo"),
            0,
            1,
        )
    }

    fn selected_native_call<'program>(
        builder: &mut rumoca_ir_solve::TypedProgramBuilder<'program>,
        condition: rumoca_ir_solve::ProgramRegister<'program>,
        input: rumoca_ir_solve::ProgramRegister<'program>,
        output_type: &rumoca_ir_solve::SolveValueType,
        child: rumoca_ir_solve::SolvePureCallOwnerId,
        span: rumoca_core::Span,
    ) -> Result<
        Vec<rumoca_ir_solve::ProgramRegister<'program>>,
        rumoca_ir_solve::SolveProgramConstructionError,
    > {
        builder.conditional(
            condition,
            &[input],
            vec![output_type.clone()],
            span,
            |region, inputs, outputs| {
                let input = region.load(inputs[0], span)?;
                let values = region.call(child, &[input], span)?;
                region.store(outputs[0], values[0], span)
            },
            |region, inputs, outputs| {
                let input = region.load(inputs[0], span)?;
                region.store(outputs[0], input, span)
            },
        )
    }

    #[test]
    fn compiles_constant_scalar_program_block() {
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_span()
                .require_provenance("Cranelift constant fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable");
        let compiled = compile_expression_scalar_program_block(&rows).expect("compile row");
        let mut out = [0.0];

        compiled.call(&[], &[], 0.0, &mut out).expect("call row");

        assert_eq!(out[0], 3.0);
    }

    #[test]
    fn compiled_scalar_blocks_preserve_sparse_output_indices() {
        let span = fixture_span();
        let expressions = ScalarProgramBlock::with_output_indices(
            vec![
                vec![
                    LinearOp::Const { dst: 0, value: 2.0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                vec![
                    LinearOp::Const { dst: 0, value: 4.0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
            ],
            vec![span, span],
            vec![1, 3],
        )
        .expect("construct sparse expression rows");
        let compiled = compile_expression_scalar_program_block(&expressions)
            .expect("compile sparse expression rows");
        let mut expression_output = [-1.0; 4];
        compiled
            .call(&[], &[], 0.0, &mut expression_output)
            .expect("execute sparse expression rows");
        assert_eq!(expression_output, [-1.0, 2.0, -1.0, 4.0]);

        let jacobian = ScalarProgramBlock::with_output_indices(
            vec![
                vec![
                    LinearOp::LoadSeed { dst: 0, index: 0 },
                    LinearOp::StoreOutput { src: 0 },
                ],
                vec![
                    LinearOp::LoadSeed { dst: 0, index: 1 },
                    LinearOp::StoreOutput { src: 0 },
                ],
            ],
            vec![span, span],
            vec![1, 3],
        )
        .expect("construct sparse Jacobian rows");
        let compiled =
            compile_jacobian_scalar_program_block(&jacobian).expect("compile sparse Jacobian");
        let mut jacobian_output = [-1.0; 4];
        compiled
            .call(&[], &[], 0.0, &[7.0, 9.0], &mut jacobian_output)
            .expect("execute sparse Jacobian");
        assert_eq!(jacobian_output, [-1.0, 7.0, -1.0, 9.0]);
    }

    #[test]
    fn compiled_row_invokes_one_native_typed_owner() {
        let span = fixture_span();
        let provenance = span
            .require_provenance("Cranelift typed owner fixture")
            .expect("fixture span is source-backed");
        let integer_domain = rumoca_ir_solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX)
            .expect("full Integer domain");
        let profile = rumoca_ir_solve::SolveArithmeticProfile::construct(
            rumoca_ir_solve::SolveRealFormat::Binary64,
            integer_domain,
        );
        let real = rumoca_ir_solve::SolveValueType::scalar(rumoca_ir_solve::SolveScalarType::real(
            profile,
        ));
        let mut owner_id = None;
        let table = rumoca_ir_solve::SolvePureCallTable::construct(profile, |table| {
            owner_id = Some(table.add_owner(
                rumoca_ir_solve::SolvePureCallIdentity::issued(
                    NonZeroU64::new(1).expect("nonzero identity"),
                ),
                vec![real.clone(), real.clone()],
                vec![rumoca_ir_solve::SolvePureCallOutput::result(real.clone())],
                span,
                |program, inputs, outputs| {
                    let lhs = program.load(inputs[0], span)?;
                    let rhs = program.load(inputs[1], span)?;
                    let sum = program.binary(
                        rumoca_ir_solve::SolveBinaryOperator::Add,
                        lhs,
                        rhs,
                        span,
                    )?;
                    program.store(outputs[0], sum, span)
                },
            )?);
            Ok(())
        })
        .expect("construct typed owner");
        let owner = table
            .owner(owner_id.expect("owner was issued"))
            .expect("owner resolves");
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 4.0 },
                LinearOp::Const { dst: 1, value: 5.0 },
                LinearOp::PureCall {
                    dst_start: 2,
                    input_starts: vec![0, 1].into_boxed_slice(),
                    site: owner.call_site(),
                },
                LinearOp::StoreOutput { src: 2 },
            ]],
            provenance,
        )
        .expect("construct row");
        let pure_calls = compile_pure_call_table(&table).expect("compile typed owner table");
        let compiled = compile_expression_scalar_program_block_with_pure_calls(&rows, &pure_calls)
            .expect("compile row with typed owner");
        let mut output = [0.0];
        compiled
            .call(&[], &[], 0.0, &mut output)
            .expect("execute native typed owner");
        assert_eq!(output, [9.0]);
    }

    #[test]
    fn compiled_typed_owner_invokes_one_aggregate_transaction_payload() {
        let span = fixture_span();
        let integer_domain = rumoca_ir_solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX)
            .expect("full Integer domain");
        let profile = rumoca_ir_solve::SolveArithmeticProfile::construct(
            rumoca_ir_solve::SolveRealFormat::Binary64,
            integer_domain,
        );
        let reals = [
            1.25,
            -2.5,
            -0.0,
            f64::from_bits(1),
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::from_bits(0xfff8_0042_1234_5678),
        ];
        let tensor = rumoca_ir_solve::SolveValueType::tensor(
            rumoca_ir_solve::SolveScalarType::real(profile),
            vec![reals.len() as u32],
        )
        .unwrap();
        let integer = rumoca_ir_solve::SolveValueType::scalar(
            rumoca_ir_solve::SolveScalarType::integer(profile),
        );
        let boolean =
            rumoca_ir_solve::SolveValueType::scalar(rumoca_ir_solve::SolveScalarType::Boolean);
        let mut owner_id = None;
        let table = rumoca_ir_solve::SolvePureCallTable::construct(profile, |table| {
            owner_id = Some(table.add_owner(
                rumoca_ir_solve::SolvePureCallIdentity::issued(NonZeroU64::new(2).unwrap()),
                vec![tensor.clone(), integer.clone(), boolean],
                vec![
                    rumoca_ir_solve::SolvePureCallOutput::result(tensor),
                    rumoca_ir_solve::SolvePureCallOutput::result(integer),
                    rumoca_ir_solve::SolvePureCallOutput::assertion_predicate(),
                ],
                span,
                |program, inputs, outputs| {
                    let tensor = program.load(inputs[0], span)?;
                    let integer = program.load(inputs[1], span)?;
                    let predicate = program.load(inputs[2], span)?;
                    program.store(outputs[0], tensor, span)?;
                    program.store(outputs[1], integer, span)?;
                    program.store(outputs[2], predicate, span)
                },
            )?);
            Ok(())
        })
        .unwrap();
        let site = table
            .owner(owner_id.unwrap())
            .expect("owner resolves")
            .call_site();
        let compiled = compile_pure_call_table(&table).unwrap();
        let invocation = rumoca_eval_solve::PureCallInvocation::Primal(&site);
        let mut input = reals.to_vec();
        input.extend([-19.0, 1.0]);
        let mut output = vec![0.0; input.len()];
        let mut input_cells = Vec::new();
        let mut output_cells = Vec::new();

        compiled
            .call_scalar_payload(
                invocation,
                &input,
                &mut output,
                &mut input_cells,
                &mut output_cells,
            )
            .unwrap();

        assert_eq!(input_cells.len(), input.len());
        assert_eq!(output_cells.len(), input.len());
        assert_eq!(input_cells[..reals.len()], reals.map(f64::to_bits));
        assert_eq!(output_cells, input_cells);
        for (got, expected) in output.iter().zip(&input) {
            assert_eq!(got.to_bits(), expected.to_bits());
        }

        // A later inexact Integer must prevent publication of the Real prefix.
        output_cells[reals.len()] = 9_007_199_254_740_993;
        output.fill(77.0);
        let err = CompiledPureCallTable::decode_payload(invocation, &mut output, &output_cells)
            .unwrap_err();
        assert!(err.to_string().contains("not exactly representable"));
        assert!(output.iter().all(|&value| value == 77.0));
    }

    #[test]
    fn compiled_directional_owner_executes_checked_typed_jvp() {
        let span = fixture_span();
        let provenance = span
            .require_provenance("Cranelift directional owner fixture")
            .expect("fixture span is source-backed");
        let profile = rumoca_ir_solve::SolveArithmeticProfile::construct(
            rumoca_ir_solve::SolveRealFormat::Binary64,
            rumoca_ir_solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
        );
        let real = rumoca_ir_solve::SolveValueType::scalar(rumoca_ir_solve::SolveScalarType::real(
            profile,
        ));
        let table = rumoca_ir_solve::SolvePureCallTable::construct(profile, |table| {
            table.add_owner(
                rumoca_ir_solve::SolvePureCallIdentity::issued(NonZeroU64::new(3).unwrap()),
                vec![real.clone()],
                vec![rumoca_ir_solve::SolvePureCallOutput::result(real.clone())],
                span,
                |builder, inputs, outputs| {
                    let input = builder.load(inputs[0], span)?;
                    let square = builder.binary(
                        rumoca_ir_solve::SolveBinaryOperator::Multiply,
                        input,
                        input,
                        span,
                    )?;
                    builder.store(outputs[0], square, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let site = table.owners()[0]
            .call_site()
            .directional()
            .expect("square owner has a directional relation")
            .clone();
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::PureCallDirectional {
                    dst_start: 2,
                    input_starts: Box::new([0, 1]),
                    site,
                },
                LinearOp::StoreOutput { src: 3 },
            ]],
            provenance,
        )
        .unwrap();
        let pure_calls = compile_pure_call_table(&table).unwrap();
        let compiled =
            compile_expression_scalar_program_block_with_pure_calls(&rows, &pure_calls).unwrap();
        let mut output = [0.0];

        compiled.call(&[], &[], 0.0, &mut output).unwrap();

        assert_eq!(output, [6.0]);
    }

    #[test]
    fn repeated_directional_owner_calls_keep_distinct_inputs() {
        let span = fixture_span();
        let provenance = span
            .require_provenance("Cranelift repeated directional call fixture")
            .unwrap();
        let profile = rumoca_ir_solve::SolveArithmeticProfile::construct(
            rumoca_ir_solve::SolveRealFormat::Binary64,
            rumoca_ir_solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
        );
        let real = rumoca_ir_solve::SolveValueType::scalar(rumoca_ir_solve::SolveScalarType::real(
            profile,
        ));
        let table = rumoca_ir_solve::SolvePureCallTable::construct(profile, |table| {
            table.add_owner(
                rumoca_ir_solve::SolvePureCallIdentity::issued(NonZeroU64::new(4).unwrap()),
                vec![real.clone()],
                vec![rumoca_ir_solve::SolvePureCallOutput::result(real.clone())],
                span,
                |builder, inputs, outputs| {
                    let input = builder.load(inputs[0], span)?;
                    let square = builder.binary(
                        rumoca_ir_solve::SolveBinaryOperator::Multiply,
                        input,
                        input,
                        span,
                    )?;
                    builder.store(outputs[0], square, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let site = table.owners()[0]
            .call_site()
            .directional()
            .expect("square owner has a directional relation")
            .clone();
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 3.0 },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::PureCallDirectional {
                    dst_start: 2,
                    input_starts: Box::new([0, 1]),
                    site: site.clone(),
                },
                LinearOp::Const { dst: 4, value: 4.0 },
                LinearOp::Const { dst: 5, value: 2.0 },
                LinearOp::PureCallDirectional {
                    dst_start: 6,
                    input_starts: Box::new([4, 5]),
                    site,
                },
                LinearOp::StoreOutput { src: 3 },
                LinearOp::StoreOutput { src: 7 },
            ]],
            provenance,
        )
        .unwrap();
        let pure_calls = compile_pure_call_table(&table).unwrap();
        let compiled =
            compile_expression_scalar_program_block_with_pure_calls(&rows, &pure_calls).unwrap();
        let mut output = [0.0; 2];

        compiled.call(&[], &[], 0.0, &mut output).unwrap();

        assert_eq!(output, [6.0, 16.0]);
    }

    #[test]
    fn compiled_conditional_projections_share_issued_native_call_storage() {
        use rumoca_ir_solve::{
            SolveArithmeticProfile, SolveBinaryOperator, SolveIntegerDomain, SolvePureCallIdentity,
            SolvePureCallOutput, SolveRealFormat, SolveScalarType, SolveValue, SolveValueType,
        };

        let span = fixture_span();
        let profile = SolveArithmeticProfile::construct(
            SolveRealFormat::Binary64,
            SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
        );
        let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
        let real = SolveValueType::scalar(SolveScalarType::real(profile));
        let table = rumoca_ir_solve::SolvePureCallTable::construct(profile, |table| {
            let child = table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::new(20).unwrap()),
                vec![real.clone()],
                vec![SolvePureCallOutput::result(real.clone())],
                span,
                |builder, inputs, outputs| {
                    let input = builder.load(inputs[0], span)?;
                    let two = builder.constant(SolveValue::real(profile, 2.0), span)?;
                    let doubled =
                        builder.binary(SolveBinaryOperator::Multiply, input, two, span)?;
                    builder.store(outputs[0], doubled, span)
                },
            )?;
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::new(21).unwrap()),
                vec![boolean.clone(), real.clone()],
                vec![SolvePureCallOutput::result(real.clone())],
                span,
                |builder, inputs, outputs| {
                    let condition = builder.load(inputs[0], span)?;
                    let input = builder.load(inputs[1], span)?;
                    let first =
                        selected_native_call(builder, condition, input, &real, child, span)?;
                    let second =
                        selected_native_call(builder, condition, input, &real, child, span)?;
                    let sum =
                        builder.binary(SolveBinaryOperator::Add, first[0], second[0], span)?;
                    builder.store(outputs[0], sum, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let owner = &table.owners()[1];
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::Const { dst: 1, value: 3.0 },
                LinearOp::PureCall {
                    dst_start: 2,
                    input_starts: Box::new([0, 1]),
                    site: owner.call_site(),
                },
                LinearOp::StoreOutput { src: 2 },
            ]],
            span.require_provenance("conditional native invocation fixture")
                .unwrap(),
        )
        .unwrap();
        let pure_calls = compile_pure_call_table(&table).unwrap();
        let compiled =
            compile_expression_scalar_program_block_with_pure_calls(&rows, &pure_calls).unwrap();
        let mut output = [0.0];

        compiled.call(&[], &[], 0.0, &mut output).unwrap();

        assert_eq!(output, [12.0]);
    }

    #[test]
    fn compiled_expression_reports_input_requirements() {
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadY { dst: 0, index: 2 },
                LinearOp::LoadP { dst: 1, index: 1 },
                LinearOp::Binary {
                    dst: 2,
                    op: rumoca_ir_solve::BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]],
            fixture_span()
                .require_provenance("Cranelift input-requirement fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable");
        let compiled = compile_expression_scalar_program_block(&rows).expect("compile row");

        assert_eq!(
            compiled.input_requirements(),
            CompiledInputRequirements {
                y_len: 3,
                p_len: 2,
                seed_len: 0,
            }
        );
    }

    #[test]
    fn compiled_assignment_schedule_preserves_ordered_y_dependencies() {
        let rows = vec![
            vec![
                LinearOp::LoadP { dst: 0, index: 0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::Const { dst: 1, value: 2.0 },
                LinearOp::Binary {
                    dst: 2,
                    op: rumoca_ir_solve::BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
        ];
        let compiled = compile_assignment_schedule(&rows, &[1, 0]).expect("compile schedule");
        let mut y = [0.0, 0.0];

        assert_eq!(compiled.rows(), 2);
        compiled.call(&mut y, &[3.0], 0.0).expect("run schedule");

        assert_eq!(y, [6.0, 3.0]);
    }

    #[test]
    fn compiled_exact_owner_schedule_preserves_construction_order() {
        let source = ScalarProgramBlock::with_source_span(
            vec![
                vec![
                    LinearOp::LoadY { dst: 0, index: 1 },
                    LinearOp::Const { dst: 1, value: 3.0 },
                    LinearOp::Binary {
                        dst: 2,
                        op: rumoca_ir_solve::BinaryOp::Sub,
                        lhs: 0,
                        rhs: 1,
                    },
                    LinearOp::StoreOutput { src: 2 },
                ],
                vec![
                    LinearOp::LoadY { dst: 0, index: 0 },
                    LinearOp::LoadY { dst: 1, index: 1 },
                    LinearOp::Const { dst: 2, value: 2.0 },
                    LinearOp::Binary {
                        dst: 3,
                        op: rumoca_ir_solve::BinaryOp::Add,
                        lhs: 1,
                        rhs: 2,
                    },
                    LinearOp::Binary {
                        dst: 4,
                        op: rumoca_ir_solve::BinaryOp::Sub,
                        lhs: 0,
                        rhs: 3,
                    },
                    LinearOp::StoreOutput { src: 4 },
                ],
            ],
            fixture_span()
                .require_provenance("exact owner schedule fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture source is computable");
        let row = |owner, source, equation, target, expr_reg, expr_eval_len| {
            rumoca_ir_solve::AlgebraicRefreshRow::checked(
                rumoca_ir_solve::AlgebraicRefreshRowDraft {
                    owner_id: rumoca_ir_solve::RefreshRowOwnerId::checked(owner).unwrap(),
                    source: rumoca_ir_solve::RefreshScalarProgramSource::checked(0, source)
                        .unwrap(),
                    equation_index: equation,
                    output_offset: 0,
                    target_index: target,
                    assignment_target: Some(target),
                    assignment_shape: Some(rumoca_ir_solve::TargetAssignmentShape::Direct {
                        target_y_index: target,
                        expr_reg,
                        target_scale: 1.0,
                        expr_eval_len,
                    }),
                    direct_assignment_certified: true,
                    exact_assignment_certified: true,
                },
            )
            .unwrap()
        };
        let first = row(1, 0, 0, 1, 1, 2);
        let second = row(0, 1, 1, 0, 3, 4);
        let plan = rumoca_ir_solve::RefreshPlan {
            rows: vec![first, second],
            dynamic_causal_seed_rows: rumoca_ir_solve::RefreshRowSelection::checked(2, [0, 1])
                .unwrap(),
            ..Default::default()
        };
        let source = rumoca_ir_solve::ComputeBlock::from_scalar_program_block(source);
        let owners = rumoca_ir_solve::ContinuousRefreshOwners::checked_for_source(
            &source,
            plan,
            Default::default(),
            Default::default(),
            Default::default(),
            Default::default(),
            Vec::new(),
        )
        .expect("refresh owners should construct");
        let schedule = owners
            .exact_assignment_schedule(owners.algebraic().dynamic_causal_sequence)
            .expect("construction should freeze the exact order");
        let compiled = compile_exact_assignment_schedule(&source, &owners, schedule)
            .expect("compile owner schedule");
        let mut y = [0.0, 0.0];

        compiled.call(&mut y, &[], 0.0).expect("run schedule");

        assert_eq!(y, [5.0, 3.0]);
    }

    #[test]
    fn compiled_assignment_schedule_invalidates_loads_across_tensor_commits() {
        let rows = vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::TensorLoad {
                    dst_start: 0,
                    input: rumoca_ir_solve::TensorInputKind::P,
                    input_start: 0,
                    count: 1,
                    seed_start: None,
                    lanes: 1,
                },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::Const { dst: 1, value: 2.0 },
                LinearOp::Binary {
                    dst: 2,
                    op: rumoca_ir_solve::BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ],
        ];
        let compiled = compile_assignment_schedule(&rows, &[2, 1, 0]).expect("compile schedule");
        let mut y = [0.0, 0.0, 0.0];

        compiled.call(&mut y, &[3.0], 0.0).expect("run schedule");

        assert_eq!(y, [6.0, 3.0, 0.0]);
    }

    #[test]
    fn compiled_assignment_schedule_commits_shared_program_outputs_together() {
        let rows = vec![vec![
            LinearOp::LoadP { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
            LinearOp::LoadP { dst: 1, index: 1 },
            LinearOp::StoreOutput { src: 1 },
        ]];
        let compiled = compile_assignment_schedule(&rows, &[1, 0]).expect("compile schedule");
        let mut y = [0.0, 0.0];

        compiled
            .call(&mut y, &[3.0, 5.0], 0.0)
            .expect("run schedule");

        assert_eq!(y, [5.0, 3.0]);
    }

    #[test]
    fn compiled_assignment_schedule_prevalidates_before_mutating_y() {
        let rows = vec![vec![
            LinearOp::LoadP { dst: 0, index: 1 },
            LinearOp::StoreOutput { src: 0 },
        ]];
        let compiled = compile_assignment_schedule(&rows, &[0]).expect("compile schedule");
        let mut y = [7.0];

        compiled
            .call(&mut y, &[3.0], 0.0)
            .expect_err("short parameter input must fail");

        assert_eq!(y, [7.0]);
    }

    #[test]
    fn compiled_jacobian_reports_seed_requirements() {
        let rows = ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::LoadSeed { dst: 0, index: 2 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_span()
                .require_provenance("Cranelift Jacobian fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture program is computable");
        let compiled = compile_jacobian_scalar_program_block(&rows).expect("compile row");

        assert_eq!(
            compiled.input_requirements(),
            CompiledInputRequirements {
                y_len: 0,
                p_len: 0,
                seed_len: 3,
            }
        );
    }
}

#[cfg(test)]
mod native_admission_tests;

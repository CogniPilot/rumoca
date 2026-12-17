// SPEC_0021 file-size exception: Cranelift emission still keeps builder state,
// intrinsic lowering, and ABI glue together. split plan: move intrinsic
// lowering and memory/ABI helpers into focused emitter submodules.
use super::CompileError;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{AbiParam, InstBuilder, MemFlags, StackSlot, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_jit::JITModule;
use cranelift_module::{FuncId, Linkage, Module};
use rumoca_core::ExternalTableData;
#[cfg(test)]
use rumoca_eval_solve::{
    eval_table_bound_value_in, eval_table_lookup_slope_value_in, eval_table_lookup_value_in,
    eval_time_table_next_event_value_in,
};
use rumoca_ir_solve::{
    BinaryOp, CompareOp, FoldTensorUpdateStore, IntegerPower, IntegerPowerStep, LinearOp,
    MatrixProductShape, ScalarProgramBlock, UnaryOp,
};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

mod call_batch;
mod expansion;
mod host_runtime;
mod input_validation;
#[cfg(test)]
mod interpreter;
mod native_entry_trace;
mod native_fault;
pub(crate) mod observation_carrier;
mod output_ranges;
mod owned_jit_module;
mod projection_batch;
pub(crate) mod projection_jacobian;
mod register_allocation;
mod register_constants;
mod register_storage;
#[cfg(test)]
mod register_storage_tests;
mod scratch;
#[cfg(test)]
pub(crate) use scratch::{
    elided_frames_on_this_thread, grown_chunks_on_this_thread, growth_calls_on_this_thread,
};
mod selected_jvp;
mod selected_residual;
mod status;
mod tensor_kernel;
pub(crate) mod typed_program;

use host_runtime::{host_jit_builder, register_math_symbols, with_active_external_tables};
pub(crate) use input_validation::InputRequirements as EmitInputRequirements;
#[cfg(test)]
use input_validation::input_compile_error;
use input_validation::{
    InputRequirements, input_requirements_for_linear_ops, input_requirements_for_plans,
    row_input_requirements, validate_input_requirements, validate_output_len,
};
#[cfg(test)]
use interpreter::execute_row;
use native_entry_trace::EntryUse;
use owned_jit_module::{OwnedJitModule, declare_far_call_in_func};
pub(crate) use projection_batch::SharedProjectionModule;
#[cfg(test)]
use rumoca_ir_solve::resolve_indexed_slot;
pub(crate) use scratch::NativeScratch;
pub(crate) use tensor_kernel::{
    CompiledTensorKernels, DirectionalKernels, KernelFrame, KernelId, KernelKind, KernelProgram,
    ResidualKernels,
};

// Each compiled program writes its outputs through the trailing `*mut f64`
// pointer (one program may emit several outputs via consecutive StoreOutputs).
type ResidualRowFn =
    unsafe extern "C" fn(*const f64, *const f64, f64, *mut f64, *mut NativeScratch) -> u8;
type ResidualChunkFn =
    unsafe extern "C" fn(*const f64, *const f64, f64, *mut f64, *mut f64, *mut NativeScratch) -> u8;
type JacobianRowFn = unsafe extern "C" fn(
    *const f64,
    *const f64,
    f64,
    *const f64,
    *mut f64,
    *mut NativeScratch,
) -> u8;
type AssignmentScheduleFn =
    unsafe extern "C" fn(*mut f64, *const f64, f64, *mut NativeScratch) -> u8;

#[derive(Clone)]
enum RowPlan {
    Simple(SimpleRowPlan),
    General(GeneralRowPlan),
}

struct CompiledResidualRow {
    plan: RowPlan,
    #[cfg(test)]
    interpreter_supported: bool,
}

struct CompiledResidualJit {
    usage: EntryUse,
    jit: ResidualJit,
    scratch: scratch::ScratchOwner,
    register_count: usize,
    output_start: usize,
    output_count: usize,
}

enum ResidualJit {
    Whole(ResidualRowFn),
    Chunked(Box<[ResidualChunkFn]>),
}

#[derive(Clone, Copy)]
enum TensorOffsetPurpose {
    Access,
    PatchMatch,
}

enum LoweredConditionalOutput {
    Value(cranelift_codegen::ir::Value),
    TapeRange {
        pointer: cranelift_codegen::ir::Value,
        start: u32,
        count: usize,
        stride: usize,
    },
}

struct CompiledJacobianRow {
    usage: EntryUse,
    plan: RowPlan,
    jit: JacobianRowFn,
    scratch: scratch::ScratchOwner,
    #[cfg(test)]
    interpreter_supported: bool,
}

/// One entry of a whole-set Jacobian call: consecutive programs compiled as
/// one function, or a single program through its own function.
enum JacobianWholeEntry {
    Batch {
        usage: EntryUse,
        jit: JacobianRowFn,
        scratch: scratch::ScratchOwner,
        rows: std::ops::Range<usize>,
        output_start: usize,
        output_count: usize,
    },
    Row(usize),
}

struct JacobianCallContext<'a> {
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    v: &'a [f64],
    #[cfg(test)]
    external_tables: &'a [ExternalTableData],
}

/// The runtime inputs read while interpreting one row: state `y`, parameters
/// `p`, time `t`, the optional directional `seed` (present for Jacobian rows),
/// and the active external tables. Grouped so the interpreter entry points take
/// one input bundle instead of five separate arguments.
#[derive(Clone, Copy)]
struct RowInputs<'a> {
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    #[cfg(test)]
    seed: Option<&'a [f64]>,
    #[cfg(test)]
    external_tables: &'a [ExternalTableData],
}

#[derive(Clone)]
struct SimpleRowPlan {
    #[cfg(test)]
    ops: Box<[SimpleOp]>,
    reg_count: usize,
    output_srcs: Box<[usize]>,
    input_requirements: InputRequirements,
}

#[derive(Clone)]
struct GeneralRowPlan {
    #[cfg(test)]
    ops: Box<[LinearOp]>,
    reg_count: usize,
    output_srcs: Box<[usize]>,
    input_requirements: InputRequirements,
}

impl RowPlan {
    /// Number of outputs this program writes (one per StoreOutput).
    fn output_count(&self) -> usize {
        match self {
            RowPlan::Simple(plan) => plan.output_srcs.len(),
            RowPlan::General(plan) => plan.output_srcs.len(),
        }
    }

    fn register_count(&self) -> usize {
        match self {
            RowPlan::Simple(plan) => plan.reg_count,
            RowPlan::General(plan) => plan.reg_count,
        }
    }
}

#[cfg(test)]
#[derive(Clone, Copy)]
enum SimpleOp {
    Const {
        dst: u32,
        value: f64,
    },
    LoadTime {
        dst: u32,
    },
    LoadY {
        dst: u32,
        index: u32,
    },
    LoadP {
        dst: u32,
        index: u32,
    },
    Unary {
        dst: u32,
        op: UnaryOp,
        arg: u32,
    },
    Binary {
        dst: u32,
        op: BinaryOp,
        lhs: u32,
        rhs: u32,
    },
    Compare {
        dst: u32,
        op: CompareOp,
        lhs: u32,
        rhs: u32,
    },
    Select {
        dst: u32,
        cond: u32,
        if_true: u32,
        if_false: u32,
    },
}

pub(crate) struct CompiledResidualRows {
    _pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    rows: Vec<CompiledResidualRow>,
    /// The rows' total output count, fixed when they are compiled.
    output_count: usize,
    /// Whether the rows may read external tables (see
    /// `CraneliftEmitter::reads_external_tables`); rows that cannot are called
    /// without installing the caller's tables.
    reads_external_tables: bool,
    jits: Vec<CompiledResidualJit>,
    /// For selectable rows, the same rows compiled as residual batches for
    /// whole-block calls, which would otherwise enter every program's own
    /// function in turn; empty when `jits` already serve whole calls.
    whole_jits: Vec<CompiledResidualJit>,
    selectable: bool,
    input_requirements: InputRequirements,
    regs_scratch: RefCell<Vec<f64>>,
    output_scratch: RefCell<Vec<f64>>,
    transaction_scratch: RefCell<Vec<f64>>,
    jit_call_count: Cell<usize>,
    _module: OwnedJitModule,
}

pub(crate) struct CompiledAssignmentSchedule {
    _pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    slices: Vec<AssignmentScheduleFn>,
    scratch: scratch::ScratchOwner,
    input_requirements: InputRequirements,
    required_y_len: usize,
    rows: usize,
    _module: OwnedJitModule,
}

impl CompiledAssignmentSchedule {
    pub(crate) fn call(&self, y: &mut [f64], p: &[f64], t: f64) -> Result<(), CompileError> {
        self.call_with_external_tables(y, p, t, &[])
    }

    pub(crate) fn call_with_external_tables(
        &self,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
    ) -> Result<(), CompileError> {
        validate_input_requirements(self.input_requirements, y, p, None)?;
        if y.len() < self.required_y_len {
            return Err(CompileError::Input(format!(
                "assignment schedule requires {} y values, got {}",
                self.required_y_len,
                y.len()
            )));
        }
        with_active_external_tables(external_tables, || {
            for slice in &self.slices {
                // SAFETY: compilation validates every input load and target offset;
                // the checks above establish both against these exact slices.
                let status = self
                    .scratch
                    .invoke(|arena| unsafe { slice(y.as_mut_ptr(), p.as_ptr(), t, arena) });
                status::check(status)?;
            }
            Ok(())
        })
    }

    pub(crate) fn rows(&self) -> usize {
        self.rows
    }
}

impl CompiledResidualRows {
    /// Run `call` with `tables` installed when these rows can read them.
    fn with_tables<R>(&self, tables: &[ExternalTableData], call: impl FnOnce() -> R) -> R {
        if self.reads_external_tables {
            with_active_external_tables(tables, call)
        } else {
            call()
        }
    }

    #[cfg(test)]
    pub(crate) fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        self.call_with_external_tables(y, p, t, &[], out)
    }

    pub(crate) fn call_with_external_tables(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        let output_count = self.output_count;
        validate_output_len(out, output_count)?;
        validate_input_requirements(self.input_requirements, y, p, None)?;
        let inputs = RowInputs {
            y,
            p,
            t,
            #[cfg(test)]
            seed: None,
            #[cfg(test)]
            external_tables,
        };
        self.with_tables(external_tables, || {
            let mut staged = self.transaction_scratch.borrow_mut();
            resize_native_outputs(&mut staged, output_count)?;
            self.call_active(inputs, output_count, &mut staged)?;
            out[..output_count].copy_from_slice(&staged);
            Ok(())
        })
    }

    pub(crate) fn rows(&self) -> usize {
        self.rows.len()
    }

    pub(crate) fn input_requirements(&self) -> InputRequirements {
        self.input_requirements
    }

    fn record_jit_call(&self) {
        self.jit_call_count
            .set(self.jit_call_count.get().saturating_add(1));
    }

    fn call_active(
        &self,
        inputs: RowInputs<'_>,
        _output_count: usize,
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        let mut regs_scratch = self.regs_scratch.borrow_mut();
        let jits = if self.whole_jits.is_empty() {
            &self.jits
        } else {
            &self.whole_jits
        };
        for compiled in jits {
            compiled.usage.record("residual_whole");
            let output =
                &mut out[compiled.output_start..compiled.output_start + compiled.output_count];
            let status = unsafe {
                call_residual_jit(
                    compiled,
                    &mut regs_scratch,
                    inputs.y,
                    inputs.p,
                    inputs.t,
                    output,
                )
            };
            self.record_jit_call();
            status::check(status)?;
        }
        #[cfg(test)]
        if let Some(expected) =
            self.interpreted_outputs(&mut regs_scratch, inputs, _output_count)?
        {
            validate_interpreted_outputs(out, &expected)?;
        }
        Ok(())
    }

    #[cfg(test)]
    fn interpreted_outputs(
        &self,
        regs_scratch: &mut Vec<f64>,
        inputs: RowInputs<'_>,
        output_count: usize,
    ) -> Result<Option<Vec<f64>>, CompileError> {
        let validate = self.rows.iter().all(|row| row.interpreter_supported);
        if !validate {
            return Ok(None);
        }
        let mut expected = vec![0.0; output_count];
        let mut base = 0;
        for row in &self.rows {
            let count = row.plan.output_count();
            execute_row(
                &row.plan,
                regs_scratch,
                inputs,
                &mut expected[base..base + count],
            )?;
            base += count;
        }
        Ok(Some(expected))
    }

    #[cfg(test)]
    pub(crate) fn jit_call_count(&self) -> usize {
        self.jit_call_count.get()
    }
}

fn reserve_native_outputs(values: &mut Vec<f64>, len: usize) -> Result<(), CompileError> {
    if len > values.len() {
        values.try_reserve(len - values.len()).map_err(|_| {
            CompileError::Backend("native output workspace allocation failed".into())
        })?;
    }
    Ok(())
}

fn resize_native_outputs(values: &mut Vec<f64>, len: usize) -> Result<(), CompileError> {
    reserve_native_outputs(values, len)?;
    values.resize(len, 0.0);
    Ok(())
}

#[cfg(test)]
fn validate_interpreted_outputs(actual: &[f64], expected: &[f64]) -> Result<(), CompileError> {
    for (&actual, &expected) in actual.iter().zip(expected) {
        validate_jit_matches_interpreter("residual", actual, expected)?;
    }
    Ok(())
}

pub(crate) struct CompiledJacobianRows {
    _pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    rows: Vec<CompiledJacobianRow>,
    /// The rows' total output count, fixed when they are compiled.
    output_count: usize,
    /// Whether the rows may read external tables (see
    /// `CraneliftEmitter::reads_external_tables`); rows that cannot are called
    /// without installing the caller's tables.
    reads_external_tables: bool,
    /// The rows for a whole-set call, consecutive programs batched into one
    /// function; per-program functions stay for `call_program_output`.
    whole: Vec<JacobianWholeEntry>,
    input_requirements: InputRequirements,
    regs_scratch: RefCell<Vec<f64>>,
    output_scratch: RefCell<Vec<f64>>,
    transaction_scratch: RefCell<Vec<f64>>,
    jit_call_count: Cell<usize>,
    _module: OwnedJitModule,
}

impl CompiledResidualRows {
    /// The first-chunk size of each entry: per-program or batch entries, then
    /// the whole-call batches.
    #[cfg(test)]
    pub(crate) fn first_chunk_cells(&self) -> Vec<usize> {
        self.jits
            .iter()
            .chain(&self.whole_jits)
            .map(|jit| jit.scratch.first_chunk_cells())
            .collect()
    }
}

impl CompiledJacobianRows {
    /// The first-chunk size of each entry: the per-program rows, then the
    /// whole-call batches.
    #[cfg(test)]
    pub(crate) fn first_chunk_cells(&self) -> Vec<usize> {
        let batches = self.whole.iter().filter_map(|entry| match entry {
            JacobianWholeEntry::Batch { scratch, .. } => Some(scratch.first_chunk_cells()),
            JacobianWholeEntry::Row(_) => None,
        });
        self.rows
            .iter()
            .map(|row| row.scratch.first_chunk_cells())
            .chain(batches)
            .collect()
    }

    /// Run `call` with `tables` installed when these rows can read them.
    fn with_tables<R>(&self, tables: &[ExternalTableData], call: impl FnOnce() -> R) -> R {
        if self.reads_external_tables {
            with_active_external_tables(tables, call)
        } else {
            call()
        }
    }

    #[cfg(test)]
    pub(crate) fn program_call_count(&self) -> usize {
        self.jit_call_count.get()
    }

    pub(crate) fn call_program_output(
        &self,
        (program, offset): (usize, usize),
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        external_tables: &[ExternalTableData],
    ) -> Result<f64, CompileError> {
        let row = self.rows.get(program).ok_or_else(|| {
            CompileError::Input(format!(
                "Jacobian program {program} is outside compiled rows"
            ))
        })?;
        let count = row.plan.output_count();
        if offset >= count {
            return Err(CompileError::Input(format!(
                "Jacobian program {program} output {offset} is outside {count} outputs"
            )));
        }
        validate_input_requirements(self.input_requirements, y, p, Some(v))?;
        self.with_tables(external_tables, || {
            let mut output = self.output_scratch.borrow_mut();
            output.resize(count, 0.0);
            self.call_jacobian_row(
                row,
                &mut self.regs_scratch.borrow_mut(),
                &JacobianCallContext {
                    y,
                    p,
                    t,
                    v,
                    #[cfg(test)]
                    external_tables,
                },
                &mut output,
            )?;
            Ok(output[offset])
        })
    }

    #[cfg(test)]
    pub(crate) fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        self.call_with_external_tables(y, p, t, v, &[], out)
    }

    pub(crate) fn call_with_external_tables(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        let output_count = self.output_count;
        validate_output_len(out, output_count)?;
        validate_input_requirements(self.input_requirements, y, p, Some(v))?;
        self.with_tables(external_tables, || {
            let mut regs_scratch = self.regs_scratch.borrow_mut();
            let ctx = JacobianCallContext {
                y,
                p,
                t,
                v,
                #[cfg(test)]
                external_tables,
            };
            let mut staged = self.transaction_scratch.borrow_mut();
            resize_native_outputs(&mut staged, output_count)?;
            self.call_whole(&mut regs_scratch, &ctx, &mut staged)?;
            out[..output_count].copy_from_slice(&staged);
            Ok(())
        })
    }

    fn call_whole(
        &self,
        regs_scratch: &mut Vec<f64>,
        ctx: &JacobianCallContext<'_>,
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        let mut base = 0;
        for entry in &self.whole {
            match entry {
                JacobianWholeEntry::Row(index) => {
                    let row = &self.rows[*index];
                    let k = row.plan.output_count();
                    self.call_jacobian_row(row, regs_scratch, ctx, &mut out[base..base + k])?;
                    base += k;
                }
                JacobianWholeEntry::Batch {
                    usage,
                    jit,
                    scratch,
                    rows: _rows,
                    output_start,
                    output_count,
                } => {
                    usage.record("jacobian_batch");
                    let output = &mut out[*output_start..*output_start + *output_count];
                    // SAFETY: compile_row_batch declared this function with the
                    // JacobianRowFn ABI, prevalidation bounds every y/p/seed
                    // read, and `output` holds exactly these programs' outputs.
                    let status = scratch.invoke(|arena| unsafe {
                        jit(
                            ctx.y.as_ptr(),
                            ctx.p.as_ptr(),
                            ctx.t,
                            ctx.v.as_ptr(),
                            output.as_mut_ptr(),
                            arena,
                        )
                    });
                    self.record_jit_call();
                    status::check(status)?;
                    #[cfg(test)]
                    self.check_batch(regs_scratch, ctx, _rows.clone(), output)?;
                    base = output_start + output_count;
                }
            }
        }
        Ok(())
    }

    /// Test builds replay a batch's programs one by one and require the same
    /// bits.
    #[cfg(test)]
    fn check_batch(
        &self,
        regs_scratch: &mut Vec<f64>,
        ctx: &JacobianCallContext<'_>,
        rows: std::ops::Range<usize>,
        output: &[f64],
    ) -> Result<(), CompileError> {
        let mut expected = vec![0.0; output.len()];
        let mut base = 0;
        for row in &self.rows[rows] {
            let k = row.plan.output_count();
            self.call_jacobian_row(row, regs_scratch, ctx, &mut expected[base..base + k])?;
            base += k;
        }
        for (actual, expected) in output.iter().zip(&expected) {
            assert_eq!(
                actual.to_bits(),
                expected.to_bits(),
                "a Jacobian batch must equal its programs"
            );
        }
        Ok(())
    }

    fn call_jacobian_row(
        &self,
        row: &CompiledJacobianRow,
        _regs_scratch: &mut Vec<f64>,
        ctx: &JacobianCallContext<'_>,
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        row.usage.record("jacobian_row");
        let status = unsafe { call_jacobian_jit(row, ctx.y, ctx.p, ctx.t, ctx.v, out) };
        self.record_jit_call();
        status::check(status)?;
        #[cfg(test)]
        if row.interpreter_supported {
            let mut expected = vec![0.0; out.len()];
            let inputs = RowInputs {
                y: ctx.y,
                p: ctx.p,
                t: ctx.t,
                seed: Some(ctx.v),
                external_tables: ctx.external_tables,
            };
            execute_row(&row.plan, _regs_scratch, inputs, &mut expected)?;
            for (actual, expected) in out.iter().zip(&expected) {
                validate_jit_matches_interpreter("jacobian", *actual, *expected)?;
            }
        }
        Ok(())
    }

    pub(crate) fn rows(&self) -> usize {
        self.rows.len()
    }

    pub(crate) fn input_requirements(&self) -> InputRequirements {
        self.input_requirements
    }

    fn record_jit_call(&self) {
        self.jit_call_count
            .set(self.jit_call_count.get().saturating_add(1));
    }

    #[cfg(test)]
    fn jit_call_count(&self) -> usize {
        self.jit_call_count.get()
    }
}

#[derive(Clone, Copy)]
pub(crate) enum RowKind {
    Residual,
    JacobianV,
}

#[derive(Clone)]
enum ResidualFuncIds {
    Whole(FuncId),
    Chunked(Vec<FuncId>),
}

const MAX_STATIC_MATRIX_WORK: usize = 64;
const RESIDUAL_CHUNK_THRESHOLD: usize = 16_000;
const RESIDUAL_CHUNK_OPS: usize = 4_000;
const RESIDUAL_BATCH_OPS: usize = 12_000;
static NEXT_FOLD_KERNEL_ID: AtomicUsize = AtomicUsize::new(0);
static NEXT_OUTLINED_CONDITIONAL_ID: AtomicUsize = AtomicUsize::new(0);
static NEXT_RESIDUAL_KERNEL_ID: AtomicUsize = AtomicUsize::new(0);
static NEXT_ASSIGNMENT_KERNEL_ID: AtomicUsize = AtomicUsize::new(0);

#[cfg(test)]
thread_local! {
    static LOWERED_PROGRAM_BODIES: Cell<usize> = const { Cell::new(0) };
}

/// Program bodies lowered into row functions and row batches on this thread.
#[cfg(test)]
pub(crate) fn lowered_program_bodies_on_this_thread() -> usize {
    LOWERED_PROGRAM_BODIES.with(Cell::get)
}

fn count_lowered_program_body() {
    #[cfg(test)]
    LOWERED_PROGRAM_BODIES.with(|count| count.set(count.get() + 1));
}

const INLINE_FIXED_FOLD_POINT_LIMIT: usize = 8;

impl RowKind {
    fn has_seed(self) -> bool {
        matches!(self, Self::JacobianV)
    }
}

/// The row kind of an assignment schedule: a seeded schedule's rows are
/// forward-mode programs that read their seed.
fn schedule_row_kind(seed: Option<usize>) -> RowKind {
    if seed.is_some() {
        RowKind::JacobianV
    } else {
        RowKind::Residual
    }
}

fn fold_signature(
    module: &JITModule,
    pointer_type: cranelift_codegen::ir::Type,
    kind: RowKind,
) -> cranelift_codegen::ir::Signature {
    let mut signature = module.make_signature();
    signature.returns.push(AbiParam::new(types::I8));
    signature.params.push(AbiParam::new(pointer_type));
    signature.params.push(AbiParam::new(pointer_type));
    signature.params.push(AbiParam::new(types::F64));
    if kind.has_seed() {
        signature.params.push(AbiParam::new(pointer_type));
    }
    signature.params.push(AbiParam::new(pointer_type));
    signature.params.push(AbiParam::new(pointer_type));
    signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
    signature
}

pub(crate) fn compile_residual_rows(
    rows: &[Vec<LinearOp>],
) -> Result<CompiledResidualRows, CompileError> {
    compile_residual_rows_attached(rows, None, false)
}

pub(crate) fn compile_residual_rows_with_pure_calls(
    rows: &[Vec<LinearOp>],
    pure_calls: Rc<typed_program::CompiledPureCallTable>,
) -> Result<CompiledResidualRows, CompileError> {
    compile_residual_rows_attached(rows, Some(pure_calls), false)
}

pub(crate) fn compile_selectable_residual_rows(
    rows: &[Vec<LinearOp>],
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<CompiledResidualRows, CompileError> {
    compile_residual_rows_attached(rows, pure_calls, true)
}

fn compile_residual_rows_attached(
    rows: &[Vec<LinearOp>],
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    selectable: bool,
) -> Result<CompiledResidualRows, CompileError> {
    let mut emitter = CraneliftEmitter::new(pure_calls.clone())?;
    let plans = plan_rows(rows)?;
    for row in rows {
        validate_row_supported_by_jit(row, RowKind::Residual)?;
    }
    let selectable = selectable && !selected_residual::has_shared_conditional_owner(rows);
    let pending = compile_residual_functions(&mut emitter, rows, &plans, selectable)?;
    let whole_pending = if selectable && rows.len() > 1 {
        call_batch::compile_residual_call_batches(&mut emitter, rows, &pending)?
    } else {
        Vec::new()
    };
    finalize_jit_module(&mut emitter.module)?;
    let input_requirements = input_requirements_for_plans(&plans);
    let compiled_rows = build_compiled_residual_rows(rows, plans)?;
    let jits = finalize_residual_jits(&emitter.module, pending)?;
    let whole_jits = finalize_residual_jits(&emitter.module, whole_pending)?;
    Ok(CompiledResidualRows {
        _pure_calls: pure_calls,
        output_count: compiled_rows
            .iter()
            .map(|row| row.plan.output_count())
            .sum(),
        reads_external_tables: emitter.reads_external_tables(),
        rows: compiled_rows,
        jits,
        whole_jits,
        selectable,
        input_requirements,
        regs_scratch: RefCell::new(Vec::new()),
        output_scratch: RefCell::new(Vec::new()),
        transaction_scratch: RefCell::new(Vec::new()),
        jit_call_count: Cell::new(0),
        _module: emitter.module,
    })
}

/// A compiled residual entry: its functions, register count, output range
/// and first frame-stack chunk.
type PendingResidual = (ResidualFuncIds, usize, usize, usize, u64);

/// The issued call-table reservation every entry compiled against
/// `pure_calls` adds to its own frame bound.
fn calls_reservation(pure_calls: Option<&typed_program::CompiledPureCallTable>) -> u64 {
    pure_calls.map_or(0, |calls| {
        calls.expansion_source().largest_frame_reservation()
    })
}

/// The Solve IR frame form a row kind compiles its programs in.
const fn frame_form(kind: RowKind) -> rumoca_ir_solve::SolveFrameForm {
    match kind {
        RowKind::JacobianV => rumoca_ir_solve::SolveFrameForm::Tangent,
        _ => rumoca_ir_solve::SolveFrameForm::Value,
    }
}

/// The first frame-stack chunk of an entry whose one native function runs
/// `rows` as `kind`: their issued frame bounds (`frame_cells_bound`) plus
/// the call-table reservation.
fn entry_frame_cells<R: AsRef<[LinearOp]>>(rows: &[R], kind: RowKind, reservation: u64) -> u64 {
    rows.iter()
        .map(|row| rumoca_ir_solve::frame_cells_bound(row.as_ref(), frame_form(kind)))
        .fold(reservation, u64::saturating_add)
}

fn compile_residual_functions(
    emitter: &mut CraneliftEmitter,
    rows: &[Vec<LinearOp>],
    plans: &[RowPlan],
    selectable: bool,
) -> Result<Vec<PendingResidual>, CompileError> {
    let mut pending = Vec::new();
    let mut row_start = 0usize;
    let mut output_start = 0usize;
    let reservation = calls_reservation(emitter.pure_calls.as_deref());
    if selected_residual::has_shared_conditional_owner(rows) {
        let output_count = plans.iter().map(RowPlan::output_count).sum();
        let func_id = emitter.compile_row_batch(rows, RowKind::Residual)?;
        pending.push((
            ResidualFuncIds::Whole(func_id),
            0,
            output_start,
            output_count,
            entry_frame_cells(rows, RowKind::Residual, reservation),
        ));
        output_start = output_start.saturating_add(output_count);
        row_start = rows.len();
    }
    while row_start < rows.len() {
        if selectable || residual_program_cost(&rows[row_start]) > RESIDUAL_CHUNK_THRESHOLD {
            let output_count = plans[row_start].output_count();
            pending.push((
                emitter.compile_residual_program(&rows[row_start], row_start)?,
                plans[row_start].register_count(),
                output_start,
                output_count,
                entry_frame_cells(&rows[row_start..=row_start], RowKind::Residual, reservation),
            ));
            output_start += output_count;
            row_start += 1;
            continue;
        }
        let mut row_end = row_start;
        let mut operation_count = 0usize;
        while row_end < rows.len()
            && residual_program_cost(&rows[row_end]) <= RESIDUAL_CHUNK_THRESHOLD
        {
            let next = operation_count.saturating_add(residual_program_cost(&rows[row_end]));
            if row_end > row_start && next > RESIDUAL_BATCH_OPS {
                break;
            }
            operation_count = next;
            row_end += 1;
        }
        let output_count = plans[row_start..row_end]
            .iter()
            .map(RowPlan::output_count)
            .sum();
        let func_id = emitter.compile_row_batch(&rows[row_start..row_end], RowKind::Residual)?;
        pending.push((
            ResidualFuncIds::Whole(func_id),
            0,
            output_start,
            output_count,
            entry_frame_cells(&rows[row_start..row_end], RowKind::Residual, reservation),
        ));
        output_start += output_count;
        row_start = row_end;
    }
    Ok(pending)
}

fn build_compiled_residual_rows(
    rows: &[Vec<LinearOp>],
    plans: Vec<RowPlan>,
) -> Result<Vec<CompiledResidualRow>, CompileError> {
    let mut compiled_rows = checked_vec_with_capacity(rows.len(), "compiled residual rows")?;
    for (plan, _source) in plans.into_iter().zip(rows) {
        compiled_rows.push(CompiledResidualRow {
            plan,
            #[cfg(test)]
            interpreter_supported: !row_uses_pure_calls(_source),
        });
    }
    Ok(compiled_rows)
}

fn finalize_residual_jits(
    module: &JITModule,
    pending: Vec<PendingResidual>,
) -> Result<Vec<CompiledResidualJit>, CompileError> {
    let mut jits = checked_vec_with_capacity(pending.len(), "compiled residual batches")?;
    for (func_ids, register_count, output_start, output_count, frame_cells) in pending {
        let jit = match func_ids {
            ResidualFuncIds::Whole(func_id) => {
                ResidualJit::Whole(finalized_residual_fn(module, func_id)?)
            }
            ResidualFuncIds::Chunked(func_ids) => ResidualJit::Chunked(
                func_ids
                    .into_iter()
                    .map(|func_id| finalized_residual_chunk_fn(module, func_id))
                    .collect::<Result<Vec<_>, _>>()?
                    .into_boxed_slice(),
            ),
        };
        jits.push(CompiledResidualJit {
            usage: Default::default(),
            jit,
            scratch: scratch::ScratchOwner::with_first_chunk(frame_cells),
            register_count,
            output_start,
            output_count,
        });
    }
    Ok(jits)
}

fn residual_program_cost(program: &[LinearOp]) -> usize {
    program.iter().fold(0usize, |cost, operation| {
        cost.saturating_add(match operation {
            LinearOp::FunctionFold { program, .. }
            | LinearOp::GuardedFunctionFold { program, .. }
            | LinearOp::StoreOutputFunctionFold { program, .. } => {
                program.regions().fold(1usize, |cost, region| {
                    cost.saturating_add(residual_program_cost(region))
                })
            }
            LinearOp::FunctionConditional { program, .. } => {
                let arm_cost = program.arms.iter().fold(0usize, |cost, arm| {
                    cost.saturating_add(residual_program_cost(&arm.condition))
                        .saturating_add(residual_program_cost(&arm.result))
                });
                1usize
                    .saturating_add(arm_cost)
                    .saturating_add(residual_program_cost(&program.fallback))
            }
            _ => 1,
        })
    })
}

/// A nested inline conditional can read a parent capture frame or result cache.
fn conditional_regions_are_closed(program: &rumoca_ir_solve::FunctionConditionalProgram) -> bool {
    fn closed(ops: &[LinearOp]) -> bool {
        ops.iter().all(|op| match op {
            LinearOp::FunctionConditional { .. } => false,
            LinearOp::FunctionFold { program, .. }
            | LinearOp::GuardedFunctionFold { program, .. }
            | LinearOp::StoreOutputFunctionFold { program, .. } => program.regions().all(closed),
            _ => true,
        })
    }

    program
        .arms
        .iter()
        .all(|arm| closed(&arm.condition) && closed(&arm.result))
        && closed(&program.fallback)
}

pub(crate) fn compile_assignment_schedule(
    rows: &[Vec<LinearOp>],
    target_y_indices: &[usize],
) -> Result<CompiledAssignmentSchedule, CompileError> {
    compile_assignment_schedule_attached(rows, target_y_indices, None, None)
}

/// Compile ordered assignment rows over one slot vector. A seeded schedule
/// (`seed = Some(start)`) holds forward-mode rows whose AD seed is the slot
/// range beginning at `start`: each seed load reads that slot in place, so a
/// commit to a seed slot is the seed every later row reads.
pub(crate) fn compile_assignment_schedule_with_pure_calls(
    rows: &[Vec<LinearOp>],
    target_y_indices: &[usize],
    seed: Option<usize>,
    pure_calls: Rc<typed_program::CompiledPureCallTable>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    compile_assignment_schedule_attached(rows, target_y_indices, seed, Some(pure_calls))
}

fn compile_assignment_schedule_attached(
    rows: &[Vec<LinearOp>],
    target_y_indices: &[usize],
    seed: Option<usize>,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    let row_refs = rows.iter().map(Vec::as_slice).collect::<Vec<_>>();
    compile_assignment_schedule_slices(&row_refs, target_y_indices, seed, pure_calls)
}

pub(crate) fn compile_exact_assignment_schedule(
    source: &rumoca_ir_solve::ComputeBlock,
    owners: &rumoca_ir_solve::ContinuousRefreshOwners,
    schedule: &rumoca_ir_solve::ExactRefreshAssignmentSchedule,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    // The schedule runs as its shared-value segments (SPEC_0043 §6a), each
    // one row committing its targets before the next.
    let shared = schedule.shared_segments(source, owners).map_err(|error| {
        CompileError::Input(format!("exact assignment segments failed: {error}"))
    })?;
    let segments = shared.segments().segments();
    let rows = segments
        .iter()
        .map(|segment| segment.ops())
        .collect::<Vec<_>>();
    let targets = segments
        .iter()
        .flat_map(|segment| segment.targets().iter().copied())
        .collect::<Vec<_>>();
    compile_assignment_schedule_slices(&rows, &targets, None, pure_calls)
}

fn compile_assignment_schedule_slices(
    rows: &[&[LinearOp]],
    target_y_indices: &[usize],
    seed: Option<usize>,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    let kind = schedule_row_kind(seed);
    let output_count = rows.iter().try_fold(0usize, |count, row| {
        count.checked_add(ScalarProgramBlock::program_output_count(row))
    });
    if output_count != Some(target_y_indices.len()) {
        return Err(CompileError::Input(format!(
            "assignment schedule has {} outputs but {} targets",
            output_count.map_or(usize::MAX, |count| count),
            target_y_indices.len()
        )));
    }
    let plans = plan_rows(rows)?;
    for (row, plan) in rows.iter().zip(&plans) {
        validate_row_supported_by_jit(row, kind)?;
        if plan.output_count() == 0 {
            return Err(CompileError::Input(
                "assignment schedule programs must have at least one output".to_string(),
            ));
        }
    }
    let mut input_requirements = input_requirements_for_plans(&plans);
    if let Some(start) = seed {
        // The seed is part of the slot vector, never a separate input.
        input_requirements.y_len = input_requirements
            .y_len
            .max(start.saturating_add(input_requirements.seed_len));
        input_requirements.seed_len = 0;
    }
    let required_y_len = target_y_indices
        .iter()
        .copied()
        .max()
        .map_or(0, |index| index.saturating_add(1));
    let mut emitter = CraneliftEmitter::new(pure_calls.clone())?;
    let functions = emitter.compile_assignment_schedule(rows, target_y_indices, seed)?;
    finalize_jit_module(&mut emitter.module)?;
    let slices = functions
        .into_iter()
        .map(|function| finalized_assignment_schedule_fn(&emitter.module, function))
        .collect::<Result<_, _>>()?;
    let frame_cells = entry_frame_cells(
        rows,
        RowKind::Residual,
        calls_reservation(pure_calls.as_deref()),
    );
    Ok(CompiledAssignmentSchedule {
        _pure_calls: pure_calls,
        slices,
        scratch: scratch::ScratchOwner::with_first_chunk(frame_cells),
        input_requirements,
        required_y_len,
        rows: rows.len(),
        _module: emitter.module,
    })
}

pub(crate) fn compile_jacobian_rows(
    rows: &[Vec<LinearOp>],
) -> Result<CompiledJacobianRows, CompileError> {
    compile_jacobian_rows_attached(rows, None, None)
}

pub(crate) fn compile_jacobian_rows_with_pure_calls(
    rows: &[Vec<LinearOp>],
    pure_calls: Rc<typed_program::CompiledPureCallTable>,
) -> Result<CompiledJacobianRows, CompileError> {
    compile_jacobian_rows_attached(rows, Some(pure_calls), None)
}

fn compile_jacobian_rows_attached(
    rows: &[Vec<LinearOp>],
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    projection: Option<usize>,
) -> Result<CompiledJacobianRows, CompileError> {
    let mut emitter = CraneliftEmitter::new(pure_calls.clone())?;
    let plans = plan_rows(rows)?;
    let mut func_ids = checked_vec_with_capacity(rows.len(), "Jacobian row function ids")?;
    for (index, row) in rows.iter().enumerate() {
        validate_row_supported_by_jit(row, RowKind::JacobianV)?;
        let name = match projection {
            Some(block) => format!("rumoca_projection_{block}_jacobian_row_{index}"),
            None => format!("rumoca_jacobian_row_{index}"),
        };
        let func_id = emitter.compile_row(row, RowKind::JacobianV, &name)?;
        func_ids.push(func_id);
    }
    let whole_ids = compile_jacobian_whole(&mut emitter, rows, &func_ids)?;
    finalize_jit_module(&mut emitter.module)?;
    let input_requirements = input_requirements_for_plans(&plans);
    let reservation = calls_reservation(emitter.pure_calls.as_deref());
    let mut compiled_rows = checked_vec_with_capacity(rows.len(), "compiled Jacobian rows")?;
    for ((plan, func_id), source) in plans.into_iter().zip(func_ids).zip(rows) {
        let jit = finalized_jacobian_fn(&emitter.module, func_id)?;
        compiled_rows.push(CompiledJacobianRow {
            usage: Default::default(),
            plan,
            jit,
            scratch: scratch::ScratchOwner::with_first_chunk(entry_frame_cells(
                std::slice::from_ref(source),
                RowKind::JacobianV,
                reservation,
            )),
            #[cfg(test)]
            interpreter_supported: !row_uses_pure_calls(source),
        });
    }
    let sources = rows;
    let mut whole = Vec::with_capacity(whole_ids.len());
    let mut output_start = 0usize;
    for (rows, func_id) in whole_ids {
        let output_count = compiled_rows[rows.clone()]
            .iter()
            .map(|row| row.plan.output_count())
            .sum::<usize>();
        whole.push(match func_id {
            Some(func_id) => JacobianWholeEntry::Batch {
                usage: Default::default(),
                jit: finalized_jacobian_fn(&emitter.module, func_id)?,
                scratch: scratch::ScratchOwner::with_first_chunk(entry_frame_cells(
                    &sources[rows.clone()],
                    RowKind::JacobianV,
                    reservation,
                )),
                rows,
                output_start,
                output_count,
            },
            None => JacobianWholeEntry::Row(rows.start),
        });
        output_start += output_count;
    }
    Ok(CompiledJacobianRows {
        whole,
        _pure_calls: pure_calls,
        output_count: compiled_rows
            .iter()
            .map(|row| row.plan.output_count())
            .sum(),
        reads_external_tables: emitter.reads_external_tables(),
        rows: compiled_rows,
        input_requirements,
        regs_scratch: RefCell::new(Vec::new()),
        output_scratch: RefCell::new(Vec::new()),
        transaction_scratch: RefCell::new(Vec::new()),
        jit_call_count: Cell::new(0),
        _module: emitter.module,
    })
}

/// Consecutive programs of a whole-set Jacobian call, and their batch function
/// when there is more than one.
type JacobianWholeGroup = (std::ops::Range<usize>, Option<FuncId>);

/// Group consecutive Jacobian programs for whole-set calls, as residual
/// batches are grouped: at most `RESIDUAL_BATCH_OPS` of work each, and a
/// program over `RESIDUAL_CHUNK_THRESHOLD` on its own. A group of one keeps
/// its per-program function (`None`); larger groups are compiled as one.
fn compile_jacobian_whole(
    emitter: &mut CraneliftEmitter,
    rows: &[Vec<LinearOp>],
    row_functions: &[FuncId],
) -> Result<Vec<JacobianWholeGroup>, CompileError> {
    let mut groups = Vec::new();
    let mut start = 0usize;
    while start < rows.len() {
        let mut end = start;
        let mut operation_count = 0usize;
        while end < rows.len() && residual_program_cost(&rows[end]) <= RESIDUAL_CHUNK_THRESHOLD {
            let next = operation_count.saturating_add(residual_program_cost(&rows[end]));
            if end > start && next > RESIDUAL_BATCH_OPS {
                break;
            }
            operation_count = next;
            end += 1;
        }
        let end = end.max(start + 1);
        let func_id = if end - start > 1 {
            Some(emitter.compile_call_batch(
                &rows[start..end],
                &row_functions[start..end],
                RowKind::JacobianV,
            )?)
        } else {
            None
        };
        groups.push((start..end, func_id));
        start = end;
    }
    Ok(groups)
}

fn plan_rows<R: AsRef<[LinearOp]>>(rows: &[R]) -> Result<Vec<RowPlan>, CompileError> {
    let mut plans = checked_vec_with_capacity(rows.len(), "row plans")?;
    for row in rows {
        plans.push(plan_row(row.as_ref())?);
    }
    Ok(plans)
}

fn checked_vec_with_capacity<T>(
    capacity: usize,
    kind: &'static str,
) -> Result<Vec<T>, CompileError> {
    let mut values = Vec::new();
    values.try_reserve(capacity).map_err(|_| {
        CompileError::Backend(format!("{kind} allocation overflow for {capacity} entries"))
    })?;
    Ok(values)
}

fn finalized_residual_fn(
    module: &JITModule,
    func_id: FuncId,
) -> Result<ResidualRowFn, CompileError> {
    let ptr = module.get_finalized_function(func_id);
    if ptr.is_null() {
        return Err(CompileError::Backend(
            "Cranelift returned a null residual function pointer".to_string(),
        ));
    }
    // SAFETY: compile_row declared this function with the ResidualRowFn ABI:
    // (y pointer, p pointer, time) -> f64. The JITModule owns the code memory
    // for at least as long as the CompiledResidualRows containing this pointer.
    Ok(unsafe { std::mem::transmute::<*const u8, ResidualRowFn>(ptr) })
}

fn finalized_jacobian_fn(
    module: &JITModule,
    func_id: FuncId,
) -> Result<JacobianRowFn, CompileError> {
    let ptr = module.get_finalized_function(func_id);
    if ptr.is_null() {
        return Err(CompileError::Backend(
            "Cranelift returned a null Jacobian function pointer".to_string(),
        ));
    }
    // SAFETY: compile_row declared this function with the JacobianRowFn ABI:
    // (y pointer, p pointer, time, seed pointer) -> f64. The JITModule owns the
    // code memory for at least as long as the CompiledJacobianRows containing
    // this pointer.
    Ok(unsafe { std::mem::transmute::<*const u8, JacobianRowFn>(ptr) })
}

fn finalized_residual_chunk_fn(
    module: &JITModule,
    func_id: FuncId,
) -> Result<ResidualChunkFn, CompileError> {
    let ptr = module.get_finalized_function(func_id);
    if ptr.is_null() {
        return Err(CompileError::Backend(
            "Cranelift returned a null residual chunk function pointer".to_string(),
        ));
    }
    // SAFETY: compile_residual_chunk declared this function with the
    // ResidualChunkFn ABI and the owning JIT module outlives the pointer.
    Ok(unsafe { std::mem::transmute::<*const u8, ResidualChunkFn>(ptr) })
}

fn finalized_assignment_schedule_fn(
    module: &JITModule,
    func_id: FuncId,
) -> Result<AssignmentScheduleFn, CompileError> {
    let ptr = module.get_finalized_function(func_id);
    if ptr.is_null() {
        return Err(CompileError::Backend(
            "Cranelift returned a null assignment schedule function pointer".to_string(),
        ));
    }
    // SAFETY: compile_assignment_schedule declares the AssignmentScheduleFn ABI.
    Ok(unsafe { std::mem::transmute::<*const u8, AssignmentScheduleFn>(ptr) })
}

unsafe fn call_residual_jit(
    compiled: &CompiledResidualJit,
    regs: &mut Vec<f64>,
    y: &[f64],
    p: &[f64],
    t: f64,
    out: &mut [f64],
) -> u8 {
    match &compiled.jit {
        ResidualJit::Whole(jit) => {
            // SAFETY: prevalidation proves all input/output accesses.
            compiled
                .scratch
                .invoke(|arena| unsafe { jit(y.as_ptr(), p.as_ptr(), t, out.as_mut_ptr(), arena) })
        }
        ResidualJit::Chunked(chunks) => {
            // Chunk functions exchange compiler registers through this tape.
            // Each register is written before its first read by validated SSA.
            regs.resize(compiled.register_count, 0.0);
            for jit in chunks {
                // SAFETY: compilation validates row register flow and embeds
                // output offsets against the already validated output slice.
                let status = compiled.scratch.invoke(|arena| unsafe {
                    jit(
                        y.as_ptr(),
                        p.as_ptr(),
                        t,
                        out.as_mut_ptr(),
                        regs.as_mut_ptr(),
                        arena,
                    )
                });
                if status != 0 {
                    return status;
                }
            }
            0
        }
    }
}

unsafe fn call_jacobian_jit(
    row: &CompiledJacobianRow,
    y: &[f64],
    p: &[f64],
    t: f64,
    v: &[f64],
    out: &mut [f64],
) -> u8 {
    // SAFETY: the caller guarantees the function pointer came from
    // finalized_jacobian_fn, prevalidation ensures any loaded y/p/seed indices
    // are in bounds, and `out` has room for this program's outputs.
    row.scratch.invoke(|arena| unsafe {
        (row.jit)(
            y.as_ptr(),
            p.as_ptr(),
            t,
            v.as_ptr(),
            out.as_mut_ptr(),
            arena,
        )
    })
}

#[cfg(test)]
fn validate_jit_matches_interpreter(
    row_kind: &'static str,
    actual: f64,
    expected: f64,
) -> Result<(), CompileError> {
    if actual.to_bits() == expected.to_bits() || (actual.is_nan() && expected.is_nan()) {
        return Ok(());
    }
    let scale = actual.abs().max(expected.abs()).max(1.0);
    if (actual - expected).abs() <= f64::EPSILON * 64.0 * scale {
        return Ok(());
    }
    Err(CompileError::Backend(format!(
        "Cranelift {row_kind} row result {actual} diverged from interpreter result {expected}"
    )))
}

fn validate_row_supported_by_jit(row: &[LinearOp], kind: RowKind) -> Result<(), CompileError> {
    for op in row {
        if matches!(
            op,
            LinearOp::RandomInitialState { .. }
                | LinearOp::RandomResult { .. }
                | LinearOp::RandomState { .. }
                | LinearOp::ImpureRandomInit { .. }
                | LinearOp::ImpureRandom { .. }
                | LinearOp::ImpureRandomInteger { .. }
        ) {
            return Err(CompileError::Backend(
                "cranelift row compiler does not support discrete random solve-IR ops".to_string(),
            ));
        }
        if rumoca_ir_solve::tensor_lanes(op).is_some_and(|lanes| lanes > 2) {
            return Err(CompileError::Backend(format!(
                "cranelift row compiler supports tensor lanes up to 2; {} carries more",
                op.kind_name()
            )));
        }
        if matches!(op, LinearOp::LoadSeed { .. }) && !kind.has_seed() {
            return Err(CompileError::Backend(
                "LoadSeed in residual row without seed input".to_string(),
            ));
        }
    }
    Ok(())
}

/// The pure-call owner `operation` calls, if any. Nested fold and
/// conditional regions are queued on `pending` instead.
fn called_pure_call_owner<'a>(
    operation: &'a LinearOp,
    pending: &mut Vec<&'a [LinearOp]>,
) -> Option<rumoca_ir_solve::SolvePureCallOwnerId> {
    match operation {
        LinearOp::PureCall { site, .. } => Some(site.owner()),
        LinearOp::PureCallDirectional { site, .. } => Some(site.owner()),
        LinearOp::PureCallObservation { site, .. } => Some(site.value_site().owner()),
        LinearOp::FunctionFold { program, .. }
        | LinearOp::GuardedFunctionFold { program, .. }
        | LinearOp::StoreOutputFunctionFold { program, .. } => {
            pending.extend(program.regions());
            None
        }
        LinearOp::FunctionConditional { program, .. } => {
            for arm in &program.arms {
                pending.push(&arm.condition);
                pending.push(&arm.result);
            }
            pending.push(&program.fallback);
            None
        }
        _ => None,
    }
}

#[cfg(test)]
fn row_uses_pure_calls(row: &[LinearOp]) -> bool {
    row.iter().any(|operation| {
        matches!(
            operation,
            LinearOp::PureCall { .. }
                | LinearOp::PureCallDirectional { .. }
                | LinearOp::PureCallObservation { .. }
        )
    })
}

#[derive(Default)]
struct ConditionalFunctions {
    owned: HashMap<rumoca_ir_solve::FunctionConditionalOwnerId, FuncId>,
    // Exact borrowed operation addresses stay live while the emitter prepares
    // the corresponding functions. The seed flag distinguishes the two ABIs.
    outlined: HashMap<(usize, bool), FuncId>,
}

struct CraneliftEmitter {
    _expansion_table_scope: crate::expansion::CallTableScope,
    module: OwnedJitModule,
    math: MathImports,
    fold_functions: HashMap<usize, FuncId>,
    canonical_fold_functions: Vec<(Arc<rumoca_ir_solve::FunctionFoldProgram>, FuncId)>,
    conditional_functions: ConditionalFunctions,
    /// Symbol namespace of `conditional_functions`. Conditional owner ids are
    /// local to one scalar-program block, so a module that compiles programs
    /// of several blocks names each block's conditional helpers apart.
    conditional_scope: Option<usize>,
    /// Helpers declared so far: only the owners this module's bodies call.
    pure_call_functions:
        HashMap<rumoca_ir_solve::SolvePureCallOwnerId, typed_program::PureCallImport>,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
}

impl CraneliftEmitter {
    /// Whether a function of this module may read the caller's external
    /// tables: it declared a table host import, or it calls a pure function,
    /// whose separately compiled body may.
    fn reads_external_tables(&self) -> bool {
        !self.math.table.is_empty()
            || self
                .pure_calls
                .as_ref()
                .is_some_and(|pure_calls| pure_calls.has_symbols())
    }

    fn new(
        pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    ) -> Result<Self, CompileError> {
        let expansion_table_scope = crate::expansion::call_table_scope(
            pure_calls.as_ref().map(|table| table.expansion_source()),
        );
        let mut builder = host_jit_builder()?;
        register_math_symbols(&mut builder);
        if let Some(pure_calls) = &pure_calls {
            pure_calls.register_symbols(&mut builder);
        }
        let module = OwnedJitModule::new(JITModule::new(builder));
        Ok(Self {
            _expansion_table_scope: expansion_table_scope,
            module,
            math: MathImports::default(),
            fold_functions: HashMap::new(),
            canonical_fold_functions: Vec::new(),
            conditional_functions: ConditionalFunctions::default(),
            conditional_scope: None,
            pure_call_functions: HashMap::new(),
            pure_calls,
        })
    }

    /// Declares the pure-call helpers `operations` call, including those of
    /// nested fold and conditional regions. Every emitted body passes through
    /// `ensure_fold_programs` first.
    fn ensure_pure_call_imports(&mut self, operations: &[LinearOp]) -> Result<(), CompileError> {
        let Some(pure_calls) = self.pure_calls.clone() else {
            return Ok(());
        };
        let mut pending = vec![operations];
        let mut owners = Vec::new();
        while let Some(operations) = pending.pop() {
            for operation in operations {
                owners.extend(called_pure_call_owner(operation, &mut pending));
            }
        }
        for owner in owners {
            if self.pure_call_functions.contains_key(&owner) {
                continue;
            }
            if let Some(import) = pure_calls.declare_import(&mut self.module, owner)? {
                self.pure_call_functions.insert(owner, import);
            }
        }
        Ok(())
    }

    fn ensure_fold_programs(
        &mut self,
        operations: &[LinearOp],
        kind: RowKind,
    ) -> Result<(), CompileError> {
        self.ensure_pure_call_imports(operations)?;
        let mut programs = Vec::new();
        for operation in operations {
            match operation {
                LinearOp::FunctionFold { program, .. }
                | LinearOp::GuardedFunctionFold { program, .. }
                | LinearOp::StoreOutputFunctionFold { program, .. } => {
                    programs.push(program.clone());
                }
                LinearOp::FunctionConditional { program, .. } => {
                    self.ensure_conditional_fold_programs(program, kind)?;
                }
                _ => {}
            }
        }
        for program in programs {
            self.ensure_fold_program(program, kind)?;
        }
        Ok(())
    }

    fn ensure_conditional_fold_programs(
        &mut self,
        program: &rumoca_ir_solve::FunctionConditionalProgram,
        kind: RowKind,
    ) -> Result<(), CompileError> {
        for arm in &program.arms {
            self.ensure_fold_programs(&arm.condition, kind)?;
            self.ensure_fold_programs(&arm.result, kind)?;
        }
        self.ensure_fold_programs(&program.fallback, kind)
    }

    fn ensure_conditional_programs(
        &mut self,
        operations: &[LinearOp],
        kind: RowKind,
    ) -> Result<(), CompileError> {
        for operation in operations {
            match operation {
                LinearOp::FunctionFold { program, .. }
                | LinearOp::GuardedFunctionFold { program, .. }
                | LinearOp::StoreOutputFunctionFold { program, .. } => program
                    .regions()
                    .try_for_each(|region| self.ensure_conditional_programs(region, kind))?,
                LinearOp::FunctionConditional { program, .. } => {
                    self.ensure_nested_conditional_program(program, kind)?;
                }
                _ => {}
            }
        }
        Ok(())
    }

    fn ensure_nested_conditional_program(
        &mut self,
        program: &Arc<rumoca_ir_solve::FunctionConditionalProgram>,
        kind: RowKind,
    ) -> Result<(), CompileError> {
        if program.owner.is_some() {
            self.ensure_conditional_program(program.clone(), kind)?;
            return Ok(());
        }
        for arm in &program.arms {
            self.ensure_conditional_programs(&arm.condition, kind)?;
            self.ensure_conditional_programs(&arm.result, kind)?;
        }
        self.ensure_conditional_programs(&program.fallback, kind)
    }

    fn ensure_conditional_program(
        &mut self,
        program: Arc<rumoca_ir_solve::FunctionConditionalProgram>,
        kind: RowKind,
    ) -> Result<FuncId, CompileError> {
        let owner = program.owner.ok_or_else(|| {
            CompileError::Backend(
                "unowned function conditional cannot define a native helper".to_string(),
            )
        })?;
        if let Some(&function) = self.conditional_functions.owned.get(&owner) {
            return Ok(function);
        }
        let name = match self.conditional_scope {
            Some(scope) => format!("rumoca_scope_{scope}_conditional_owner_{}", owner.get()),
            None => format!("rumoca_conditional_owner_{}", owner.get()),
        };
        self.compile_conditional_helper(&program, kind, &name)
    }

    fn compile_conditional_helper(
        &mut self,
        program: &rumoca_ir_solve::FunctionConditionalProgram,
        kind: RowKind,
        name: &str,
    ) -> Result<FuncId, CompileError> {
        let pointer_type = self.module.target_config().pointer_type();
        let mut signature = self.module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type)); // y
        signature.params.push(AbiParam::new(pointer_type)); // p
        signature.params.push(AbiParam::new(types::F64)); // t
        if kind.has_seed() {
            signature.params.push(AbiParam::new(pointer_type)); // v
        }
        signature.params.push(AbiParam::new(pointer_type)); // captures
        signature.params.push(AbiParam::new(pointer_type)); // results
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch

        let function = self
            .module
            .declare_function(name, Linkage::Local, &signature)
            .map_err(to_backend_err)?;
        if let Some(owner) = program.owner {
            self.conditional_functions.owned.insert(owner, function);
        }

        for arm in &program.arms {
            self.ensure_fold_programs(&arm.condition, kind)?;
            self.ensure_fold_programs(&arm.result, kind)?;
            self.ensure_conditional_programs(&arm.condition, kind)?;
            self.ensure_conditional_programs(&arm.result, kind)?;
        }
        self.ensure_fold_programs(&program.fallback, kind)?;
        self.ensure_conditional_programs(&program.fallback, kind)?;

        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);
            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let y_ptr = params[0];
            let p_ptr = params[1];
            let t_value = params[2];
            let (v_ptr, captures_ptr, results_ptr) = if kind.has_seed() {
                (Some(params[3]), params[4], params[5])
            } else {
                (None, params[3], params[4])
            };
            let mut regs = HashMap::new();
            let mut lower = RowLowerCtx {
                fb: &mut fb,
                module: &mut self.module,
                math: &mut self.math,
                regs: &mut regs,
                y_ptr,
                p_ptr,
                t_value,
                v_ptr,
                backing_regs_ptr: None,
                flags: MemFlags::new(),
                loaded_y: None,
                loaded_p: None,
                fold_carried: None,
                fold_indices: None,
                fold_index_constants: None,
                fold_captures: None,
                fold_captures_ptr: None,
                conditional_captures: None,
                conditional_captures_ptr: Some(captures_ptr),
                fold_functions: &self.fold_functions,
                conditional_functions: &self.conditional_functions,
                pure_call_functions: &self.pure_call_functions,
                source_operation: std::ptr::null(),
                pure_call_results: HashMap::new(),
                nested_fold_results: HashMap::new(),
                conditional_results: HashMap::new(),
                fold_carried_versions: Vec::new(),
                known_constants: HashMap::new(),
            };
            let result = lower.lower_function_conditional_inline(0, program)?;
            lower.copy_stack_to_pointer(result, results_ptr, program.result_count)?;
            status::succeed(lower.fb);
            drop(lower);
            scratch::finalize(fb);
        }
        self.module.queue_function(function, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(function)
    }

    fn ensure_fold_program(
        &mut self,
        program: Arc<rumoca_ir_solve::FunctionFoldProgram>,
        kind: RowKind,
    ) -> Result<FuncId, CompileError> {
        let key = Arc::as_ptr(&program) as usize;
        if let Some(function) = self.existing_fold_function(key, &program) {
            return Ok(function);
        }
        let profile_id = NEXT_FOLD_KERNEL_ID.fetch_add(1, Ordering::Relaxed);
        let pointer_type = self.module.target_config().pointer_type();
        let signature = fold_signature(&self.module, pointer_type, kind);
        let function = self
            .module
            .declare_function(
                &format!("rumoca_fold_kernel_{profile_id}"),
                Linkage::Local,
                &signature,
            )
            .map_err(to_backend_err)?;
        self.fold_functions.insert(key, function);
        self.canonical_fold_functions
            .push((program.clone(), function));
        self.ensure_fold_programs(&program.update, kind)?;
        for region in program.regions() {
            self.ensure_conditional_programs(region, kind)?;
        }

        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);
            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let y_ptr = params[0];
            let p_ptr = params[1];
            let t_value = params[2];
            let (v_ptr, carried_ptr, captures_ptr) = if kind.has_seed() {
                (Some(params[3]), params[4], params[5])
            } else {
                (None, params[3], params[4])
            };
            let mut regs = HashMap::new();
            let flags = MemFlags::new();
            let captures = load_fold_captures(&mut fb, flags, captures_ptr, program.capture_count)?;
            let bytes = program
                .carried_count
                .checked_mul(std::mem::size_of::<f64>())
                .and_then(|bytes| u32::try_from(bytes).ok())
                .ok_or_else(|| {
                    CompileError::Backend("fold kernel carried size overflow".to_string())
                })?;
            let carried = scratch::create_slot(&mut fb, bytes)?;
            let backing_regs_ptr =
                create_fold_register_tape(&mut fb, pointer_type, &program.update)?;
            let mut lower = RowLowerCtx {
                fb: &mut fb,
                module: &mut self.module,
                math: &mut self.math,
                regs: &mut regs,
                y_ptr,
                p_ptr,
                t_value,
                v_ptr,
                backing_regs_ptr,
                flags,
                loaded_y: None,
                loaded_p: None,
                fold_carried: None,
                fold_indices: None,
                fold_index_constants: None,
                fold_captures: None,
                fold_captures_ptr: None,
                conditional_captures: None,
                conditional_captures_ptr: None,
                fold_functions: &self.fold_functions,
                conditional_functions: &self.conditional_functions,
                pure_call_functions: &self.pure_call_functions,
                source_operation: std::ptr::null(),
                pure_call_results: HashMap::new(),
                nested_fold_results: HashMap::new(),
                conditional_results: HashMap::new(),
                fold_carried_versions: Vec::new(),
                known_constants: HashMap::new(),
            };
            lower.copy_pointer_to_stack(carried_ptr, carried, program.carried_count)?;
            lower.lower_function_fold_on_stack(carried, &captures, Some(captures_ptr), &program)?;
            lower.copy_stack_to_pointer(carried, carried_ptr, program.carried_count)?;
            status::succeed(lower.fb);
            drop(lower);
            scratch::finalize(fb);
        }
        self.module.queue_function(function, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(function)
    }

    fn existing_fold_function(
        &mut self,
        key: usize,
        program: &rumoca_ir_solve::FunctionFoldProgram,
    ) -> Option<FuncId> {
        if let Some(&function) = self.fold_functions.get(&key) {
            return Some(function);
        }
        let function = self
            .canonical_fold_functions
            .iter()
            .find_map(|(canonical, function)| {
                (canonical.as_ref() == program).then_some(*function)
            })?;
        self.fold_functions.insert(key, function);
        Some(function)
    }

    fn compile_row(
        &mut self,
        row: &[LinearOp],
        kind: RowKind,
        name: &str,
    ) -> Result<FuncId, CompileError> {
        self.prepare_row_conditionals(std::iter::once(row), kind)?;
        let pointer_type = self.module.target_config().pointer_type();

        let mut signature = self.module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type)); // y
        signature.params.push(AbiParam::new(pointer_type)); // p
        signature.params.push(AbiParam::new(types::F64)); // t
        if kind.has_seed() {
            signature.params.push(AbiParam::new(pointer_type)); // v
        }
        signature.params.push(AbiParam::new(pointer_type)); // out (written, not returned)

        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let func_id = self
            .module
            .declare_function(name, Linkage::Local, &signature)
            .map_err(to_backend_err)?;

        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);

            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let y_ptr = params[0];
            let p_ptr = params[1];
            let t_value = params[2];
            let (v_ptr, out_ptr) = if kind.has_seed() {
                (Some(params[3]), params[4])
            } else {
                (None, params[3])
            };

            let mut regs: HashMap<u32, cranelift_codegen::ir::Value> = HashMap::new();
            let mut loaded_y = HashMap::new();
            let mut loaded_p = HashMap::new();
            let flags = MemFlags::new();
            let backing_regs_ptr = create_row_register_tape(&mut fb, pointer_type, row)?;
            let mut row_lower = RowLowerCtx {
                fb: &mut fb,
                module: &mut self.module,
                math: &mut self.math,
                regs: &mut regs,
                y_ptr,
                p_ptr,
                t_value,
                v_ptr,
                backing_regs_ptr,
                flags,
                loaded_y: backing_regs_ptr.is_none().then_some(&mut loaded_y),
                loaded_p: backing_regs_ptr.is_none().then_some(&mut loaded_p),
                fold_carried: None,
                fold_indices: None,
                fold_index_constants: None,
                fold_captures: None,
                fold_captures_ptr: None,
                conditional_captures: None,
                conditional_captures_ptr: None,
                fold_functions: &self.fold_functions,
                conditional_functions: &self.conditional_functions,
                pure_call_functions: &self.pure_call_functions,
                source_operation: std::ptr::null(),
                pure_call_results: HashMap::new(),
                nested_fold_results: HashMap::new(),
                conditional_results: HashMap::new(),
                fold_carried_versions: Vec::new(),
                known_constants: HashMap::new(),
            };

            count_lowered_program_body();
            row_lower.lower_row_outputs(row, out_ptr)?;
            status::succeed(&mut fb);
            scratch::finalize(fb);
        }

        self.module.queue_function(func_id, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(func_id)
    }

    fn prepare_row_conditionals<'a>(
        &mut self,
        rows: impl Iterator<Item = &'a [LinearOp]> + Clone,
        kind: RowKind,
    ) -> Result<bool, CompileError> {
        // Outlined operation addresses are only valid for this borrowed row group.
        self.conditional_functions.outlined.clear();
        for row in rows.clone() {
            self.ensure_fold_programs(row, kind)?;
            self.ensure_conditional_programs(row, kind)?;
        }

        // Bound repeated expansion of closed unowned conditional bodies in
        // native row groups. Their source operation counts omit native work.
        const MAX_INLINE_CLOSED_CONDITIONALS: usize = 7;
        let eligible = rows.flatten().filter_map(|op| {
            let LinearOp::FunctionConditional { program, .. } = op else {
                return None;
            };
            (program.owner.is_none() && conditional_regions_are_closed(program))
                .then_some((op, program))
        });
        if eligible
            .clone()
            .take(MAX_INLINE_CLOSED_CONDITIONALS + 1)
            .count()
            <= MAX_INLINE_CLOSED_CONDITIONALS
        {
            return Ok(false);
        }
        for (op, program) in eligible {
            let key = (std::ptr::from_ref(op) as usize, kind.has_seed());
            if self.conditional_functions.outlined.contains_key(&key) {
                continue;
            }
            let id = NEXT_OUTLINED_CONDITIONAL_ID.fetch_add(1, Ordering::Relaxed);
            let role = if kind.has_seed() {
                "directional"
            } else {
                "residual"
            };
            let name = format!("rumoca_{role}_conditional_{id}");
            let function = self.compile_conditional_helper(program, kind, &name)?;
            self.conditional_functions.outlined.insert(key, function);
        }
        Ok(true)
    }

    fn compile_residual_program(
        &mut self,
        row: &[LinearOp],
        row_index: usize,
    ) -> Result<ResidualFuncIds, CompileError> {
        let profile_id = NEXT_RESIDUAL_KERNEL_ID.fetch_add(1, Ordering::Relaxed);
        if row.len() <= RESIDUAL_CHUNK_THRESHOLD || !row.iter().cloned().all(chunkable_op) {
            return self
                .compile_row(
                    row,
                    RowKind::Residual,
                    &format!("rumoca_residual_program_{profile_id}_row_{row_index}"),
                )
                .map(ResidualFuncIds::Whole);
        }
        let mut output_base = 0usize;
        let mut ids = checked_vec_with_capacity(
            row.len().div_ceil(RESIDUAL_CHUNK_OPS),
            "residual chunk function ids",
        )?;
        for (chunk_index, chunk) in row.chunks(RESIDUAL_CHUNK_OPS).enumerate() {
            ids.push(self.compile_residual_chunk(
                chunk,
                output_base,
                &format!(
                    "rumoca_residual_program_{profile_id}_row_{row_index}_chunk_{chunk_index}"
                ),
            )?);
            output_base = output_base.saturating_add(
                chunk
                    .iter()
                    .filter(|op| matches!(op, LinearOp::StoreOutput { .. }))
                    .count(),
            );
        }
        Ok(ResidualFuncIds::Chunked(ids))
    }

    /// Several rows as one function writing their outputs in order: the
    /// residual ABI, or with `RowKind::JacobianV` the Jacobian-row ABI that
    /// also takes the direction `v` before the outputs.
    fn compile_row_batch(
        &mut self,
        rows: &[Vec<LinearOp>],
        kind: RowKind,
    ) -> Result<FuncId, CompileError> {
        self.prepare_row_conditionals(rows.iter().map(Vec::as_slice), kind)?;
        let pointer_type = self.module.target_config().pointer_type();
        let mut signature = self.module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(pointer_type));
        signature.params.push(AbiParam::new(types::F64));
        if kind.has_seed() {
            signature.params.push(AbiParam::new(pointer_type)); // v
        }
        signature.params.push(AbiParam::new(pointer_type));
        let profile_id = NEXT_RESIDUAL_KERNEL_ID.fetch_add(1, Ordering::Relaxed);
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let name = if kind.has_seed() {
            format!("rumoca_jacobian_batch_{profile_id}")
        } else {
            format!("rumoca_residual_batch_{profile_id}")
        };
        let func_id = self
            .module
            .declare_function(&name, Linkage::Local, &signature)
            .map_err(to_backend_err)?;
        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);
            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let (y_ptr, p_ptr, t_value) = (params[0], params[1], params[2]);
            let (v_ptr, out_ptr) = if kind.has_seed() {
                (Some(params[3]), params[4])
            } else {
                (None, params[3])
            };
            let mut loaded_y = HashMap::new();
            let mut loaded_p = HashMap::new();
            let mut conditional_results = HashMap::new();
            let mut output_base = 0usize;
            for row in rows {
                let mut regs = HashMap::new();
                let backing_regs_ptr = create_row_register_tape(&mut fb, pointer_type, row)?;
                let mut row_lower = RowLowerCtx {
                    fb: &mut fb,
                    module: &mut self.module,
                    math: &mut self.math,
                    regs: &mut regs,
                    y_ptr,
                    p_ptr,
                    t_value,
                    v_ptr,
                    backing_regs_ptr,
                    flags: MemFlags::new(),
                    loaded_y: backing_regs_ptr.is_none().then_some(&mut loaded_y),
                    loaded_p: backing_regs_ptr.is_none().then_some(&mut loaded_p),
                    fold_carried: None,
                    fold_indices: None,
                    fold_index_constants: None,
                    fold_captures: None,
                    fold_captures_ptr: None,
                    conditional_captures: None,
                    conditional_captures_ptr: None,
                    fold_functions: &self.fold_functions,
                    conditional_functions: &self.conditional_functions,
                    pure_call_functions: &self.pure_call_functions,
                    source_operation: std::ptr::null(),
                    pure_call_results: HashMap::new(),
                    nested_fold_results: HashMap::new(),
                    conditional_results: std::mem::take(&mut conditional_results),
                    fold_carried_versions: Vec::new(),
                    known_constants: HashMap::new(),
                };
                count_lowered_program_body();
                row_lower.lower_row_outputs_from(row, out_ptr, output_base)?;
                conditional_results = std::mem::take(&mut row_lower.conditional_results);
                output_base += ScalarProgramBlock::program_output_count(row);
            }
            status::succeed(&mut fb);
            scratch::finalize(fb);
        }
        self.module.queue_function(func_id, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(func_id)
    }

    fn compile_residual_chunk(
        &mut self,
        chunk: &[LinearOp],
        output_base: usize,
        name: &str,
    ) -> Result<FuncId, CompileError> {
        let pointer_type = self.module.target_config().pointer_type();
        let mut signature = self.module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type)); // y
        signature.params.push(AbiParam::new(pointer_type)); // p
        signature.params.push(AbiParam::new(types::F64)); // t
        signature.params.push(AbiParam::new(pointer_type)); // out
        signature.params.push(AbiParam::new(pointer_type)); // register tape
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let func_id = self
            .module
            .declare_function(name, Linkage::Local, &signature)
            .map_err(to_backend_err)?;
        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);
            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let mut regs = HashMap::new();
            let mut loaded_y = HashMap::new();
            let mut loaded_p = HashMap::new();
            let mut row_lower = RowLowerCtx {
                fb: &mut fb,
                module: &mut self.module,
                math: &mut self.math,
                regs: &mut regs,
                y_ptr: params[0],
                p_ptr: params[1],
                t_value: params[2],
                v_ptr: None,
                backing_regs_ptr: Some(params[4]),
                flags: MemFlags::new(),
                loaded_y: Some(&mut loaded_y),
                loaded_p: Some(&mut loaded_p),
                fold_carried: None,
                fold_indices: None,
                fold_index_constants: None,
                fold_captures: None,
                fold_captures_ptr: None,
                conditional_captures: None,
                conditional_captures_ptr: None,
                fold_functions: &self.fold_functions,
                conditional_functions: &self.conditional_functions,
                pure_call_functions: &self.pure_call_functions,
                source_operation: std::ptr::null(),
                pure_call_results: HashMap::new(),
                nested_fold_results: HashMap::new(),
                conditional_results: HashMap::new(),
                fold_carried_versions: Vec::new(),
                known_constants: HashMap::new(),
            };
            row_lower.lower_row_outputs_from(chunk, params[3], output_base)?;
            status::succeed(&mut fb);
            scratch::finalize(fb);
        }
        self.module.queue_function(func_id, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(func_id)
    }

    fn compile_assignment_schedule<R: AsRef<[LinearOp]>>(
        &mut self,
        rows: &[R],
        target_y_indices: &[usize],
        seed: Option<usize>,
    ) -> Result<Vec<FuncId>, CompileError> {
        let kind = schedule_row_kind(seed);
        if !self.prepare_row_conditionals(rows.iter().map(AsRef::as_ref), kind)? {
            return self
                .compile_assignment_slice(rows, target_y_indices, seed)
                .map(|function| vec![function]);
        }
        // Expanded schedules keep each issued segment's commit boundary.
        // A small slice keeps several segments in one native call.
        const SEGMENTS_PER_SLICE: usize = 4;
        let mut remaining_targets = target_y_indices;
        let mut slices = Vec::with_capacity(rows.len().div_ceil(SEGMENTS_PER_SLICE));
        for rows in rows.chunks(SEGMENTS_PER_SLICE) {
            let count = rows
                .iter()
                .map(|row| ScalarProgramBlock::program_output_count(row.as_ref()))
                .sum();
            let (targets, remaining) = remaining_targets.split_at(count);
            slices.push(self.compile_assignment_slice(rows, targets, seed)?);
            remaining_targets = remaining;
        }
        Ok(slices)
    }

    fn compile_assignment_slice<R: AsRef<[LinearOp]>>(
        &mut self,
        rows: &[R],
        target_y_indices: &[usize],
        seed: Option<usize>,
    ) -> Result<FuncId, CompileError> {
        let seed_offset = seed
            .map(|start| {
                start
                    .checked_mul(8)
                    .and_then(|bytes| i64::try_from(bytes).ok())
                    .ok_or_else(|| {
                        CompileError::Backend(
                            "assignment schedule seed offset overflow".to_string(),
                        )
                    })
            })
            .transpose()?;
        let pointer_type = self.module.target_config().pointer_type();
        let mut signature = self.module.make_signature();
        signature.returns.push(AbiParam::new(types::I8));
        signature.params.push(AbiParam::new(pointer_type)); // mutable y
        signature.params.push(AbiParam::new(pointer_type)); // p
        signature.params.push(AbiParam::new(types::F64)); // t
        signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
        let profile_id = NEXT_ASSIGNMENT_KERNEL_ID.fetch_add(1, Ordering::Relaxed);
        let func_id = self
            .module
            .declare_function(
                &format!("rumoca_assignment_schedule_{profile_id}"),
                Linkage::Local,
                &signature,
            )
            .map_err(to_backend_err)?;
        let mut context = self.module.make_context();
        context.func.signature = signature;
        let mut fb_ctx = FunctionBuilderContext::new();
        {
            let mut fb = FunctionBuilder::new(&mut context.func, &mut fb_ctx);
            let entry = fb.create_block();
            fb.append_block_params_for_function_params(entry);
            fb.switch_to_block(entry);
            fb.seal_block(entry);
            let params = fb.block_params(entry).to_vec();
            let _frame = scratch::enter(&mut fb);
            let (y_ptr, p_ptr, t_value) = (params[0], params[1], params[2]);
            let v_ptr = seed_offset.map(|offset| fb.ins().iadd_imm(y_ptr, offset));
            let flags = MemFlags::new();
            let mut target_offset = 0usize;
            for row in rows {
                let row = row.as_ref();
                // Assignment programs execute sequentially and may overwrite
                // solver-Y slots read by later programs. Keep load CSE local
                // to one program: cross-program SSA values become stale after
                // a tape-backed tensor program commits its targets, and long
                // lived values also increase register-allocation pressure.
                let mut loaded_y = HashMap::new();
                let mut loaded_p = HashMap::new();
                let output_count = ScalarProgramBlock::program_output_count(row);
                let targets = &target_y_indices[target_offset..target_offset + output_count];
                let mut regs = HashMap::new();
                let backing_regs_ptr = create_row_register_tape(&mut fb, pointer_type, row)?;
                let mut row_lower = RowLowerCtx {
                    fb: &mut fb,
                    module: &mut self.module,
                    math: &mut self.math,
                    regs: &mut regs,
                    y_ptr,
                    p_ptr,
                    t_value,
                    v_ptr,
                    backing_regs_ptr,
                    flags,
                    loaded_y: backing_regs_ptr.is_none().then_some(&mut loaded_y),
                    loaded_p: backing_regs_ptr.is_none().then_some(&mut loaded_p),
                    fold_carried: None,
                    fold_indices: None,
                    fold_index_constants: None,
                    fold_captures: None,
                    fold_captures_ptr: None,
                    conditional_captures: None,
                    conditional_captures_ptr: None,
                    fold_functions: &self.fold_functions,
                    conditional_functions: &self.conditional_functions,
                    pure_call_functions: &self.pure_call_functions,
                    source_operation: std::ptr::null(),
                    pure_call_results: HashMap::new(),
                    nested_fold_results: HashMap::new(),
                    conditional_results: HashMap::new(),
                    fold_carried_versions: Vec::new(),
                    known_constants: HashMap::new(),
                };
                row_lower.lower_assignments(row, targets)?;
                target_offset += output_count;
            }
            status::succeed(&mut fb);
            scratch::finalize(fb);
        }
        self.module.queue_function(func_id, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(func_id)
    }
}

fn create_row_register_tape(
    fb: &mut FunctionBuilder<'_>,
    pointer_type: cranelift_codegen::ir::Type,
    row: &[LinearOp],
) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
    if register_storage::can_use_direct_registers(row) {
        return Ok(None);
    }
    if !row.iter().any(|operation| {
        matches!(
            operation,
            LinearOp::DotProduct { .. }
                | LinearOp::MatrixMultiply { .. }
                | LinearOp::TensorBinary { .. }
                | LinearOp::TensorIntegerPower { .. }
                | LinearOp::TensorTranspose { .. }
                | LinearOp::TensorConcatenate { .. }
                | LinearOp::TensorUpdate { .. }
                | LinearOp::TensorFill { .. }
                | LinearOp::TensorIdentity { .. }
                | LinearOp::TensorLoad { .. }
        )
    }) {
        return Ok(None);
    }
    create_register_tape(fb, pointer_type, row)
}

fn create_fold_register_tape(
    fb: &mut FunctionBuilder<'_>,
    pointer_type: cranelift_codegen::ir::Type,
    row: &[LinearOp],
) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
    // Fixed-shape tensor operations lower directly to scalar SSA here, at the
    // final machine-code boundary.  A register tape is only required when an
    // operation must dynamically address a run of intermediate registers.
    // Runtime scalar indices do not require one: their lowering materializes
    // just the indexed source run in a local stack slot.  Tensor-update slices
    // are the sole operation whose compact scan currently addresses the row's
    // register namespace dynamically. An elementwise literal power past the
    // direct-register work bound takes the tape too, so its elements run as
    // one loop instead of `count * products` unrolled multiplications.
    if !row.iter().any(|operation| {
        matches!(
            operation,
            LinearOp::TensorUpdate { subscripts, .. }
                if subscripts.iter().any(|subscript| matches!(
                    subscript,
                    rumoca_ir_solve::TensorUpdateSubscript::Slice { .. }
                ))
        ) || register_storage::integer_power_needs_tape(operation)
    }) {
        return Ok(None);
    }
    create_register_tape(fb, pointer_type, row)
}

fn create_register_tape(
    fb: &mut FunctionBuilder<'_>,
    pointer_type: cranelift_codegen::ir::Type,
    row: &[LinearOp],
) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
    let register_count =
        row.iter().try_fold(0usize, |count, operation| {
            Ok::<_, CompileError>(match max_reg_index(operation.clone())? {
                Some(index) => count.max(index.checked_add(1).ok_or_else(|| {
                    CompileError::Backend("row register tape count overflow".into())
                })?),
                None => count,
            })
        })?;
    let bytes = register_count
        .max(1)
        .checked_mul(std::mem::size_of::<f64>())
        .and_then(|bytes| u32::try_from(bytes).ok())
        .ok_or_else(|| CompileError::Backend("row register tape size overflow".into()))?;
    let tape = scratch::create_slot(fb, bytes)?;
    Ok(Some(scratch::stack_addr(fb, pointer_type, tape, 0)))
}

fn create_typed_cell_slot(
    fb: &mut FunctionBuilder<'_>,
    cells: usize,
    context: &str,
) -> Result<StackSlot, CompileError> {
    let bytes = cells
        .max(1)
        .checked_mul(std::mem::size_of::<u64>())
        .and_then(|bytes| u32::try_from(bytes).ok())
        .ok_or_else(|| CompileError::Backend(format!("{context} stack size overflows")))?;
    scratch::create_slot(fb, bytes)
}

fn typed_cell_type(scalar: rumoca_ir_solve::SolveScalarType) -> cranelift_codegen::ir::Type {
    match scalar {
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary32,
            ..
        } => types::F32,
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary64,
            ..
        } => types::F64,
        rumoca_ir_solve::SolveScalarType::Integer(_)
        | rumoca_ir_solve::SolveScalarType::Boolean => types::I64,
    }
}

fn encode_typed_cell(
    fb: &mut FunctionBuilder<'_>,
    scalar: rumoca_ir_solve::SolveScalarType,
    value: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    match scalar {
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary32,
            ..
        } => fb.ins().fdemote(types::F32, value),
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary64,
            ..
        } => value,
        rumoca_ir_solve::SolveScalarType::Integer(domain) => {
            let integer = fb.ins().fcvt_to_sint_sat(types::I64, value);
            let round_trip = fb.ins().fcvt_from_sint(types::F64, integer);
            let exact = fb.ins().fcmp(FloatCC::Equal, value, round_trip);
            let upper = fb.ins().f64const(9_223_372_036_854_775_808.0);
            let below_upper = fb.ins().fcmp(FloatCC::LessThan, value, upper);
            let minimum = fb.ins().iconst(types::I64, domain.minimum());
            let maximum = fb.ins().iconst(types::I64, domain.maximum());
            let above_minimum = fb
                .ins()
                .icmp(IntCC::SignedGreaterThanOrEqual, integer, minimum);
            let below_maximum = fb
                .ins()
                .icmp(IntCC::SignedLessThanOrEqual, integer, maximum);
            let in_domain = fb.ins().band(above_minimum, below_maximum);
            let exact = fb.ins().band(exact, below_upper);
            let valid = fb.ins().band(exact, in_domain);
            status::require_scalar_payload(fb, valid);
            integer
        }
        rumoca_ir_solve::SolveScalarType::Boolean => {
            let zero = fb.ins().f64const(0.0);
            let condition = fb.ins().fcmp(FloatCC::NotEqual, value, zero);
            fb.ins().uextend(types::I64, condition)
        }
    }
}

fn decode_typed_cell(
    fb: &mut FunctionBuilder<'_>,
    scalar: rumoca_ir_solve::SolveScalarType,
    value: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    match scalar {
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary32,
            ..
        } => fb.ins().fpromote(types::F64, value),
        rumoca_ir_solve::SolveScalarType::Real {
            format: rumoca_ir_solve::SolveRealFormat::Binary64,
            ..
        } => value,
        rumoca_ir_solve::SolveScalarType::Integer(_) => {
            let scalar = fb.ins().fcvt_from_sint(types::F64, value);
            let round_trip = fb.ins().fcvt_to_sint_sat(types::I64, scalar);
            let exact = fb.ins().icmp(IntCC::Equal, value, round_trip);
            let upper = fb.ins().f64const(9_223_372_036_854_775_808.0);
            let below_upper = fb.ins().fcmp(FloatCC::LessThan, scalar, upper);
            let valid = fb.ins().band(exact, below_upper);
            status::require_scalar_payload(fb, valid);
            scalar
        }
        rumoca_ir_solve::SolveScalarType::Boolean => fb.ins().fcvt_from_uint(types::F64, value),
    }
}

struct RowLowerCtx<'a, 'b> {
    fb: &'a mut FunctionBuilder<'b>,
    module: &'a mut JITModule,
    math: &'a mut MathImports,
    regs: &'a mut HashMap<u32, cranelift_codegen::ir::Value>,
    y_ptr: cranelift_codegen::ir::Value,
    p_ptr: cranelift_codegen::ir::Value,
    t_value: cranelift_codegen::ir::Value,
    v_ptr: Option<cranelift_codegen::ir::Value>,
    backing_regs_ptr: Option<cranelift_codegen::ir::Value>,
    flags: MemFlags,
    loaded_y: Option<&'a mut HashMap<usize, cranelift_codegen::ir::Value>>,
    loaded_p: Option<&'a mut HashMap<usize, cranelift_codegen::ir::Value>>,
    fold_carried: Option<StackSlot>,
    fold_indices: Option<&'a [cranelift_codegen::ir::Value]>,
    fold_index_constants: Option<&'a [f64]>,
    fold_captures: Option<&'a [cranelift_codegen::ir::Value]>,
    fold_captures_ptr: Option<cranelift_codegen::ir::Value>,
    conditional_captures: Option<&'a HashMap<usize, cranelift_codegen::ir::Value>>,
    conditional_captures_ptr: Option<cranelift_codegen::ir::Value>,
    fold_functions: &'a HashMap<usize, FuncId>,
    conditional_functions: &'a ConditionalFunctions,
    pure_call_functions:
        &'a HashMap<rumoca_ir_solve::SolvePureCallOwnerId, typed_program::PureCallImport>,
    source_operation: *const LinearOp,
    pure_call_results: HashMap<PureCallResultKey, StackSlot>,
    nested_fold_results: HashMap<NestedFoldCallKey, StackSlot>,
    conditional_results: HashMap<rumoca_ir_solve::FunctionConditionalOwnerId, StackSlot>,
    fold_carried_versions: Vec<u32>,
    known_constants: HashMap<u32, f64>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum NestedFoldInitialKey {
    Registers(Box<[cranelift_codegen::ir::Value]>),
    ParentCarried {
        base: usize,
        count: usize,
        versions: Box<[u32]>,
    },
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct NestedFoldCallKey {
    program: FuncId,
    initial: Box<[NestedFoldInitialKey]>,
    captures: Box<[cranelift_codegen::ir::Value]>,
    guard: Option<(cranelift_codegen::ir::Value, bool)>,
}

/// One native pure-call result is reusable only for the exact SSA inputs that
/// produced it. The same owner may occur repeatedly with different primal or
/// tangent values, as it does while constructing an affine derivative basis.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct PureCallResultKey {
    owner: rumoca_ir_solve::SolvePureCallOwnerId,
    directional: bool,
    /// The observation form stops early and publishes only predicates, so its
    /// result is never a stand-in for the value row.
    observation: bool,
    inputs: Box<[u32]>,
}

/// The native helper one typed pure-call site dispatches to, with the typed
/// interface it was imported under.
///
/// `inputs` and `outputs` are the site's checked value types, already matched
/// against the import; `directional` selects the tangent-carrying helper and
/// also distinguishes the two results a single owner can cache.
#[derive(Clone, Copy)]
struct PureCallTarget<'a> {
    owner: rumoca_ir_solve::SolvePureCallOwnerId,
    inputs: &'a [rumoca_ir_solve::SolveValueType],
    outputs: &'a [rumoca_ir_solve::SolvePureCallOutput],
    function: FuncId,
    directional: bool,
    /// The outputs the site publishes to its registers.
    published: PublishedOutputs<'a>,
}

/// Which outputs of a native owner call a site writes to its registers.
#[derive(Clone, Copy)]
enum PublishedOutputs<'a> {
    All,
    /// An assertion observation publishes only its ordered predicate outputs.
    Predicates(&'a [usize]),
}

struct NestedFoldOutput<'a> {
    parent_carried: StackSlot,
    output_base: usize,
    initial: &'a [rumoca_ir_solve::FoldInitialSource],
    capture_start: u32,
    program: &'a Arc<rumoca_ir_solve::FunctionFoldProgram>,
    result_base: usize,
    result_count: usize,
    condition: Option<u32>,
    nested_when_true: bool,
}

#[derive(Clone, Copy)]
struct StaticMatrixOutput {
    dst_start: u32,
    lhs_start: u32,
    rhs_start: u32,
    row: usize,
    column: usize,
    inner: usize,
    columns: usize,
    lanes: usize,
}

#[derive(Clone, Copy)]
struct StaticMatrixMultiply {
    dst_start: u32,
    lhs_start: u32,
    rhs_start: u32,
    rows: usize,
    inner: usize,
    columns: usize,
    lanes: usize,
}

struct TensorCrossComponent<'a> {
    dst_start: u32,
    lhs: &'a [cranelift_codegen::ir::Value],
    rhs: &'a [cranelift_codegen::ir::Value],
    component: usize,
    first: usize,
    second: usize,
    lanes: usize,
}

struct StaticTransposeCell {
    dst_start: u32,
    src_start: u32,
    rows: usize,
    columns: usize,
    value_width: usize,
    row: usize,
    column: usize,
}

/// One tensor load from a runtime input vector into a register range.
///
/// `input_start` is the first element of the run inside `input` and `count`
/// its length; `seed_start` is the matching offset in the directional seed
/// when the load carries a tangent lane; `lanes` is the number of adjacent
/// values stored per element.
#[derive(Clone, Copy)]
struct TensorLoadRequest {
    dst_start: u32,
    input: rumoca_ir_solve::TensorInputKind,
    input_start: usize,
    count: usize,
    seed_start: Option<usize>,
    lanes: usize,
}

/// One dense tensor update: a base tensor with a subscripted run patched into
/// it.
///
/// `dimensions` are the extents walked, `subscripts` the checked coordinates
/// of the patch, `value_start` the run supplying the patched values, and
/// `lanes` the number of adjacent values stored per element.
#[derive(Clone, Copy)]
struct TensorUpdateRequest<'a> {
    dst_start: u32,
    base_start: u32,
    value_start: u32,
    dimensions: &'a [u32],
    subscripts: &'a [rumoca_ir_solve::TensorUpdateSubscript],
    lanes: usize,
}

#[derive(Clone, Copy)]
struct TensorBinaryRequest {
    dst_start: u32,
    op: BinaryOp,
    lhs_start: u32,
    rhs_start: u32,
    count: usize,
    lhs_stride: usize,
    rhs_stride: usize,
    lanes: usize,
}

#[derive(Clone, Copy)]
struct TensorConcatenateCopy<'a> {
    dst_start: u32,
    source: &'a rumoca_ir_solve::TensorConcatenateSource,
    axis: usize,
    axis_offset: usize,
    inner: usize,
    result_block: usize,
    lanes: usize,
}

impl<'a, 'b> RowLowerCtx<'a, 'b> {
    fn lower_assignments(
        &mut self,
        row: &[LinearOp],
        targets: &[usize],
    ) -> Result<(), CompileError> {
        let mut outputs = Vec::with_capacity(targets.len());
        for op in row {
            self.source_operation = op as *const _;
            self.lower_assignment_output(op.clone(), &mut outputs)?;
        }
        if outputs.len() != targets.len() {
            return Err(CompileError::Input(format!(
                "assignment schedule program has {} outputs but {} targets",
                outputs.len(),
                targets.len()
            )));
        }
        self.store_assignment_outputs(row, outputs, targets)
    }

    fn store_assignment_outputs_unrecorded(
        &mut self,
        outputs: Vec<cranelift_codegen::ir::Value>,
        targets: &[usize],
    ) -> Result<(), CompileError> {
        for (value, &target) in outputs.into_iter().zip(targets) {
            let offset = target
                .checked_mul(std::mem::size_of::<f64>())
                .and_then(|value| i32::try_from(value).ok())
                .ok_or_else(|| {
                    CompileError::Input("assignment target byte offset exceeds i32".to_string())
                })?;
            self.fb.ins().store(self.flags, value, self.y_ptr, offset);
            if let Some(loaded_y) = self.loaded_y.as_deref_mut() {
                loaded_y.insert(target, value);
            }
        }
        Ok(())
    }

    fn lower_assignment_output(
        &mut self,
        operation: LinearOp,
        outputs: &mut Vec<cranelift_codegen::ir::Value>,
    ) -> Result<(), CompileError> {
        if let LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } = operation
        {
            outputs.extend(self.lower_output_range(start, count, stride)?);
            return Ok(());
        }
        if let Some(value) = self.lower_op(operation)? {
            outputs.push(value);
        }
        Ok(())
    }

    /// Lower every op in `row`, writing each `StoreOutput` result to the next
    /// consecutive `out[k]` slot so a multi-output program fills consecutive
    /// output slots. (`lower_op` returns `Some(value)` exactly for StoreOutput.)
    fn lower_row_outputs(
        &mut self,
        row: &[LinearOp],
        out_ptr: cranelift_codegen::ir::Value,
    ) -> Result<(), CompileError> {
        self.lower_row_outputs_from(row, out_ptr, 0)
    }

    fn lower_row_outputs_from(
        &mut self,
        row: &[LinearOp],
        out_ptr: cranelift_codegen::ir::Value,
        output_base: usize,
    ) -> Result<(), CompileError> {
        let mut out_idx = i32::try_from(output_base)
            .map_err(|_| CompileError::Backend("residual output index exceeds i32".to_string()))?;
        for op in row {
            self.source_operation = op as *const _;
            out_idx = self.lower_recorded_output(op, out_ptr, out_idx)?;
        }
        Ok(())
    }

    fn lower_output_range(
        &mut self,
        start: u32,
        count: usize,
        stride: usize,
    ) -> Result<Vec<cranelift_codegen::ir::Value>, CompileError> {
        let mut values = Vec::with_capacity(count);
        for ordinal in 0..count {
            values.push(self.lookup(checked_strided_register(
                start,
                ordinal,
                stride,
                "output range",
            )?)?);
        }
        Ok(values)
    }

    // SPEC_0021: exhaustive dispatch over every LinearOp native lowering contract.
    #[expect(
        clippy::too_many_lines,
        clippy::excessive_nesting,
        reason = "one exhaustive native dispatcher makes unsupported LinearOp variants fail closed"
    )]
    fn lower_op_native(
        &mut self,
        op: LinearOp,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        match op {
            LinearOp::Const { dst, value } => {
                let value = self.fb.ins().f64const(value);
                self.insert(dst, value)
            }
            LinearOp::LoadTime { dst } => self.insert(dst, self.t_value),
            LinearOp::LoadY { dst, index } => self.lower_loaded_y_reg(dst, index),
            LinearOp::LoadP { dst, index } => self.lower_loaded_p_reg(dst, index),
            LinearOp::LoadIndexedP {
                dst,
                base,
                count,
                index,
            } => self.lower_indexed_loaded_reg(dst, self.p_ptr, base, count, index),
            LinearOp::LoadIndexedRegister {
                dst,
                base,
                stride,
                dimensions,
                indices,
            } => self.lower_indexed_register(dst, base, stride, &dimensions, &indices),
            LinearOp::LoadSeed { dst, index } => self.lower_seed_reg(dst, index),
            LinearOp::LoadIndexedSeed {
                dst,
                base,
                count,
                index,
            } => {
                let base_ptr = self.v_ptr.ok_or_else(|| {
                    CompileError::Backend("LoadIndexedSeed in row without seed input".to_string())
                })?;
                self.lower_indexed_loaded_reg(dst, base_ptr, base, count, index)
            }
            LinearOp::LoadFoldCarried { dst, index } => {
                let carried = self.fold_carried.ok_or_else(|| {
                    CompileError::Backend("invalid function-fold carried load".to_string())
                })?;
                let offset = i32::try_from(index.checked_mul(8).ok_or_else(|| {
                    CompileError::Backend("function-fold carried offset overflow".to_string())
                })?)
                .map_err(|_| {
                    CompileError::Backend("function-fold carried offset exceeds i32".to_string())
                })?;
                let value = scratch::stack_load(self.fb, types::F64, carried, offset);
                self.insert(dst, value)
            }
            LinearOp::LoadIndexedFoldCarried {
                dst,
                base,
                stride,
                dimensions,
                indices,
            } => self.lower_indexed_fold_carried(dst, base, stride, &dimensions, &indices),
            LinearOp::LoadIndexedFoldCapture {
                dst,
                base,
                stride,
                dimensions,
                indices,
            } => self.lower_indexed_fold_capture(dst, base, stride, &dimensions, &indices),
            LinearOp::LoadFoldIndex { dst, dimension } => {
                let value = self
                    .fold_indices
                    .and_then(|values| values.get(dimension))
                    .copied()
                    .ok_or_else(|| {
                        CompileError::Backend("invalid function-fold binder load".to_string())
                    })?;
                self.insert(dst, value)
            }
            LinearOp::LoadFoldCapture { dst, index } => {
                let value = self
                    .fold_captures
                    .and_then(|values| values.get(index))
                    .copied()
                    .ok_or_else(|| {
                        CompileError::Backend("invalid function-fold capture load".to_string())
                    })?;
                self.insert(dst, value)
            }
            LinearOp::LoadFunctionConditionalCapture { dst, index } => {
                let value = self
                    .conditional_captures
                    .and_then(|values| values.get(&index))
                    .copied()
                    .ok_or_else(|| {
                        CompileError::Backend(
                            "invalid function-conditional capture load".to_string(),
                        )
                    })?;
                self.insert(dst, value)
            }
            LinearOp::LoadFunctionConditionalCaptureRange {
                dst_start,
                index_start,
                count,
            } => {
                let captures = self.conditional_captures.ok_or_else(|| {
                    CompileError::Backend(
                        "invalid function-conditional capture range load".to_string(),
                    )
                })?;
                let mut output = None;
                for offset in 0..count {
                    let value =
                        captures
                            .get(&(index_start + offset))
                            .copied()
                            .ok_or_else(|| {
                                CompileError::Backend(
                                    "invalid function-conditional capture range load".to_string(),
                                )
                            })?;
                    output = self.insert(
                        checked_reg_offset(
                            dst_start,
                            offset,
                            "function conditional capture range destination",
                        )?,
                        value,
                    )?;
                }
                Ok(output)
            }
            LinearOp::Move { dst, src } => {
                let value = self.lookup(src)?;
                self.insert(dst, value)
            }
            LinearOp::LinearSolveComponent {
                dst,
                matrix_start,
                rhs_start,
                n,
                component,
            } => self.lower_linear_solve_component(dst, matrix_start, rhs_start, n, component),
            LinearOp::DotProduct {
                dst,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
            } => self.lower_dot_product(dst, lhs_start, rhs_start, count, lhs_stride, rhs_stride),
            LinearOp::MatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes,
            } => self.lower_matrix_multiply(
                dst_start,
                lhs_start,
                rhs_start,
                MatrixProductShape {
                    rows,
                    inner,
                    columns,
                    lanes,
                },
            ),
            LinearOp::TensorBinary {
                dst_start,
                op,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
                lanes,
            } => self.lower_tensor_binary(TensorBinaryRequest {
                dst_start,
                op,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
                lanes,
            }),
            LinearOp::TensorIntegerPower {
                dst_start,
                src_start,
                count,
                power,
                lanes,
            } => self.lower_tensor_integer_power(dst_start, src_start, count, power, lanes),
            LinearOp::TensorCross {
                dst_start,
                lhs_start,
                rhs_start,
                lanes,
            } => self.lower_tensor_cross(dst_start, lhs_start, rhs_start, lanes),
            LinearOp::TensorTranspose {
                dst_start,
                src_start,
                rows,
                columns,
                element_width,
                lanes,
            } => self.lower_tensor_transpose(
                dst_start,
                src_start,
                rows,
                columns,
                element_width,
                lanes,
            ),
            LinearOp::TensorConcatenate {
                dst_start,
                sources,
                dimensions,
                axis,
                lanes,
            } => self.lower_tensor_concatenate(dst_start, &sources, &dimensions, axis, lanes),
            LinearOp::TensorUpdate {
                dst_start,
                base_start,
                value_start,
                dimensions,
                subscripts,
                lanes,
            } => self.lower_tensor_update(TensorUpdateRequest {
                dst_start,
                base_start,
                value_start,
                dimensions: &dimensions,
                subscripts: &subscripts,
                lanes,
            }),
            LinearOp::TensorFill {
                dst_start,
                value_start,
                count,
                lanes,
            } => self.lower_tensor_fill(dst_start, value_start, count, lanes),
            LinearOp::TensorIdentity {
                dst_start,
                size,
                lanes,
            } => self.lower_tensor_identity(dst_start, size, lanes),
            LinearOp::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                seed_start,
                lanes,
            } => self.lower_tensor_load(TensorLoadRequest {
                dst_start,
                input,
                input_start,
                count,
                seed_start,
                lanes,
            }),
            LinearOp::TableBounds { dst, table_id, max } => {
                self.lower_table_bounds(dst, table_id, max)
            }
            LinearOp::TableLookup {
                dst,
                table_id,
                column,
                input,
            } => self.lower_table_lookup(dst, table_id, column, input, TableHostFn::Lookup),
            LinearOp::TableLookupSlope {
                dst,
                table_id,
                column,
                input,
            } => self.lower_table_lookup(dst, table_id, column, input, TableHostFn::LookupSlope),
            LinearOp::TableNextEvent {
                dst,
                table_id,
                time,
            } => self.lower_table_next_event(dst, table_id, time),
            LinearOp::RandomInitialState { .. }
            | LinearOp::RandomResult { .. }
            | LinearOp::RandomState { .. }
            | LinearOp::ImpureRandomInit { .. }
            | LinearOp::ImpureRandom { .. }
            | LinearOp::ImpureRandomInteger { .. } => Err(CompileError::Backend(
                "cranelift row compiler does not support discrete random solve-IR ops".to_string(),
            )),
            LinearOp::Unary { dst, op, arg } => {
                let x = self.lookup(arg)?;
                let value = emit_unary_op(self.fb, self.module, self.math, op, x)?;
                self.insert(dst, value)
            }
            LinearOp::Binary { dst, op, lhs, rhs } => {
                let l = self.lookup(lhs)?;
                let r = self.lookup(rhs)?;
                let value = emit_binary_op(self.fb, self.module, self.math, op, l, r)?;
                self.insert(dst, value)
            }
            LinearOp::Compare { dst, op, lhs, rhs } => {
                let l = self.lookup(lhs)?;
                let r = self.lookup(rhs)?;
                let cond = emit_compare_op(self.fb, op, l, r);
                let value = bool_to_f64(self.fb, cond);
                self.insert(dst, value)
            }
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => {
                let condition = self.lookup(cond)?;
                let when_true = self.lookup(if_true)?;
                let when_false = self.lookup(if_false)?;
                let zero = self.fb.ins().f64const(0.0);
                let is_true = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
                let value = self.fb.ins().select(is_true, when_true, when_false);
                self.insert(dst, value)
            }
            LinearOp::FunctionFold {
                dst_start,
                initial_start,
                capture_start,
                program,
            } => self.lower_function_fold(dst_start, initial_start, capture_start, &program),
            LinearOp::GuardedFunctionFold {
                dst_start,
                initial_start,
                capture_start,
                activation,
                program,
            } => self.lower_guarded_function_fold(
                dst_start,
                initial_start,
                capture_start,
                activation,
                &program,
            ),
            LinearOp::FunctionConditional {
                dst_start,
                capture_start,
                program,
            } => self.lower_function_conditional(dst_start, capture_start, &program),
            LinearOp::PureCallObservation {
                dst_start,
                input_starts,
                site,
            } => self.lower_pure_call_observation(dst_start, &input_starts, &site),
            LinearOp::PureCall {
                dst_start,
                input_starts,
                site,
            } => self.lower_pure_call(dst_start, &input_starts, &site),
            LinearOp::PureCallDirectional {
                dst_start,
                input_starts,
                site,
            } => self.lower_pure_call_directional(dst_start, &input_starts, &site),
            LinearOp::StoreOutputFoldTensorUpdate { .. }
            | LinearOp::StoreOutputFunctionFold { .. } => Err(CompileError::Backend(
                "aggregate fold output escaped function-fold lowering".to_string(),
            )),
            LinearOp::StoreOutputRange { .. } => Err(CompileError::Backend(
                "output range escaped its owning program boundary".to_string(),
            )),
            LinearOp::StoreOutput { src } => Ok(Some(self.lookup(src)?)),
        }
    }

    fn lower_function_fold(
        &mut self,
        dst_start: u32,
        initial_start: u32,
        capture_start: u32,
        program: &Arc<rumoca_ir_solve::FunctionFoldProgram>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let carried = (0..program.carried_count)
            .map(|offset| {
                checked_reg_offset(initial_start, offset, "function fold initial")
                    .and_then(|register| self.lookup(register))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let captures = (0..program.capture_count)
            .map(|offset| {
                checked_reg_offset(capture_start, offset, "function fold capture")
                    .and_then(|register| self.lookup(register))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let program_key = self
            .fold_functions
            .get(&(Arc::as_ptr(program) as usize))
            .copied()
            .ok_or_else(|| {
                CompileError::Backend("function-fold kernel was not precompiled".to_string())
            })?;
        let call_key = NestedFoldCallKey {
            program: program_key,
            initial: vec![NestedFoldInitialKey::Registers(
                carried.clone().into_boxed_slice(),
            )]
            .into_boxed_slice(),
            captures: captures.clone().into_boxed_slice(),
            guard: None,
        };
        let carried_slot = if let Some(cached) = self.nested_fold_results.get(&call_key).copied() {
            cached
        } else {
            let carried_bytes = program
                .carried_count
                .checked_mul(std::mem::size_of::<f64>())
                .and_then(|bytes| u32::try_from(bytes).ok())
                .ok_or_else(|| {
                    CompileError::Backend("function-fold carried storage size overflow".to_string())
                })?;
            let carried_slot = scratch::create_slot(self.fb, carried_bytes)?;
            for (offset, value) in carried.iter().copied().enumerate() {
                scratch::stack_store(
                    self.fb,
                    value,
                    carried_slot,
                    stack_element_byte_offset(offset, "function-fold initial")?,
                );
            }
            self.call_fold_kernel(program, carried_slot, &captures)?;
            self.nested_fold_results.insert(call_key, carried_slot);
            carried_slot
        };
        for offset in 0..program.carried_count {
            let value = scratch::stack_load(
                self.fb,
                types::F64,
                carried_slot,
                stack_element_byte_offset(offset, "function-fold result")?,
            );
            self.insert(
                checked_reg_offset(dst_start, offset, "function fold destination")?,
                value,
            )?;
        }
        Ok(None)
    }

    fn lower_pure_call(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        site: &rumoca_ir_solve::SolvePureCallSite,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        self.lower_primal_call(dst_start, input_starts, site, PublishedOutputs::All)
    }

    /// An assertion observation runs the value owner's native helper, exactly
    /// as an ordinary call of the same owner and inputs does, and publishes
    /// only the ordered assertion predicates. The helper never stops on an
    /// assertion, so a failing predicate reads as zero and the event-action
    /// owner that scheduled the row keeps the authored failure and message.
    fn lower_pure_call_observation(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        site: &rumoca_ir_solve::SolveAssertionObservationSite,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        self.lower_primal_call(
            dst_start,
            input_starts,
            site.value_site(),
            PublishedOutputs::Predicates(site.predicate_outputs()),
        )
    }

    fn lower_primal_call(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        site: &rumoca_ir_solve::SolvePureCallSite,
        published: PublishedOutputs<'_>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let import = self
            .pure_call_functions
            .get(&site.owner())
            .cloned()
            .ok_or_else(|| {
                CompileError::Backend(format!(
                    "typed pure-call owner {} has no native helper",
                    site.owner().index()
                ))
            })?;
        if input_starts.len() != site.inputs().len()
            || import.inputs.as_ref() != site.inputs()
            || import.outputs.as_ref() != site.outputs()
        {
            return Err(CompileError::Backend(
                "typed pure-call native interface mismatch".to_string(),
            ));
        }
        let function = match published {
            PublishedOutputs::All => Some(import.function),
            PublishedOutputs::Predicates(_) => import.observation,
        }
        .ok_or_else(|| {
            CompileError::Backend(format!(
                "typed pure-call owner {} has no native assertion observation",
                site.owner().index()
            ))
        })?;
        self.lower_typed_pure_call(
            dst_start,
            input_starts,
            PureCallTarget {
                owner: site.owner(),
                inputs: site.inputs(),
                outputs: site.outputs(),
                function,
                directional: false,
                published,
            },
        )
    }

    fn lower_pure_call_directional(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        site: &rumoca_ir_solve::SolvePureCallDirectionalSite,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let import = self
            .pure_call_functions
            .get(&site.owner())
            .cloned()
            .ok_or_else(|| {
                CompileError::Backend(format!(
                    "typed directional owner {} has no native helper",
                    site.owner().index()
                ))
            })?;
        let directional = import.directional.ok_or_else(|| {
            CompileError::Backend(format!(
                "typed owner {} has no directional native helper",
                site.owner().index()
            ))
        })?;
        if input_starts.len() != site.inputs().len()
            || directional.inputs.as_ref() != site.inputs()
            || directional.outputs.as_ref() != site.outputs()
        {
            return Err(CompileError::Backend(
                "typed directional native interface mismatch".to_string(),
            ));
        }
        self.lower_typed_pure_call(
            dst_start,
            input_starts,
            PureCallTarget {
                owner: site.owner(),
                inputs: site.inputs(),
                outputs: site.outputs(),
                function: directional.function,
                directional: true,
                published: PublishedOutputs::All,
            },
        )
    }

    fn lower_typed_pure_call(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        target: PureCallTarget<'_>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let PureCallTarget {
            owner,
            inputs,
            outputs,
            function,
            directional,
            published,
        } = target;
        let cache_key = PureCallResultKey {
            owner,
            directional,
            observation: matches!(published, PublishedOutputs::Predicates(_)),
            inputs: input_starts.into(),
        };
        if let Some(output_slot) = (!matches!(published, PublishedOutputs::Predicates(_)))
            .then(|| self.pure_call_results.get(&cache_key).copied())
            .flatten()
        {
            self.publish_typed_call_results(dst_start, (outputs, published), output_slot)?;
            return Ok(None);
        }
        let input_cells = inputs.iter().try_fold(0usize, |count, value_type| {
            count.checked_add(value_type.scalar_count() as usize)
        });
        let output_cells = outputs.iter().try_fold(0usize, |count, output| {
            count.checked_add(output.value_type().scalar_count() as usize)
        });
        let input_cells = input_cells
            .ok_or_else(|| CompileError::Backend("typed pure-call input width overflows".into()))?;
        let output_cells = output_cells.ok_or_else(|| {
            CompileError::Backend("typed pure-call output width overflows".into())
        })?;
        let input_slot = create_typed_cell_slot(self.fb, input_cells, "pure-call input")?;
        let output_slot = create_typed_cell_slot(self.fb, output_cells, "pure-call output")?;
        let pointer_type = self.module.target_config().pointer_type();
        let input_ptr = scratch::stack_addr(self.fb, pointer_type, input_slot, 0);
        let output_ptr = scratch::stack_addr(self.fb, pointer_type, output_slot, 0);
        self.pack_typed_call_inputs(input_starts, inputs, input_slot)?;
        if matches!(published, PublishedOutputs::Predicates(_)) {
            let marker = self
                .fb
                .ins()
                .iconst(types::I64, self.source_operation as usize as i64);
            observation_carrier::emit(
                self.module,
                self.fb,
                observation_carrier::ROOT_ENTER,
                owner.index(),
                None,
                (input_ptr, input_cells),
                Some(marker),
            )?;
        }
        let function = declare_far_call_in_func(self.module, function, self.fb.func);
        let arena = scratch::parameter(self.fb);
        let call = self
            .fb
            .ins()
            .call(function, &[input_ptr, output_ptr, arena]);
        let status = self.fb.inst_results(call)[0];
        if matches!(published, PublishedOutputs::Predicates(_)) {
            observation_carrier::emit(
                self.module,
                self.fb,
                observation_carrier::ROOT_EXIT,
                owner.index(),
                None,
                (input_ptr, 0),
                None,
            )?;
        }
        // An observation form that stopped at a failed Error-level assertion
        // has published its predicates; that is its result, not a failure.
        let status = match published {
            PublishedOutputs::All => status,
            PublishedOutputs::Predicates(_) => status::separate_stop(self.fb, status).1,
        };
        status::propagate(self.fb, status);
        if !matches!(published, PublishedOutputs::Predicates(_)) {
            self.pure_call_results.insert(cache_key, output_slot);
        }
        self.publish_typed_call_results(dst_start, (outputs, published), output_slot)?;
        Ok(None)
    }

    fn publish_typed_call_results(
        &mut self,
        dst_start: u32,
        (outputs, published): (
            &[rumoca_ir_solve::SolvePureCallOutput],
            PublishedOutputs<'_>,
        ),
        output_slot: StackSlot,
    ) -> Result<(), CompileError> {
        let mut output_cell = 0usize;
        let mut published_cell = 0usize;
        for (index, output) in outputs.iter().enumerate() {
            let width = output.value_type().scalar_count() as usize;
            let publishes = match published {
                PublishedOutputs::All => true,
                PublishedOutputs::Predicates(predicates) => predicates.contains(&index),
            };
            if publishes {
                self.load_typed_call_output(
                    output,
                    (output_slot, output_cell),
                    checked_reg_offset(dst_start, published_cell, "typed pure-call output")?,
                )?;
                published_cell += width;
            }
            output_cell += width;
        }
        Ok(())
    }

    /// Load one output's cells, starting at `first_cell`, into registers from `dst`.
    fn load_typed_call_output(
        &mut self,
        output: &rumoca_ir_solve::SolvePureCallOutput,
        (output_slot, first_cell): (StackSlot, usize),
        dst: u32,
    ) -> Result<(), CompileError> {
        if self.copy_taped_real_cells(
            dst,
            output.value_type(),
            (output_slot, first_cell),
            output_ranges::TypedRangeDirection::Output,
        )? {
            return Ok(());
        }
        for offset in 0..output.value_type().scalar_count() as usize {
            let value = scratch::stack_load(
                self.fb,
                typed_cell_type(output.value_type().element_type()),
                output_slot,
                stack_element_byte_offset(first_cell + offset, "typed pure-call output")?,
            );
            let value = decode_typed_cell(self.fb, output.value_type().element_type(), value);
            self.insert(
                checked_reg_offset(dst, offset, "typed pure-call output")?,
                value,
            )?;
        }
        Ok(())
    }

    fn lower_function_conditional(
        &mut self,
        dst_start: u32,
        capture_start: u32,
        program: &Arc<rumoca_ir_solve::FunctionConditionalProgram>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if let Some(owner) = program.owner
            && let Some(result_slot) = self.conditional_results.get(&owner).copied()
        {
            self.load_function_conditional_results(dst_start, result_slot, program.result_count)?;
            return Ok(None);
        }
        let result_slot = if let Some(owner) = program.owner {
            let function = self
                .conditional_functions
                .owned
                .get(&owner)
                .copied()
                .ok_or_else(|| {
                    CompileError::Backend(format!(
                        "function-conditional owner {} was not precompiled",
                        owner.get()
                    ))
                })?;
            self.call_function_conditional(function, capture_start, program)?
        } else if let Some(&function) = self
            .conditional_functions
            .outlined
            .get(&(self.source_operation as usize, self.v_ptr.is_some()))
        {
            self.call_function_conditional(function, capture_start, program)?
        } else {
            self.lower_function_conditional_inline(capture_start, program)?
        };
        if let Some(owner) = program.owner {
            self.conditional_results.insert(owner, result_slot);
        }
        self.load_function_conditional_results(dst_start, result_slot, program.result_count)?;
        Ok(None)
    }

    fn lower_function_conditional_inline(
        &mut self,
        capture_start: u32,
        program: &rumoca_ir_solve::FunctionConditionalProgram,
    ) -> Result<StackSlot, CompileError> {
        let result_bytes = program
            .result_count
            .checked_mul(std::mem::size_of::<f64>())
            .and_then(|bytes| u32::try_from(bytes).ok())
            .ok_or_else(|| {
                CompileError::Backend(
                    "function-conditional result storage size overflow".to_string(),
                )
            })?;
        let result_slot = scratch::create_slot(self.fb, result_bytes)?;
        let continuation = self.fb.create_block();
        for arm in &program.arms {
            let condition = self.lower_function_conditional_condition(
                &arm.condition,
                capture_start,
                program.capture_count,
            )?;
            let selected = self.fb.create_block();
            let next = self.fb.create_block();
            let zero = self.fb.ins().f64const(0.0);
            let condition = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
            self.fb.ins().brif(condition, selected, &[], next, &[]);

            self.fb.switch_to_block(selected);
            self.fb.seal_block(selected);
            let values = self.lower_function_conditional_region(
                &arm.result,
                capture_start,
                program.capture_count,
            )?;
            self.store_function_conditional_results(result_slot, &values, program.result_count)?;
            self.fb.ins().jump(continuation, &[]);

            self.fb.switch_to_block(next);
            self.fb.seal_block(next);
        }
        let fallback = self.lower_function_conditional_region(
            &program.fallback,
            capture_start,
            program.capture_count,
        )?;
        self.store_function_conditional_results(result_slot, &fallback, program.result_count)?;
        self.fb.ins().jump(continuation, &[]);

        self.fb.switch_to_block(continuation);
        self.fb.seal_block(continuation);
        Ok(result_slot)
    }

    fn call_function_conditional(
        &mut self,
        function: FuncId,
        capture_start: u32,
        program: &rumoca_ir_solve::FunctionConditionalProgram,
    ) -> Result<StackSlot, CompileError> {
        let captures_ptr = if let Some(registers) = self.backing_regs_ptr {
            let offset = i64::from(register_byte_offset(capture_start)?);
            self.fb.ins().iadd_imm(registers, offset)
        } else {
            let capture_bytes = program
                .capture_count
                .max(1)
                .checked_mul(std::mem::size_of::<f64>())
                .and_then(|bytes| u32::try_from(bytes).ok())
                .ok_or_else(|| {
                    CompileError::Backend(
                        "function-conditional capture storage size overflow".to_string(),
                    )
                })?;
            let captures = scratch::create_slot(self.fb, capture_bytes)?;
            for offset in 0..program.capture_count {
                let value = self.lookup(checked_reg_offset(
                    capture_start,
                    offset,
                    "function conditional capture",
                )?)?;
                scratch::stack_store(
                    self.fb,
                    value,
                    captures,
                    stack_element_byte_offset(offset, "function-conditional capture")?,
                );
            }
            scratch::stack_addr(self.fb, types::I64, captures, 0)
        };
        let result_bytes = program
            .result_count
            .checked_mul(std::mem::size_of::<f64>())
            .and_then(|bytes| u32::try_from(bytes).ok())
            .ok_or_else(|| {
                CompileError::Backend(
                    "function-conditional result storage size overflow".to_string(),
                )
            })?;
        let results = scratch::create_slot(self.fb, result_bytes)?;
        let results_ptr = scratch::stack_addr(self.fb, types::I64, results, 0);
        let function = declare_far_call_in_func(self.module, function, self.fb.func);
        let mut arguments = vec![self.y_ptr, self.p_ptr, self.t_value];
        if let Some(seed) = self.v_ptr {
            arguments.push(seed);
        }
        arguments.extend([captures_ptr, results_ptr]);
        arguments.push(scratch::parameter(self.fb));
        let call = self.fb.ins().call(function, &arguments);
        let status = self.fb.inst_results(call)[0];
        status::propagate(self.fb, status);
        Ok(results)
    }

    fn load_function_conditional_results(
        &mut self,
        dst_start: u32,
        result_slot: StackSlot,
        result_count: usize,
    ) -> Result<(), CompileError> {
        if let Some(registers) = self.backing_regs_ptr {
            let source = scratch::stack_addr(self.fb, types::I64, result_slot, 0);
            let destination_offset = i64::from(register_byte_offset(dst_start)?);
            let destination = self.fb.ins().iadd_imm(registers, destination_offset);
            return self.copy_pointer_range(source, destination, result_count);
        }
        for offset in 0..result_count {
            let value = scratch::stack_load(
                self.fb,
                types::F64,
                result_slot,
                stack_element_byte_offset(offset, "function-conditional result")?,
            );
            self.insert(
                checked_reg_offset(dst_start, offset, "function conditional destination")?,
                value,
            )?;
        }
        Ok(())
    }

    fn lower_function_conditional_region(
        &mut self,
        region: &[LinearOp],
        capture_start: u32,
        capture_count: usize,
    ) -> Result<Vec<LoweredConditionalOutput>, CompileError> {
        // Place parent-register loads in this region's native block.  Loading
        // the union before the first condition would make all branch captures
        // eager and defeats the checked conditional's lazy semantics.
        let captures =
            self.load_function_conditional_captures(region, capture_start, capture_count)?;
        let mut registers = HashMap::new();
        // Conditional regions own an isolated register namespace.  A parent
        // row tape is sized only for the parent's registers, so reusing it for
        // region-local registers can write beyond the stack slot.  Allocate a
        // region tape only when this exact region's final lowering needs one.
        let pointer_type = self.module.target_config().pointer_type();
        let backing_regs_ptr = create_row_register_tape(self.fb, pointer_type, region)?;
        let mut nested = RowLowerCtx {
            fb: self.fb,
            module: self.module,
            math: self.math,
            regs: &mut registers,
            y_ptr: self.y_ptr,
            p_ptr: self.p_ptr,
            t_value: self.t_value,
            v_ptr: self.v_ptr,
            backing_regs_ptr,
            flags: self.flags,
            loaded_y: None,
            loaded_p: None,
            fold_carried: self.fold_carried,
            fold_indices: self.fold_indices,
            fold_index_constants: self.fold_index_constants,
            fold_captures: self.fold_captures,
            fold_captures_ptr: self.fold_captures_ptr,
            conditional_captures: Some(&captures),
            conditional_captures_ptr: self.conditional_captures_ptr,
            fold_functions: self.fold_functions,
            conditional_functions: self.conditional_functions,
            pure_call_functions: self.pure_call_functions,
            // Conditional regions own isolated register namespaces, so their
            // register-number call keys cannot reuse parent-row results.
            source_operation: std::ptr::null(),
            pure_call_results: HashMap::new(),
            nested_fold_results: HashMap::new(),
            conditional_results: self.conditional_results.clone(),
            fold_carried_versions: self.fold_carried_versions.clone(),
            known_constants: HashMap::new(),
        };
        nested.lower_conditional_region_outputs(region)
    }

    fn load_function_conditional_captures(
        &mut self,
        region: &[LinearOp],
        capture_start: u32,
        capture_count: usize,
    ) -> Result<HashMap<usize, cranelift_codegen::ir::Value>, CompileError> {
        let mut captures = HashMap::new();
        for operation in region {
            let Some((start, count)) = conditional_capture_range(operation) else {
                continue;
            };
            let end = start
                .checked_add(count)
                .filter(|end| *end <= capture_count)
                .ok_or_else(|| {
                    CompileError::Backend(
                        "function-conditional capture range exceeds checked ABI".to_string(),
                    )
                })?;
            self.load_function_conditional_capture_range(&mut captures, capture_start, start..end)?;
        }
        Ok(captures)
    }

    fn load_function_conditional_capture_range(
        &mut self,
        captures: &mut HashMap<usize, cranelift_codegen::ir::Value>,
        capture_start: u32,
        range: std::ops::Range<usize>,
    ) -> Result<(), CompileError> {
        for index in range {
            if captures.contains_key(&index) {
                continue;
            }
            let value = self.load_function_conditional_capture(capture_start, index)?;
            captures.insert(index, value);
        }
        Ok(())
    }

    fn load_function_conditional_capture(
        &mut self,
        capture_start: u32,
        index: usize,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        if let Some(pointer) = self.conditional_captures_ptr {
            return load_f64(self.fb, self.flags, pointer, index);
        }
        let register = checked_reg_offset(capture_start, index, "function conditional capture")?;
        self.lookup(register)
    }

    fn lower_conditional_region_outputs(
        &mut self,
        region: &[LinearOp],
    ) -> Result<Vec<LoweredConditionalOutput>, CompileError> {
        let mut outputs = Vec::new();
        for operation in region {
            self.source_operation = operation as *const _;
            self.lower_conditional_region_output(operation.clone(), &mut outputs)?;
        }
        Ok(outputs)
    }

    fn lower_conditional_region_output(
        &mut self,
        operation: LinearOp,
        outputs: &mut Vec<LoweredConditionalOutput>,
    ) -> Result<(), CompileError> {
        let LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } = operation
        else {
            if let Some(value) = self.lower_op(operation)? {
                outputs.push(LoweredConditionalOutput::Value(value));
            }
            return Ok(());
        };
        if let Some(pointer) = self.backing_regs_ptr {
            outputs.push(LoweredConditionalOutput::TapeRange {
                pointer,
                start,
                count,
                stride,
            });
        } else {
            outputs.extend(
                self.lower_output_range(start, count, stride)?
                    .into_iter()
                    .map(LoweredConditionalOutput::Value),
            );
        }
        Ok(())
    }

    fn lower_function_conditional_condition(
        &mut self,
        region: &[LinearOp],
        capture_start: u32,
        capture_count: usize,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let outputs =
            self.lower_function_conditional_region(region, capture_start, capture_count)?;
        let [output] = outputs.as_slice() else {
            return Err(CompileError::Backend(
                "function-conditional condition output count mismatch".to_string(),
            ));
        };
        match *output {
            LoweredConditionalOutput::Value(value) => Ok(value),
            LoweredConditionalOutput::TapeRange {
                pointer,
                start,
                count: 1,
                ..
            } => Ok(self.fb.ins().load(
                types::F64,
                self.flags,
                pointer,
                register_byte_offset(start)?,
            )),
            LoweredConditionalOutput::TapeRange { .. } => Err(CompileError::Backend(
                "function-conditional condition range is not scalar".to_string(),
            )),
        }
    }

    fn store_function_conditional_results(
        &mut self,
        result_slot: StackSlot,
        values: &[LoweredConditionalOutput],
        expected: usize,
    ) -> Result<(), CompileError> {
        let actual = values.iter().try_fold(0usize, |count, value| {
            count.checked_add(match value {
                LoweredConditionalOutput::Value(_) => 1,
                LoweredConditionalOutput::TapeRange { count, .. } => *count,
            })
        });
        if actual != Some(expected) {
            return Err(CompileError::Backend(
                "function-conditional result output count mismatch".to_string(),
            ));
        }
        let mut output = 0usize;
        for value in values {
            output = self.store_function_conditional_output(result_slot, value, output)?;
        }
        Ok(())
    }

    fn store_function_conditional_output(
        &mut self,
        result_slot: StackSlot,
        value: &LoweredConditionalOutput,
        mut output: usize,
    ) -> Result<usize, CompileError> {
        match *value {
            LoweredConditionalOutput::Value(value) => {
                scratch::stack_store(
                    self.fb,
                    value,
                    result_slot,
                    stack_element_byte_offset(output, "function-conditional result")?,
                );
                output += 1;
            }
            LoweredConditionalOutput::TapeRange {
                pointer,
                start,
                count,
                stride: 1,
            } => {
                let source_offset = i64::from(register_byte_offset(start)?);
                let source = self.fb.ins().iadd_imm(pointer, source_offset);
                let destination = scratch::stack_addr(
                    self.fb,
                    types::I64,
                    result_slot,
                    stack_element_byte_offset(output, "function-conditional result")?,
                );
                self.copy_pointer_range(source, destination, count)?;
                output += count;
            }
            LoweredConditionalOutput::TapeRange {
                pointer,
                start,
                count,
                stride,
            } => {
                for ordinal in 0..count {
                    let source = checked_strided_register(
                        start,
                        ordinal,
                        stride,
                        "function-conditional output",
                    )?;
                    let value = self.fb.ins().load(
                        types::F64,
                        self.flags,
                        pointer,
                        register_byte_offset(source)?,
                    );
                    scratch::stack_store(
                        self.fb,
                        value,
                        result_slot,
                        stack_element_byte_offset(output, "function-conditional result")?,
                    );
                    output += 1;
                }
            }
        }
        Ok(output)
    }

    fn lower_guarded_function_fold(
        &mut self,
        dst_start: u32,
        initial_start: u32,
        capture_start: u32,
        activation: u32,
        program: &Arc<rumoca_ir_solve::FunctionFoldProgram>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let carried = (0..program.carried_count)
            .map(|offset| {
                checked_reg_offset(initial_start, offset, "guarded function fold initial")
                    .and_then(|register| self.lookup(register))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let captures = (0..program.capture_count)
            .map(|offset| {
                checked_reg_offset(capture_start, offset, "guarded function fold capture")
                    .and_then(|register| self.lookup(register))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let activation = self.lookup(activation)?;
        let carried_bytes = program
            .carried_count
            .checked_mul(std::mem::size_of::<f64>())
            .and_then(|bytes| u32::try_from(bytes).ok())
            .ok_or_else(|| {
                CompileError::Backend(
                    "guarded function-fold carried storage size overflow".to_string(),
                )
            })?;
        let carried_slot = scratch::create_slot(self.fb, carried_bytes)?;
        for (offset, value) in carried.iter().copied().enumerate() {
            scratch::stack_store(
                self.fb,
                value,
                carried_slot,
                stack_element_byte_offset(offset, "guarded function-fold initial")?,
            );
        }

        // The Solve IR retains the activation and tensor fold as first-class
        // objects. This is their final native control-flow boundary: the fold
        // kernel is absent from the inactive execution path, while the shared
        // carried slot makes the inactive result exactly the initial tuple.
        let execute = self.fb.create_block();
        let continuation = self.fb.create_block();
        let zero = self.fb.ins().f64const(0.0);
        let active = self.fb.ins().fcmp(FloatCC::NotEqual, activation, zero);
        self.fb.ins().brif(active, execute, &[], continuation, &[]);

        self.fb.switch_to_block(execute);
        self.fb.seal_block(execute);
        self.call_fold_kernel(program, carried_slot, &captures)?;
        self.fb.ins().jump(continuation, &[]);

        self.fb.switch_to_block(continuation);
        self.fb.seal_block(continuation);
        for offset in 0..program.carried_count {
            let value = scratch::stack_load(
                self.fb,
                types::F64,
                carried_slot,
                stack_element_byte_offset(offset, "guarded function-fold result")?,
            );
            self.insert(
                checked_reg_offset(dst_start, offset, "guarded function fold destination")?,
                value,
            )?;
        }
        Ok(None)
    }

    fn lower_function_fold_on_stack_unrecorded(
        &mut self,
        carried_slot: StackSlot,
        captures: &[cranelift_codegen::ir::Value],
        captures_ptr: Option<cranelift_codegen::ir::Value>,
        program: &rumoca_ir_solve::FunctionFoldProgram,
    ) -> Result<(), CompileError> {
        let count = program.domain.scalar_count().map_err(|error| {
            CompileError::Backend(format!("invalid function-fold domain: {error}"))
        })?;
        let extents = program.domain.extents().map_err(|error| {
            CompileError::Backend(format!("invalid function-fold domain: {error}"))
        })?;
        let strides = program.domain.ordinal_strides().map_err(|error| {
            CompileError::Backend(format!("invalid function-fold domain: {error}"))
        })?;
        // Shape is still compact in Solve IR; this is the final native-code
        // emission boundary.  Tiny static domains are cheaper as straight-line
        // code even when runtime indexing requires a register tape: the tape
        // remains addressable, while we eliminate loop control and integer
        // div/rem from every estimator matrix reduction.
        // A bounded `while` fold keeps its loop: each pass first tests the
        // continuation and exits with the current tuple when it is false.
        if count <= INLINE_FIXED_FOLD_POINT_LIMIT
            && program.update.len() <= 128
            && program.continuation.is_none()
        {
            crate::expansion::path("row-static-fold");
            for ordinal in 0..count {
                let constants = fold_index_constants(&program.domain, &extents, &strides, ordinal);
                let indices = constants
                    .iter()
                    .map(|&coordinate| self.fb.ins().f64const(coordinate))
                    .collect::<Vec<_>>();
                self.lower_function_fold_iteration(
                    carried_slot,
                    captures,
                    captures_ptr,
                    program,
                    &indices,
                    Some(&constants),
                )?;
            }
            return Ok(());
        }
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);

        self.fb.switch_to_block(header);
        let ordinal = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            ordinal,
            i64::try_from(count).map_err(|_| {
                CompileError::Backend("function-fold domain count exceeds i64".to_string())
            })?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);

        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let expansion_loop =
            crate::expansion::loop_scope(count as u64, std::ptr::from_ref(&*self.fb.func) as usize);
        if let Some(continuation) = &program.continuation {
            let predicate = self.lower_fold_continuation(
                carried_slot,
                captures,
                captures_ptr,
                (program.carried_count, &continuation.ops),
            )?;
            let zero = self.fb.ins().f64const(0.0);
            let proceed = self.fb.ins().fcmp(FloatCC::NotEqual, predicate, zero);
            let pass = self.fb.create_block();
            self.fb.ins().brif(proceed, pass, &[], exit, &[]);
            self.fb.switch_to_block(pass);
            self.fb.seal_block(pass);
        }
        let mut indices = Vec::with_capacity(program.domain.binders.len());
        for ((binder, extent), stride) in program.domain.binders.iter().zip(extents).zip(strides) {
            let position = if stride == 1 {
                ordinal
            } else {
                self.fb.ins().udiv_imm(ordinal, stride as i64)
            };
            let position = if extent == 1 {
                self.fb.ins().iconst(types::I64, 0)
            } else {
                self.fb.ins().urem_imm(position, extent as i64)
            };
            let scaled = self.fb.ins().imul_imm(position, binder.step);
            let coordinate = self.fb.ins().iadd_imm(scaled, binder.lower);
            indices.push(self.fb.ins().fcvt_from_sint(types::F64, coordinate));
        }
        self.lower_function_fold_iteration(
            carried_slot,
            captures,
            captures_ptr,
            program,
            &indices,
            None,
        )?;
        let next_ordinal = self.fb.ins().iadd_imm(ordinal, 1);
        self.fb.ins().jump(header, &[next_ordinal.into()]);
        self.fb.seal_block(header);

        drop(expansion_loop);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(())
    }

    /// Evaluate a bounded `while` fold's continuation on the carried tuple.
    fn lower_fold_continuation(
        &mut self,
        carried_slot: StackSlot,
        captures: &[cranelift_codegen::ir::Value],
        captures_ptr: Option<cranelift_codegen::ir::Value>,
        (carried_count, ops): (usize, &[LinearOp]),
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let pointer_type = self.module.target_config().pointer_type();
        let backing_regs_ptr = create_fold_register_tape(self.fb, pointer_type, ops)?;
        let mut continuation_regs = HashMap::new();
        let mut continuation = RowLowerCtx {
            fb: self.fb,
            module: self.module,
            math: self.math,
            regs: &mut continuation_regs,
            y_ptr: self.y_ptr,
            p_ptr: self.p_ptr,
            t_value: self.t_value,
            v_ptr: self.v_ptr,
            backing_regs_ptr,
            flags: self.flags,
            loaded_y: None,
            loaded_p: None,
            fold_carried: Some(carried_slot),
            fold_indices: Some(&[]),
            fold_index_constants: None,
            fold_captures: Some(captures),
            fold_captures_ptr: captures_ptr,
            conditional_captures: self.conditional_captures,
            conditional_captures_ptr: self.conditional_captures_ptr,
            fold_functions: self.fold_functions,
            conditional_functions: self.conditional_functions,
            pure_call_functions: self.pure_call_functions,
            source_operation: std::ptr::null(),
            pure_call_results: HashMap::new(),
            nested_fold_results: HashMap::new(),
            conditional_results: HashMap::new(),
            fold_carried_versions: vec![0; carried_count],
            known_constants: HashMap::new(),
        };
        match continuation.lower_fold_update_body(ops)?.as_slice() {
            [LinearOp::StoreOutput { src }] => continuation.lookup(*src),
            _ => Err(CompileError::Backend(
                "a fold continuation stores exactly one predicate".to_string(),
            )),
        }
    }

    fn lower_function_fold_iteration(
        &mut self,
        carried_slot: StackSlot,
        captures: &[cranelift_codegen::ir::Value],
        captures_ptr: Option<cranelift_codegen::ir::Value>,
        program: &rumoca_ir_solve::FunctionFoldProgram,
        indices: &[cranelift_codegen::ir::Value],
        index_constants: Option<&[f64]>,
    ) -> Result<(), CompileError> {
        let mut update_regs = HashMap::new();
        let mut update = RowLowerCtx {
            fb: self.fb,
            module: self.module,
            math: self.math,
            regs: &mut update_regs,
            y_ptr: self.y_ptr,
            p_ptr: self.p_ptr,
            t_value: self.t_value,
            v_ptr: self.v_ptr,
            backing_regs_ptr: self.backing_regs_ptr,
            flags: self.flags,
            loaded_y: None,
            loaded_p: None,
            fold_carried: Some(carried_slot),
            fold_indices: Some(indices),
            fold_index_constants: index_constants,
            fold_captures: Some(captures),
            fold_captures_ptr: captures_ptr,
            conditional_captures: self.conditional_captures,
            conditional_captures_ptr: self.conditional_captures_ptr,
            fold_functions: self.fold_functions,
            conditional_functions: self.conditional_functions,
            pure_call_functions: self.pure_call_functions,
            source_operation: std::ptr::null(),
            pure_call_results: HashMap::new(),
            nested_fold_results: HashMap::new(),
            conditional_results: HashMap::new(),
            fold_carried_versions: vec![0; program.carried_count],
            known_constants: HashMap::new(),
        };
        let output_ops = update.lower_fold_update_body(&program.update)?;
        let mut output_cursor = 0usize;
        for operation in output_ops {
            let output_start = output_cursor;
            output_cursor = update.lower_fold_output(carried_slot, output_cursor, operation)?;
            for version in &mut update.fold_carried_versions[output_start..output_cursor] {
                *version = version.wrapping_add(1);
            }
        }
        drop(update);
        if output_cursor != program.carried_count {
            return Err(CompileError::Backend(
                "function-fold update output count mismatch".to_string(),
            ));
        }
        Ok(())
    }

    fn lower_fold_update_body(
        &mut self,
        operations: &[LinearOp],
    ) -> Result<Vec<LinearOp>, CompileError> {
        let mut outputs = Vec::new();
        for operation in operations {
            self.source_operation = operation as *const _;
            if is_fold_output(operation) {
                outputs.push(operation.clone());
            } else {
                self.lower_op(operation.clone())?;
            }
        }
        Ok(outputs)
    }

    fn lower_fold_output(
        &mut self,
        carried: StackSlot,
        cursor: usize,
        operation: LinearOp,
    ) -> Result<usize, CompileError> {
        match operation {
            LinearOp::StoreOutput { src } => {
                let value = self.lookup(src)?;
                scratch::stack_store(
                    self.fb,
                    value,
                    carried,
                    stack_element_byte_offset(cursor, "function-fold update")?,
                );
                checked_fold_output_cursor(cursor, 1)
            }
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => {
                let values = self.lower_output_range(start, count, stride)?;
                for (offset, value) in values.into_iter().enumerate() {
                    scratch::stack_store(
                        self.fb,
                        value,
                        carried,
                        stack_element_byte_offset(cursor + offset, "function-fold update")?,
                    );
                }
                checked_fold_output_cursor(cursor, count)
            }
            LinearOp::StoreOutputFoldTensorUpdate {
                source_base,
                source_stride,
                dimensions,
                updates,
                nodes,
                result,
                lanes,
            } => {
                self.lower_fold_tensor_update(
                    carried,
                    cursor,
                    FoldTensorUpdateStore {
                        source_base,
                        source_stride,
                        dimensions: &dimensions,
                        updates: &updates,
                        nodes: &nodes,
                        result,
                        lanes,
                    },
                )?;
                checked_fold_output_cursor(cursor, tensor_output_count(&dimensions, lanes)?)
            }
            LinearOp::StoreOutputFunctionFold {
                initial,
                capture_start,
                program,
                result_base,
                count,
                condition,
                nested_when_true,
            } => {
                let request = NestedFoldOutput {
                    parent_carried: carried,
                    output_base: cursor,
                    initial: &initial,
                    capture_start,
                    program: &program,
                    result_base,
                    result_count: count,
                    condition,
                    nested_when_true,
                };
                self.lower_nested_fold_output(request)?;
                checked_fold_output_cursor(cursor, count)
            }
            _ => unreachable!("fold outputs are filtered before dispatch"),
        }
    }

    fn call_fold_kernel(
        &mut self,
        program: &Arc<rumoca_ir_solve::FunctionFoldProgram>,
        carried: StackSlot,
        captures: &[cranelift_codegen::ir::Value],
    ) -> Result<(), CompileError> {
        let key = Arc::as_ptr(program) as usize;
        let function = self.fold_functions.get(&key).copied().ok_or_else(|| {
            CompileError::Backend(format!(
                "function-fold kernel {key:#x} was not precompiled ({} kernels available)",
                self.fold_functions.len()
            ))
        })?;
        let capture_bytes = captures
            .len()
            .max(1)
            .checked_mul(std::mem::size_of::<f64>())
            .and_then(|bytes| u32::try_from(bytes).ok())
            .ok_or_else(|| CompileError::Backend("fold capture size overflow".to_string()))?;
        let capture_slot = scratch::create_slot(self.fb, capture_bytes)?;
        for (offset, value) in captures.iter().copied().enumerate() {
            scratch::stack_store(
                self.fb,
                value,
                capture_slot,
                stack_element_byte_offset(offset, "fold capture")?,
            );
        }
        let carried_ptr = scratch::stack_addr(self.fb, types::I64, carried, 0);
        let captures_ptr = scratch::stack_addr(self.fb, types::I64, capture_slot, 0);
        let function = declare_far_call_in_func(self.module, function, self.fb.func);
        let mut arguments = vec![self.y_ptr, self.p_ptr, self.t_value];
        if let Some(seed) = self.v_ptr {
            arguments.push(seed);
        }
        arguments.extend([carried_ptr, captures_ptr]);
        arguments.push(scratch::parameter(self.fb));
        let call = self.fb.ins().call(function, &arguments);
        let status = self.fb.inst_results(call)[0];
        status::propagate(self.fb, status);
        Ok(())
    }

    fn lower_nested_fold_output(
        &mut self,
        request: NestedFoldOutput<'_>,
    ) -> Result<(), CompileError> {
        let NestedFoldOutput {
            parent_carried,
            output_base,
            initial,
            capture_start,
            program,
            result_base,
            result_count,
            condition,
            nested_when_true,
        } = request;
        let initial_key = self.nested_fold_initial_key(initial)?;
        let captures = (0..program.capture_count)
            .map(|offset| {
                checked_reg_offset(capture_start, offset, "nested function fold capture")
                    .and_then(|register| self.lookup(register))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let program_key = self
            .fold_functions
            .get(&(Arc::as_ptr(program) as usize))
            .copied()
            .ok_or_else(|| {
                CompileError::Backend("nested function-fold kernel was not precompiled".to_string())
            })?;
        let guard = condition
            .map(|condition| {
                self.lookup(condition)
                    .map(|value| (value, nested_when_true))
            })
            .transpose()?;
        let call_key = NestedFoldCallKey {
            program: program_key,
            initial: initial_key.into_boxed_slice(),
            captures: captures.clone().into_boxed_slice(),
            guard,
        };
        // A Modelica algorithm branch is semantically lazy. Keep the compact
        // nested fold in Solve IR, then introduce control flow only here at the
        // final native-emission boundary so an inactive estimator correction
        // does not execute its Cholesky and covariance kernels.
        let continuation = self.enter_nested_fold_guard(guard);
        let nested_carried =
            self.cached_nested_fold_carried(parent_carried, program, &captures, call_key)?;
        self.copy_stack_range(
            nested_carried,
            result_base,
            parent_carried,
            output_base,
            result_count,
        )?;
        if let Some(continuation) = continuation {
            self.fb.ins().jump(continuation, &[]);
            self.fb.switch_to_block(continuation);
            self.fb.seal_block(continuation);
        }
        Ok(())
    }

    fn nested_fold_initial_key(
        &mut self,
        initial: &[rumoca_ir_solve::FoldInitialSource],
    ) -> Result<Vec<NestedFoldInitialKey>, CompileError> {
        initial
            .iter()
            .map(|source| self.nested_fold_initial_source(source))
            .collect()
    }

    fn nested_fold_initial_source(
        &mut self,
        source: &rumoca_ir_solve::FoldInitialSource,
    ) -> Result<NestedFoldInitialKey, CompileError> {
        match *source {
            rumoca_ir_solve::FoldInitialSource::Registers { start, count } => {
                let values = (0..count)
                    .map(|offset| {
                        checked_reg_offset(start, offset, "nested function fold initial")
                            .and_then(|register| self.lookup(register))
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(NestedFoldInitialKey::Registers(values.into_boxed_slice()))
            }
            rumoca_ir_solve::FoldInitialSource::ParentCarried { base, count } => {
                let end = base.checked_add(count).ok_or_else(|| {
                    CompileError::Backend("nested function-fold initial range overflow".into())
                })?;
                let versions = self
                    .fold_carried_versions
                    .get(base..end)
                    .ok_or_else(|| {
                        CompileError::Backend(
                            "nested function-fold initial range is out of bounds".into(),
                        )
                    })?
                    .to_vec()
                    .into_boxed_slice();
                Ok(NestedFoldInitialKey::ParentCarried {
                    base,
                    count,
                    versions,
                })
            }
        }
    }

    fn enter_nested_fold_guard(
        &mut self,
        guard: Option<(cranelift_codegen::ir::Value, bool)>,
    ) -> Option<cranelift_codegen::ir::Block> {
        let (condition, nested_when_true) = guard?;
        let zero = self.fb.ins().f64const(0.0);
        let condition = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
        let use_nested = if nested_when_true {
            condition
        } else {
            self.fb.ins().icmp_imm(IntCC::Equal, condition, 0)
        };
        let nested = self.fb.create_block();
        let continuation = self.fb.create_block();
        self.fb
            .ins()
            .brif(use_nested, nested, &[], continuation, &[]);
        self.fb.switch_to_block(nested);
        self.fb.seal_block(nested);
        Some(continuation)
    }

    fn cached_nested_fold_carried(
        &mut self,
        parent_carried: StackSlot,
        program: &Arc<rumoca_ir_solve::FunctionFoldProgram>,
        captures: &[cranelift_codegen::ir::Value],
        call_key: NestedFoldCallKey,
    ) -> Result<StackSlot, CompileError> {
        if let Some(cached) = self.nested_fold_results.get(&call_key).copied() {
            return Ok(cached);
        }
        let carried_bytes = checked_f64_stack_bytes(
            program.carried_count,
            "nested function-fold storage size overflow",
        )?;
        let nested_carried = scratch::create_slot(self.fb, carried_bytes)?;
        let count =
            self.initialize_nested_fold_carried(parent_carried, nested_carried, &call_key.initial)?;
        if count != program.carried_count {
            return Err(CompileError::Backend(
                "nested function-fold initial count mismatch".into(),
            ));
        }
        self.execute_nested_fold(program, nested_carried, captures)?;
        self.nested_fold_results.insert(call_key, nested_carried);
        Ok(nested_carried)
    }

    fn initialize_nested_fold_carried(
        &mut self,
        parent: StackSlot,
        nested: StackSlot,
        initial: &[NestedFoldInitialKey],
    ) -> Result<usize, CompileError> {
        let mut destination = 0usize;
        for source in initial {
            let count = self.initialize_nested_fold_source(parent, nested, destination, source)?;
            destination = checked_usize_add(
                destination,
                count,
                "nested function-fold initial count overflow",
            )?;
        }
        Ok(destination)
    }

    fn initialize_nested_fold_source(
        &mut self,
        parent: StackSlot,
        nested: StackSlot,
        destination: usize,
        source: &NestedFoldInitialKey,
    ) -> Result<usize, CompileError> {
        match source {
            NestedFoldInitialKey::Registers(values) => {
                for (offset, value) in values.iter().copied().enumerate() {
                    scratch::stack_store(
                        self.fb,
                        value,
                        nested,
                        stack_element_byte_offset(
                            checked_usize_add(
                                destination,
                                offset,
                                "nested function-fold initial offset overflow",
                            )?,
                            "nested function-fold initial",
                        )?,
                    );
                }
                Ok(values.len())
            }
            NestedFoldInitialKey::ParentCarried { base, count, .. } => {
                self.copy_stack_range(parent, *base, nested, destination, *count)?;
                Ok(*count)
            }
        }
    }

    fn execute_nested_fold(
        &mut self,
        program: &Arc<rumoca_ir_solve::FunctionFoldProgram>,
        carried: StackSlot,
        captures: &[cranelift_codegen::ir::Value],
    ) -> Result<(), CompileError> {
        let point_count = program.domain.scalar_count().map_err(|error| {
            CompileError::Backend(format!("invalid nested function-fold domain: {error}"))
        })?;
        let inline = point_count <= INLINE_FIXED_FOLD_POINT_LIMIT
            && program.carried_count <= 2
            && program.update.len() <= 24
            && self.backing_regs_ptr.is_none();
        if !inline {
            return self.call_fold_kernel(program, carried, captures);
        }
        let capture_bytes =
            checked_f64_stack_bytes(captures.len().max(1), "inline fold capture size overflow")?;
        let capture_slot = scratch::create_slot(self.fb, capture_bytes)?;
        for (offset, value) in captures.iter().copied().enumerate() {
            scratch::stack_store(
                self.fb,
                value,
                capture_slot,
                stack_element_byte_offset(offset, "inline fold capture")?,
            );
        }
        let captures_ptr = scratch::stack_addr(self.fb, types::I64, capture_slot, 0);
        self.lower_function_fold_on_stack(carried, captures, Some(captures_ptr), program)
    }

    fn copy_stack_range(
        &mut self,
        source: StackSlot,
        source_base: usize,
        destination: StackSlot,
        destination_base: usize,
        count: usize,
    ) -> Result<(), CompileError> {
        crate::expansion::moved(
            count as u64,
            "row-stack-loop",
            std::ptr::from_ref(&*self.fb.func) as usize,
        );
        if count == 0 {
            return Ok(());
        }
        let source_base = stack_element_byte_offset(source_base, "stack range source")?;
        let destination_base =
            stack_element_byte_offset(destination_base, "stack range destination")?;
        let count = i64::try_from(count)
            .map_err(|_| CompileError::Backend("stack range count exceeds i64".to_string()))?;
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);

        self.fb.switch_to_block(header);
        let ordinal = self.fb.block_params(header)[0];
        let in_range = self
            .fb
            .ins()
            .icmp_imm(IntCC::UnsignedLessThan, ordinal, count);
        self.fb.ins().brif(in_range, body, &[], exit, &[]);

        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let byte_offset = self
            .fb
            .ins()
            .imul_imm(ordinal, std::mem::size_of::<f64>() as i64);
        let source_address = scratch::stack_addr(self.fb, types::I64, source, source_base);
        let source_address = self.fb.ins().iadd(source_address, byte_offset);
        let value = self
            .fb
            .ins()
            .load(types::F64, self.flags, source_address, 0);
        let destination_address =
            scratch::stack_addr(self.fb, types::I64, destination, destination_base);
        let destination_address = self.fb.ins().iadd(destination_address, byte_offset);
        self.fb
            .ins()
            .store(self.flags, value, destination_address, 0);
        let next = self.fb.ins().iadd_imm(ordinal, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);

        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(())
    }

    fn copy_pointer_to_stack(
        &mut self,
        source: cranelift_codegen::ir::Value,
        destination: StackSlot,
        count: usize,
    ) -> Result<(), CompileError> {
        let destination = scratch::stack_addr(self.fb, types::I64, destination, 0);
        self.copy_pointer_range(source, destination, count)
    }

    fn copy_stack_to_pointer(
        &mut self,
        source: StackSlot,
        destination: cranelift_codegen::ir::Value,
        count: usize,
    ) -> Result<(), CompileError> {
        let source = scratch::stack_addr(self.fb, types::I64, source, 0);
        self.copy_pointer_range(source, destination, count)
    }

    fn copy_pointer_range(
        &mut self,
        source: cranelift_codegen::ir::Value,
        destination: cranelift_codegen::ir::Value,
        count: usize,
    ) -> Result<(), CompileError> {
        crate::expansion::moved(
            count as u64,
            "row-pointer-loop",
            std::ptr::from_ref(&*self.fb.func) as usize,
        );
        if count == 0 {
            return Ok(());
        }
        let count = i64::try_from(count)
            .map_err(|_| CompileError::Backend("pointer range count exceeds i64".to_string()))?;
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let ordinal = self.fb.block_params(header)[0];
        let in_range = self
            .fb
            .ins()
            .icmp_imm(IntCC::UnsignedLessThan, ordinal, count);
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let byte_offset = self
            .fb
            .ins()
            .imul_imm(ordinal, std::mem::size_of::<f64>() as i64);
        let source_address = self.fb.ins().iadd(source, byte_offset);
        let value = self
            .fb
            .ins()
            .load(types::F64, self.flags, source_address, 0);
        let destination_address = self.fb.ins().iadd(destination, byte_offset);
        self.fb
            .ins()
            .store(self.flags, value, destination_address, 0);
        let next = self.fb.ins().iadd_imm(ordinal, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(())
    }

    fn lower_loaded_reg(
        &mut self,
        dst: u32,
        base: cranelift_codegen::ir::Value,
        index: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let value = load_f64(self.fb, self.flags, base, index)?;
        self.insert(dst, value)
    }

    fn lower_loaded_y_reg(
        &mut self,
        dst: u32,
        index: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if let Some(value) = self
            .loaded_y
            .as_deref()
            .and_then(|values| values.get(&index))
            .copied()
        {
            return self.insert(dst, value);
        }
        let value = load_f64(self.fb, self.flags, self.y_ptr, index)?;
        if let Some(values) = self.loaded_y.as_deref_mut() {
            values.insert(index, value);
        }
        self.insert(dst, value)
    }

    fn lower_loaded_p_reg(
        &mut self,
        dst: u32,
        index: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if let Some(value) = self
            .loaded_p
            .as_deref()
            .and_then(|values| values.get(&index))
            .copied()
        {
            return self.insert(dst, value);
        }
        let value = load_f64(self.fb, self.flags, self.p_ptr, index)?;
        if let Some(values) = self.loaded_p.as_deref_mut() {
            values.insert(index, value);
        }
        self.insert(dst, value)
    }

    fn lower_dot_product(
        &mut self,
        dst: u32,
        lhs_start: u32,
        rhs_start: u32,
        count: usize,
        lhs_stride: usize,
        rhs_stride: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let mut terms = checked_vec_with_capacity(count, "dot product schedule terms")?;
        for term in 0..count {
            let lhs = checked_strided_register(lhs_start, term, lhs_stride, "dot lhs")?;
            let rhs = checked_strided_register(rhs_start, term, rhs_stride, "dot rhs")?;
            terms.push((self.lookup(lhs)?, self.lookup(rhs)?));
        }
        let mut value = self.fb.ins().f64const(0.0);
        for (lhs, rhs) in terms {
            let product = self.fb.ins().fmul(lhs, rhs);
            value = self.fb.ins().fadd(value, product);
        }
        self.insert(dst, value)
    }

    // The loop headers, bodies, and exits emitted below are one control flow
    // that cannot be split across functions.
    // SPEC_0021: Exception - one Cranelift block graph emits a whole matrix product.
    #[allow(clippy::too_many_lines)]
    fn lower_matrix_multiply(
        &mut self,
        dst_start: u32,
        lhs_start: u32,
        rhs_start: u32,
        shape: MatrixProductShape,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let MatrixProductShape {
            rows,
            inner,
            columns,
            lanes,
        } = shape;
        let static_work = rows
            .checked_mul(columns)
            .and_then(|outputs| outputs.checked_mul(inner))
            .and_then(|work| work.checked_mul(lanes));
        if self.backing_regs_ptr.is_none()
            || static_work.is_some_and(|work| work <= MAX_STATIC_MATRIX_WORK)
        {
            self.lower_static_matrix_multiply(StaticMatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes,
            })?;
            return Ok(None);
        }
        let regs_ptr = self.backing_regs_ptr.expect("checked above");

        let output_count = rows.checked_mul(columns).ok_or_else(|| {
            CompileError::Backend("matrix multiply output extent overflow".to_string())
        })?;
        let outer_header = self.fb.create_block();
        let outer_body = self.fb.create_block();
        let outer_exit = self.fb.create_block();
        let term_header = self.fb.create_block();
        let term_body = self.fb.create_block();
        let term_exit = self.fb.create_block();
        self.fb.append_block_param(outer_header, types::I64);
        self.fb.append_block_param(term_header, types::I64);
        self.fb.append_block_param(term_header, types::F64);
        self.fb.append_block_param(term_header, types::F64);

        let zero_index = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(outer_header, &[zero_index.into()]);
        self.fb.switch_to_block(outer_header);
        let output = self.fb.block_params(outer_header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            output,
            i64::try_from(output_count).map_err(|_| {
                CompileError::Backend("matrix multiply output count exceeds i64".to_string())
            })?,
        );
        self.fb
            .ins()
            .brif(in_range, outer_body, &[], outer_exit, &[]);

        self.fb.switch_to_block(outer_body);
        self.fb.seal_block(outer_body);
        let row = self.fb.ins().udiv_imm(output, columns as i64);
        let column = self.fb.ins().urem_imm(output, columns as i64);
        let term_shape = (inner, columns, lanes);
        let operands = (regs_ptr, lhs_start, rhs_start);
        // The first term is its own sum: k = 0 is formed here and the loop
        // adds k = 1.. in order. An empty dot enters at k = 0 from +0.0.
        let zero = self.fb.ins().f64const(0.0);
        let (first_term, first_re, first_du) = if inner == 0 {
            (zero_index, zero, zero)
        } else {
            let (re, du) = self.matrix_loop_term(operands, (row, column, zero_index), term_shape);
            let one = self.fb.ins().iconst(types::I64, 1);
            (one, re, du.unwrap_or(zero))
        };
        self.fb.ins().jump(
            term_header,
            &[first_term.into(), first_re.into(), first_du.into()],
        );

        self.fb.switch_to_block(term_header);
        let term = self.fb.block_params(term_header)[0];
        let accumulated_re = self.fb.block_params(term_header)[1];
        let accumulated_du = self.fb.block_params(term_header)[2];
        let term_in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            term,
            i64::try_from(inner).map_err(|_| {
                CompileError::Backend("matrix multiply inner extent exceeds i64".to_string())
            })?,
        );
        self.fb
            .ins()
            .brif(term_in_range, term_body, &[], term_exit, &[]);

        self.fb.switch_to_block(term_body);
        self.fb.seal_block(term_body);
        let (product, tangent) = self.matrix_loop_term(operands, (row, column, term), term_shape);
        let next_re = self.fb.ins().fadd(accumulated_re, product);
        let next_du = match tangent {
            Some(tangent) => self.fb.ins().fadd(accumulated_du, tangent),
            None => accumulated_du,
        };
        let next_term = self.fb.ins().iadd_imm(term, 1);
        self.fb.ins().jump(
            term_header,
            &[next_term.into(), next_re.into(), next_du.into()],
        );
        self.fb.seal_block(term_header);

        self.fb.switch_to_block(term_exit);
        self.fb.seal_block(term_exit);
        let output_element = self.fb.ins().imul_imm(output, lanes as i64);
        let output_register = self.fb.ins().iadd_imm(output_element, i64::from(dst_start));
        let output_offset = self.fb.ins().imul_imm(output_register, 8);
        let output_address = self.fb.ins().iadd(regs_ptr, output_offset);
        self.fb
            .ins()
            .store(self.flags, accumulated_re, output_address, 0);
        if lanes == 2 {
            self.fb
                .ins()
                .store(self.flags, accumulated_du, output_address, 8);
        }
        let next_output = self.fb.ins().iadd_imm(output, 1);
        self.fb.ins().jump(outer_header, &[next_output.into()]);
        self.fb.seal_block(outer_header);

        self.fb.switch_to_block(outer_exit);
        self.fb.seal_block(outer_exit);
        Ok(None)
    }

    /// The `(row, column, term)` product of a looped matrix product read
    /// through `regs_ptr`, and its tangent `du_l·r + l·du_r` for two lanes.
    fn matrix_loop_term(
        &mut self,
        (regs_ptr, lhs_start, rhs_start): (cranelift_codegen::ir::Value, u32, u32),
        (row, column, term): (
            cranelift_codegen::ir::Value,
            cranelift_codegen::ir::Value,
            cranelift_codegen::ir::Value,
        ),
        (inner, columns, lanes): (usize, usize, usize),
    ) -> (
        cranelift_codegen::ir::Value,
        Option<cranelift_codegen::ir::Value>,
    ) {
        let lhs_element = self.fb.ins().imul_imm(row, inner as i64);
        let lhs_element = self.fb.ins().iadd(lhs_element, term);
        let lhs_element = self.fb.ins().imul_imm(lhs_element, lanes as i64);
        let rhs_element = self.fb.ins().imul_imm(term, columns as i64);
        let rhs_element = self.fb.ins().iadd(rhs_element, column);
        let rhs_element = self.fb.ins().imul_imm(rhs_element, lanes as i64);
        let lhs_register = self.fb.ins().iadd_imm(lhs_element, i64::from(lhs_start));
        let rhs_register = self.fb.ins().iadd_imm(rhs_element, i64::from(rhs_start));
        let lhs_offset = self.fb.ins().imul_imm(lhs_register, 8);
        let rhs_offset = self.fb.ins().imul_imm(rhs_register, 8);
        let lhs_address = self.fb.ins().iadd(regs_ptr, lhs_offset);
        let rhs_address = self.fb.ins().iadd(regs_ptr, rhs_offset);
        let lhs_re = self.fb.ins().load(types::F64, self.flags, lhs_address, 0);
        let rhs_re = self.fb.ins().load(types::F64, self.flags, rhs_address, 0);
        let product = self.fb.ins().fmul(lhs_re, rhs_re);
        let tangent = (lanes == 2).then(|| {
            let lhs_du = self.fb.ins().load(types::F64, self.flags, lhs_address, 8);
            let rhs_du = self.fb.ins().load(types::F64, self.flags, rhs_address, 8);
            let lhs_term = self.fb.ins().fmul(lhs_du, rhs_re);
            let rhs_term = self.fb.ins().fmul(lhs_re, rhs_du);
            self.fb.ins().fadd(lhs_term, rhs_term)
        });
        (product, tangent)
    }

    fn lower_static_matrix_multiply(
        &mut self,
        request: StaticMatrixMultiply,
    ) -> Result<(), CompileError> {
        for row in 0..request.rows {
            for column in 0..request.columns {
                self.lower_static_matrix_output(StaticMatrixOutput {
                    dst_start: request.dst_start,
                    lhs_start: request.lhs_start,
                    rhs_start: request.rhs_start,
                    row,
                    column,
                    inner: request.inner,
                    columns: request.columns,
                    lanes: request.lanes,
                })?;
            }
        }
        Ok(())
    }

    fn lower_static_matrix_output(
        &mut self,
        request: StaticMatrixOutput,
    ) -> Result<(), CompileError> {
        let StaticMatrixOutput {
            dst_start,
            lhs_start,
            rhs_start,
            row,
            column,
            inner,
            columns,
            lanes,
        } = request;
        let output = (row * columns + column) * lanes;
        // The first term is its own sum; an empty dot is +0.0.
        let mut re = None;
        let mut du = None;
        for term in 0..inner {
            let lhs = (row * inner + term) * lanes;
            let rhs = (term * columns + column) * lanes;
            let lhs_re = self.lookup(checked_reg_offset(lhs_start, lhs, "matrix multiply lhs")?)?;
            let rhs_re = self.lookup(checked_reg_offset(rhs_start, rhs, "matrix multiply rhs")?)?;
            let product = self.fb.ins().fmul(lhs_re, rhs_re);
            re = Some(match re {
                Some(sum) => self.fb.ins().fadd(sum, product),
                None => product,
            });
            if lanes == 2 {
                let lhs_du = self.lookup(checked_reg_offset(
                    lhs_start,
                    lhs + 1,
                    "matrix multiply lhs tangent",
                )?)?;
                let rhs_du = self.lookup(checked_reg_offset(
                    rhs_start,
                    rhs + 1,
                    "matrix multiply rhs tangent",
                )?)?;
                let lhs_term = self.fb.ins().fmul(lhs_du, rhs_re);
                let rhs_term = self.fb.ins().fmul(lhs_re, rhs_du);
                let tangent = self.fb.ins().fadd(lhs_term, rhs_term);
                du = Some(match du {
                    Some(sum) => self.fb.ins().fadd(sum, tangent),
                    None => tangent,
                });
            }
        }
        let re = match re {
            Some(re) => re,
            None => self.fb.ins().f64const(0.0),
        };
        self.insert(
            checked_reg_offset(dst_start, output, "matrix multiply output")?,
            re,
        )?;
        if lanes == 2 {
            let du = match du {
                Some(du) => du,
                None => self.fb.ins().f64const(0.0),
            };
            self.insert(
                checked_reg_offset(dst_start, output + 1, "matrix multiply output tangent")?,
                du,
            )?;
        }
        Ok(())
    }

    fn lower_tensor_binary(
        &mut self,
        request: TensorBinaryRequest,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let TensorBinaryRequest {
            dst_start,
            op,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
        } = request;
        let Some(regs_ptr) = self.backing_regs_ptr else {
            self.lower_static_tensor_binary(request)?;
            return Ok(None);
        };

        let lhs_step = i64::try_from(lhs_stride.saturating_mul(lanes)).map_err(|_| {
            CompileError::Backend("tensor binary lhs stride exceeds i64".to_string())
        })?;
        let rhs_step = i64::try_from(rhs_stride.saturating_mul(lanes)).map_err(|_| {
            CompileError::Backend("tensor binary rhs stride exceeds i64".to_string())
        })?;
        let dst_step = i64::try_from(lanes).map_err(|_| {
            CompileError::Backend("tensor binary lane count exceeds i64".to_string())
        })?;
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count).map_err(|_| {
                CompileError::Backend("tensor binary extent exceeds i64".to_string())
            })?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);

        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let register_address = |fb: &mut FunctionBuilder<'_>, start: u32, step: i64| {
            let register = fb.ins().imul_imm(element, step);
            let register = fb.ins().iadd_imm(register, i64::from(start));
            let offset = fb.ins().imul_imm(register, 8);
            fb.ins().iadd(regs_ptr, offset)
        };
        let lhs_address = register_address(self.fb, lhs_start, lhs_step);
        let rhs_address = register_address(self.fb, rhs_start, rhs_step);
        let dst_address = register_address(self.fb, dst_start, dst_step);
        let lhs_re = self.fb.ins().load(types::F64, self.flags, lhs_address, 0);
        let rhs_re = self.fb.ins().load(types::F64, self.flags, rhs_address, 0);
        let primal =
            emit_tensor_binary_primal(self.fb, self.module, self.math, op, lhs_re, rhs_re, lanes)?;
        self.fb.ins().store(self.flags, primal, dst_address, 0);
        if lanes == 2 {
            let lhs_du = self.fb.ins().load(types::F64, self.flags, lhs_address, 8);
            let rhs_du = self.fb.ins().load(types::F64, self.flags, rhs_address, 8);
            let tangent = emit_tensor_binary_tangent(self.fb, op, lhs_re, lhs_du, rhs_re, rhs_du)?;
            self.fb.ins().store(self.flags, tangent, dst_address, 8);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn lower_static_tensor_binary(
        &mut self,
        request: TensorBinaryRequest,
    ) -> Result<(), CompileError> {
        for element in 0..request.count {
            let lhs = checked_reg_offset(
                request.lhs_start,
                element
                    .saturating_mul(request.lhs_stride)
                    .saturating_mul(request.lanes),
                "tensor binary lhs",
            )?;
            let rhs = checked_reg_offset(
                request.rhs_start,
                element
                    .saturating_mul(request.rhs_stride)
                    .saturating_mul(request.lanes),
                "tensor binary rhs",
            )?;
            let dst = checked_reg_offset(
                request.dst_start,
                element.saturating_mul(request.lanes),
                "tensor binary output",
            )?;
            let lhs_re = self.lookup(lhs)?;
            let rhs_re = self.lookup(rhs)?;
            let primal = emit_tensor_binary_primal(
                self.fb,
                self.module,
                self.math,
                request.op,
                lhs_re,
                rhs_re,
                request.lanes,
            )?;
            self.insert(dst, primal)?;
            if request.lanes == 2 {
                let lhs_du = self.lookup(lhs + 1)?;
                let rhs_du = self.lookup(rhs + 1)?;
                let tangent = emit_tensor_binary_tangent(
                    self.fb, request.op, lhs_re, lhs_du, rhs_re, rhs_du,
                )?;
                self.insert(dst + 1, tangent)?;
            }
        }
        Ok(())
    }

    /// One loop over the elements of an elementwise literal power, or one
    /// unrolled element each on direct registers. Each element runs the plan
    /// on two live values: the `TensorBinary` division and products of its
    /// steps, so the code size is the plan's, independent of the extent.
    fn lower_tensor_integer_power(
        &mut self,
        dst_start: u32,
        src_start: u32,
        count: usize,
        power: IntegerPower,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if !(1..=2).contains(&lanes) {
            return Err(CompileError::Backend(format!(
                "tensor integer power with {lanes} lanes is outside the primal and dual layouts"
            )));
        }
        let Some(regs_ptr) = self.backing_regs_ptr else {
            for element in 0..count {
                self.lower_static_integer_power_element(
                    (dst_start, src_start),
                    element.saturating_mul(lanes),
                    power,
                    lanes,
                )?;
            }
            return Ok(None);
        };
        let step = i64::try_from(lanes).map_err(|_| {
            CompileError::Backend("tensor integer power lane count exceeds i64".to_string())
        })?;
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count).map_err(|_| {
                CompileError::Backend("tensor integer power extent exceeds i64".to_string())
            })?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);

        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let register_address = |fb: &mut FunctionBuilder<'_>, start: u32| {
            let register = fb.ins().imul_imm(element, step);
            let register = fb.ins().iadd_imm(register, i64::from(start));
            let offset = fb.ins().imul_imm(register, 8);
            fb.ins().iadd(regs_ptr, offset)
        };
        let source_address = register_address(self.fb, src_start);
        let dst_address = register_address(self.fb, dst_start);
        let primal = self
            .fb
            .ins()
            .load(types::F64, self.flags, source_address, 0);
        let tangent = if lanes == 2 {
            Some(
                self.fb
                    .ins()
                    .load(types::F64, self.flags, source_address, 8),
            )
        } else {
            None
        };
        let (re, du) = emit_integer_power_element(
            self.fb,
            self.module,
            self.math,
            power,
            (primal, tangent),
            lanes,
        )?;
        self.fb.ins().store(self.flags, re, dst_address, 0);
        if let Some(du) = du {
            self.fb.ins().store(self.flags, du, dst_address, 8);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    /// One element of an elementwise literal power on direct registers.
    fn lower_static_integer_power_element(
        &mut self,
        (dst_start, src_start): (u32, u32),
        offset: usize,
        power: IntegerPower,
        lanes: usize,
    ) -> Result<(), CompileError> {
        let source = checked_reg_offset(src_start, offset, "tensor integer power source")?;
        let dst = checked_reg_offset(dst_start, offset, "tensor integer power output")?;
        let primal = self.lookup(source)?;
        let tangent = match lanes {
            2 => Some(self.lookup(source + 1)?),
            _ => None,
        };
        let (re, du) = emit_integer_power_element(
            self.fb,
            self.module,
            self.math,
            power,
            (primal, tangent),
            lanes,
        )?;
        self.insert(dst, re)?;
        match du {
            Some(du) => self.insert(dst + 1, du).map(|_| ()),
            None => Ok(()),
        }
    }

    fn lower_tensor_cross(
        &mut self,
        dst_start: u32,
        lhs_start: u32,
        rhs_start: u32,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let count = 3usize
            .checked_mul(lanes)
            .ok_or_else(|| CompileError::Backend("tensor cross width overflow".into()))?;
        let mut lhs = Vec::with_capacity(count);
        let mut rhs = Vec::with_capacity(count);
        for offset in 0..count {
            let lhs_reg = checked_reg_offset(lhs_start, offset, "tensor cross lhs")?;
            let rhs_reg = checked_reg_offset(rhs_start, offset, "tensor cross rhs")?;
            if let Some(regs_ptr) = self.backing_regs_ptr {
                let lhs_address = self.fb.ins().iadd_imm(regs_ptr, i64::from(lhs_reg) * 8);
                let rhs_address = self.fb.ins().iadd_imm(regs_ptr, i64::from(rhs_reg) * 8);
                lhs.push(self.fb.ins().load(types::F64, self.flags, lhs_address, 0));
                rhs.push(self.fb.ins().load(types::F64, self.flags, rhs_address, 0));
            } else {
                lhs.push(self.lookup(lhs_reg)?);
                rhs.push(self.lookup(rhs_reg)?);
            }
        }
        for (component, (first, second)) in
            [(1usize, 2usize), (2, 0), (0, 1)].into_iter().enumerate()
        {
            self.lower_tensor_cross_component(TensorCrossComponent {
                dst_start,
                lhs: &lhs,
                rhs: &rhs,
                component,
                first,
                second,
                lanes,
            })?;
        }
        Ok(None)
    }

    fn lower_tensor_cross_component(
        &mut self,
        request: TensorCrossComponent<'_>,
    ) -> Result<(), CompileError> {
        let TensorCrossComponent {
            dst_start,
            lhs,
            rhs,
            component,
            first,
            second,
            lanes,
        } = request;
        let first = first * lanes;
        let second = second * lanes;
        let positive = self.fb.ins().fmul(lhs[first], rhs[second]);
        let negative = self.fb.ins().fmul(lhs[second], rhs[first]);
        let primal = self.fb.ins().fsub(positive, negative);
        let dst = checked_reg_offset(dst_start, component * lanes, "tensor cross destination")?;
        self.store_tensor_cross_value(dst, primal)?;
        if lanes == 2 {
            let first_lhs = self.fb.ins().fmul(lhs[first + 1], rhs[second]);
            let first_rhs = self.fb.ins().fmul(lhs[first], rhs[second + 1]);
            let second_lhs = self.fb.ins().fmul(lhs[second + 1], rhs[first]);
            let second_rhs = self.fb.ins().fmul(lhs[second], rhs[first + 1]);
            let positive = self.fb.ins().fadd(first_lhs, first_rhs);
            let partial = self.fb.ins().fsub(positive, second_lhs);
            let tangent = self.fb.ins().fsub(partial, second_rhs);
            self.store_tensor_cross_value(dst + 1, tangent)?;
        }
        Ok(())
    }

    fn store_tensor_cross_value(
        &mut self,
        dst: u32,
        value: cranelift_codegen::ir::Value,
    ) -> Result<(), CompileError> {
        if let Some(regs_ptr) = self.backing_regs_ptr {
            let address = self.fb.ins().iadd_imm(regs_ptr, i64::from(dst) * 8);
            self.fb.ins().store(self.flags, value, address, 0);
            Ok(())
        } else {
            self.insert(dst, value).map(|_| ())
        }
    }

    fn lower_tensor_transpose(
        &mut self,
        dst_start: u32,
        src_start: u32,
        rows: usize,
        columns: usize,
        element_width: usize,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let count = rows
            .checked_mul(columns)
            .ok_or_else(|| CompileError::Backend("tensor transpose extent overflow".into()))?;
        let value_width = element_width
            .checked_mul(lanes)
            .ok_or_else(|| CompileError::Backend("tensor transpose value width overflow".into()))?;
        let Some(regs_ptr) = self.backing_regs_ptr else {
            self.lower_static_tensor_transpose(dst_start, src_start, rows, columns, value_width)?;
            return Ok(None);
        };
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let output = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            output,
            i64::try_from(count)
                .map_err(|_| CompileError::Backend("tensor transpose extent exceeds i64".into()))?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let row = self.fb.ins().udiv_imm(output, columns as i64);
        let column = self.fb.ins().urem_imm(output, columns as i64);
        let source = self.fb.ins().imul_imm(column, rows as i64);
        let source = self.fb.ins().iadd(source, row);
        let source = self.fb.ins().imul_imm(source, value_width as i64);
        let destination = self.fb.ins().imul_imm(output, value_width as i64);
        let source = self.fb.ins().iadd_imm(source, i64::from(src_start));
        let destination = self.fb.ins().iadd_imm(destination, i64::from(dst_start));
        let source_offset = self.fb.ins().imul_imm(source, 8);
        let destination_offset = self.fb.ins().imul_imm(destination, 8);
        let source_address = self.fb.ins().iadd(regs_ptr, source_offset);
        let destination_address = self.fb.ins().iadd(regs_ptr, destination_offset);
        for value in 0..value_width {
            let offset = i32::try_from(value.checked_mul(8).ok_or_else(|| {
                CompileError::Backend("tensor transpose value offset overflow".into())
            })?)
            .map_err(|_| CompileError::Backend("tensor transpose offset exceeds i32".into()))?;
            let value = self
                .fb
                .ins()
                .load(types::F64, self.flags, source_address, offset);
            self.fb
                .ins()
                .store(self.flags, value, destination_address, offset);
        }
        let next = self.fb.ins().iadd_imm(output, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn lower_static_tensor_transpose(
        &mut self,
        dst_start: u32,
        src_start: u32,
        rows: usize,
        columns: usize,
        value_width: usize,
    ) -> Result<(), CompileError> {
        for row in 0..rows {
            for column in 0..columns {
                self.lower_static_tensor_transpose_cell(StaticTransposeCell {
                    dst_start,
                    src_start,
                    rows,
                    columns,
                    value_width,
                    row,
                    column,
                })?;
            }
        }
        Ok(())
    }

    fn lower_static_tensor_transpose_cell(
        &mut self,
        request: StaticTransposeCell,
    ) -> Result<(), CompileError> {
        let StaticTransposeCell {
            dst_start,
            src_start,
            rows,
            columns,
            value_width,
            row,
            column,
        } = request;
        for value in 0..value_width {
            let dst = (row * columns + column) * value_width + value;
            let src = (column * rows + row) * value_width + value;
            let value = self.lookup(checked_reg_offset(
                src_start,
                src,
                "tensor transpose source",
            )?)?;
            self.insert(
                checked_reg_offset(dst_start, dst, "tensor transpose output")?,
                value,
            )?;
        }
        Ok(())
    }

    fn lower_tensor_concatenate(
        &mut self,
        dst_start: u32,
        sources: &[rumoca_ir_solve::TensorConcatenateSource],
        dimensions: &[u32],
        axis: usize,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let inner = dimensions[axis + 1..]
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
            .ok_or_else(|| CompileError::Backend("tensor concatenate inner overflow".into()))?;
        let result_axis = dimensions[axis] as usize;
        let result_block = result_axis
            .checked_mul(inner)
            .ok_or_else(|| CompileError::Backend("tensor concatenate block overflow".into()))?;
        let mut axis_offset = 0usize;
        for source in sources {
            let source_axis = self.lower_tensor_concatenate_source(TensorConcatenateCopy {
                dst_start,
                source,
                axis,
                axis_offset,
                inner,
                result_block,
                lanes,
            })?;
            axis_offset += source_axis;
        }
        Ok(None)
    }

    fn lower_tensor_concatenate_source(
        &mut self,
        request: TensorConcatenateCopy<'_>,
    ) -> Result<usize, CompileError> {
        let TensorConcatenateCopy {
            dst_start,
            source,
            axis,
            axis_offset,
            inner,
            result_block,
            lanes,
        } = request;
        let source_axis = source.dimensions[axis] as usize;
        let source_count = source
            .dimensions
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
            .ok_or_else(|| CompileError::Backend("tensor concatenate source overflow".into()))?;
        let source_block = source_axis.checked_mul(inner).ok_or_else(|| {
            CompileError::Backend("tensor concatenate source block overflow".into())
        })?;
        if self.backing_regs_ptr.is_none() {
            self.lower_static_tensor_concatenate_source(request, source_count, source_block)?;
            return Ok(source_axis);
        }
        let regs_ptr = self.backing_regs_ptr.expect("checked above");
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(source_count).map_err(|_| {
                CompileError::Backend("tensor concatenate source exceeds i64".into())
            })?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let outer = self.fb.ins().udiv_imm(element, source_block as i64);
        let within = self.fb.ins().urem_imm(element, source_block as i64);
        let destination = self.fb.ins().imul_imm(outer, result_block as i64);
        let destination = self.fb.ins().iadd(destination, within);
        let destination = self.fb.ins().iadd_imm(
            destination,
            i64::try_from(axis_offset * inner).map_err(|_| {
                CompileError::Backend("tensor concatenate axis offset exceeds i64".into())
            })?,
        );
        let source_register = self.fb.ins().imul_imm(element, lanes as i64);
        let source_register = self
            .fb
            .ins()
            .iadd_imm(source_register, i64::from(source.start));
        let destination_register = self.fb.ins().imul_imm(destination, lanes as i64);
        let destination_register = self
            .fb
            .ins()
            .iadd_imm(destination_register, i64::from(dst_start));
        let source_address = self.fb.ins().imul_imm(source_register, 8);
        let source_address = self.fb.ins().iadd(regs_ptr, source_address);
        let destination_address = self.fb.ins().imul_imm(destination_register, 8);
        let destination_address = self.fb.ins().iadd(regs_ptr, destination_address);
        let primal = self
            .fb
            .ins()
            .load(types::F64, self.flags, source_address, 0);
        self.fb
            .ins()
            .store(self.flags, primal, destination_address, 0);
        if lanes == 2 {
            let tangent = self
                .fb
                .ins()
                .load(types::F64, self.flags, source_address, 8);
            self.fb
                .ins()
                .store(self.flags, tangent, destination_address, 8);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(source_axis)
    }

    fn lower_static_tensor_concatenate_source(
        &mut self,
        request: TensorConcatenateCopy<'_>,
        source_count: usize,
        source_block: usize,
    ) -> Result<(), CompileError> {
        for element in 0..source_count {
            let outer = element / source_block;
            let within = element % source_block;
            let destination =
                outer * request.result_block + request.axis_offset * request.inner + within;
            for lane in 0..request.lanes {
                let value = self.lookup(checked_reg_offset(
                    request.source.start,
                    element * request.lanes + lane,
                    "tensor concatenate source",
                )?)?;
                self.insert(
                    checked_reg_offset(
                        request.dst_start,
                        destination * request.lanes + lane,
                        "tensor concatenate output",
                    )?,
                    value,
                )?;
            }
        }
        Ok(())
    }

    // SPEC_0021: exhaustive static/dynamic dispatch over TensorUpdateSubscript.
    #[expect(
        clippy::too_many_lines,
        clippy::excessive_nesting,
        reason = "tensor updates exhaustively lower every checked subscript representation"
    )]
    fn lower_tensor_update(
        &mut self,
        request: TensorUpdateRequest<'_>,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let TensorUpdateRequest {
            dst_start,
            base_start,
            value_start,
            dimensions,
            subscripts,
            lanes,
        } = request;
        let count = dimensions
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
            .ok_or_else(|| CompileError::Backend("tensor update extent overflow".into()))?;
        let Some(regs_ptr) = self.backing_regs_ptr else {
            if subscripts.iter().any(|subscript| {
                matches!(
                    subscript,
                    rumoca_ir_solve::TensorUpdateSubscript::Slice { .. }
                )
            }) {
                return Err(CompileError::Backend(
                    "compact tensor-update slices require register-tape lowering".to_string(),
                ));
            }
            for element in 0..count {
                let mut valid = self.fb.ins().iconst(types::I8, 1);
                let mut value_element = 0usize;
                let mut axis_stride = count;
                for (&extent, subscript) in dimensions.iter().zip(subscripts.iter()) {
                    axis_stride /= extent as usize;
                    let coordinate = (element / axis_stride) % extent as usize;
                    match *subscript {
                        rumoca_ir_solve::TensorUpdateSubscript::Whole => {
                            value_element = value_element * extent as usize + coordinate;
                        }
                        rumoca_ir_solve::TensorUpdateSubscript::Index(
                            rumoca_ir_solve::TensorIndex::Constant(selected),
                        ) => {
                            if selected as usize != coordinate {
                                valid = self.fb.ins().iconst(types::I8, 0);
                            }
                        }
                        rumoca_ir_solve::TensorUpdateSubscript::Index(
                            rumoca_ir_solve::TensorIndex::Runtime(register),
                        ) => {
                            let selected = self.lookup(register)?;
                            let coordinate = self.fb.ins().f64const((coordinate + 1) as f64);
                            let matches = self.fb.ins().fcmp(FloatCC::Equal, selected, coordinate);
                            valid = self.fb.ins().band(valid, matches);
                        }
                        rumoca_ir_solve::TensorUpdateSubscript::Slice { .. } => unreachable!(),
                    }
                }
                for lane in 0..lanes {
                    let base = self.lookup(checked_reg_offset(
                        base_start,
                        element * lanes + lane,
                        "tensor update base",
                    )?)?;
                    let value = self.lookup(checked_reg_offset(
                        value_start,
                        value_element * lanes + lane,
                        "tensor update value",
                    )?)?;
                    let selected = self.fb.ins().select(valid, value, base);
                    self.insert(
                        checked_reg_offset(
                            dst_start,
                            element * lanes + lane,
                            "tensor update output",
                        )?,
                        selected,
                    )?;
                }
            }
            return Ok(None);
        };

        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count)
                .map_err(|_| CompileError::Backend("tensor update extent exceeds i64".into()))?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let mut valid = self.fb.ins().iconst(types::I8, 1);
        let mut value_element = self.fb.ins().iconst(types::I64, 0);
        let mut axis_stride = count;
        for (&extent, subscript) in dimensions.iter().zip(subscripts.iter()) {
            axis_stride /= extent as usize;
            let coordinate = if axis_stride == 1 {
                element
            } else {
                self.fb.ins().udiv_imm(element, axis_stride as i64)
            };
            let coordinate = if extent == 1 {
                self.fb.ins().iconst(types::I64, 0)
            } else {
                self.fb.ins().urem_imm(coordinate, i64::from(extent))
            };
            match *subscript {
                rumoca_ir_solve::TensorUpdateSubscript::Whole => {
                    value_element = self.fb.ins().imul_imm(value_element, i64::from(extent));
                    value_element = self.fb.ins().iadd(value_element, coordinate);
                }
                rumoca_ir_solve::TensorUpdateSubscript::Index(index) => {
                    let selected = match index {
                        rumoca_ir_solve::TensorIndex::Constant(selected) => {
                            self.fb.ins().iconst(types::I64, i64::from(selected))
                        }
                        rumoca_ir_solve::TensorIndex::Runtime(register) => {
                            let value = self.lookup(register)?;
                            let rounded = self.fb.ins().nearest(value);
                            let one = self.fb.ins().f64const(1.0);
                            let upper = self.fb.ins().f64const(f64::from(extent));
                            let integral = self.fb.ins().fcmp(FloatCC::Equal, value, rounded);
                            let above =
                                self.fb
                                    .ins()
                                    .fcmp(FloatCC::GreaterThanOrEqual, rounded, one);
                            let below =
                                self.fb.ins().fcmp(FloatCC::LessThanOrEqual, rounded, upper);
                            valid = self.fb.ins().band(valid, integral);
                            valid = self.fb.ins().band(valid, above);
                            valid = self.fb.ins().band(valid, below);
                            let clamped = self.fb.ins().fmax(rounded, one);
                            let clamped = self.fb.ins().fmin(clamped, upper);
                            let selected = self.fb.ins().fcvt_to_sint(types::I64, clamped);
                            self.fb.ins().iadd_imm(selected, -1)
                        }
                    };
                    let matches = self.fb.ins().icmp(IntCC::Equal, coordinate, selected);
                    valid = self.fb.ins().band(valid, matches);
                }
                rumoca_ir_solve::TensorUpdateSubscript::Slice {
                    start,
                    ref dimensions,
                } => {
                    let slice_count = dimensions
                        .iter()
                        .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
                        .ok_or_else(|| {
                            CompileError::Backend("tensor update slice overflow".into())
                        })?;
                    let scan_header = self.fb.create_block();
                    let scan_body = self.fb.create_block();
                    let scan_next = self.fb.create_block();
                    let scan_done = self.fb.create_block();
                    self.fb.append_block_param(scan_header, types::I64);
                    self.fb.append_block_param(scan_done, types::I8);
                    self.fb.append_block_param(scan_done, types::I64);
                    let zero_position = self.fb.ins().iconst(types::I64, 0);
                    self.fb.ins().jump(scan_header, &[zero_position.into()]);

                    self.fb.switch_to_block(scan_header);
                    let position = self.fb.block_params(scan_header)[0];
                    let in_slice = self.fb.ins().icmp_imm(
                        IntCC::UnsignedLessThan,
                        position,
                        i64::try_from(slice_count).map_err(|_| {
                            CompileError::Backend("tensor update slice extent exceeds i64".into())
                        })?,
                    );
                    let not_found = self.fb.ins().iconst(types::I8, 0);
                    let no_position = self.fb.ins().iconst(types::I64, 0);
                    self.fb.ins().brif(
                        in_slice,
                        scan_body,
                        &[],
                        scan_done,
                        &[not_found.into(), no_position.into()],
                    );

                    self.fb.switch_to_block(scan_body);
                    self.fb.seal_block(scan_body);
                    let register = self.fb.ins().iadd_imm(position, i64::from(start));
                    let byte_offset = self.fb.ins().imul_imm(register, 8);
                    let address = self.fb.ins().iadd(regs_ptr, byte_offset);
                    let candidate = self.fb.ins().load(types::F64, self.flags, address, 0);
                    let expected = self.fb.ins().iadd_imm(coordinate, 1);
                    let expected = self.fb.ins().fcvt_from_uint(types::F64, expected);
                    let matches = self.fb.ins().fcmp(FloatCC::Equal, candidate, expected);
                    let found = self.fb.ins().iconst(types::I8, 1);
                    self.fb.ins().brif(
                        matches,
                        scan_done,
                        &[found.into(), position.into()],
                        scan_next,
                        &[],
                    );

                    self.fb.switch_to_block(scan_next);
                    self.fb.seal_block(scan_next);
                    let next_position = self.fb.ins().iadd_imm(position, 1);
                    self.fb.ins().jump(scan_header, &[next_position.into()]);
                    self.fb.seal_block(scan_header);

                    self.fb.switch_to_block(scan_done);
                    self.fb.seal_block(scan_done);
                    let found = self.fb.block_params(scan_done)[0];
                    let selected = self.fb.block_params(scan_done)[1];
                    valid = self.fb.ins().band(valid, found);
                    value_element = self.fb.ins().imul_imm(value_element, slice_count as i64);
                    value_element = self.fb.ins().iadd(value_element, selected);
                }
            }
        }
        let base_register = self.fb.ins().imul_imm(element, lanes as i64);
        let base_register = self.fb.ins().iadd_imm(base_register, i64::from(base_start));
        let value_register = self.fb.ins().imul_imm(value_element, lanes as i64);
        let value_register = self
            .fb
            .ins()
            .iadd_imm(value_register, i64::from(value_start));
        let dst_register = self.fb.ins().imul_imm(element, lanes as i64);
        let dst_register = self.fb.ins().iadd_imm(dst_register, i64::from(dst_start));
        let base_address = self.fb.ins().imul_imm(base_register, 8);
        let base_address = self.fb.ins().iadd(regs_ptr, base_address);
        let value_address = self.fb.ins().imul_imm(value_register, 8);
        let value_address = self.fb.ins().iadd(regs_ptr, value_address);
        let dst_address = self.fb.ins().imul_imm(dst_register, 8);
        let dst_address = self.fb.ins().iadd(regs_ptr, dst_address);
        for lane in 0..lanes {
            let byte_offset = i32::try_from(lane * 8).map_err(|_| {
                CompileError::Backend("tensor update lane offset exceeds i32".into())
            })?;
            let base = self
                .fb
                .ins()
                .load(types::F64, self.flags, base_address, byte_offset);
            let value = self
                .fb
                .ins()
                .load(types::F64, self.flags, value_address, byte_offset);
            let selected = self.fb.ins().select(valid, value, base);
            self.fb
                .ins()
                .store(self.flags, selected, dst_address, byte_offset);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn lower_tensor_fill(
        &mut self,
        dst_start: u32,
        value_start: u32,
        count: usize,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let Some(regs_ptr) = self.backing_regs_ptr else {
            self.lower_static_tensor_fill(dst_start, value_start, count, lanes)?;
            return Ok(None);
        };
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count)
                .map_err(|_| CompileError::Backend("tensor fill extent exceeds i64".into()))?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let dst_register = self.fb.ins().imul_imm(element, lanes as i64);
        let dst_register = self.fb.ins().iadd_imm(dst_register, i64::from(dst_start));
        let dst_offset = self.fb.ins().imul_imm(dst_register, 8);
        let dst_address = self.fb.ins().iadd(regs_ptr, dst_offset);
        for lane in 0..lanes {
            let value_register = checked_reg_offset(value_start, lane, "tensor fill value")?;
            let value_offset = self
                .fb
                .ins()
                .iconst(types::I64, i64::from(value_register) * 8);
            let value_address = self.fb.ins().iadd(regs_ptr, value_offset);
            let value = self.fb.ins().load(types::F64, self.flags, value_address, 0);
            self.fb.ins().store(
                self.flags,
                value,
                dst_address,
                i32::try_from(lane * 8).map_err(|_| {
                    CompileError::Backend("tensor fill lane offset exceeds i32".into())
                })?,
            );
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn lower_static_tensor_fill(
        &mut self,
        dst_start: u32,
        value_start: u32,
        count: usize,
        lanes: usize,
    ) -> Result<(), CompileError> {
        let values = (0..lanes)
            .map(|lane| self.lookup(checked_reg_offset(value_start, lane, "tensor fill value")?))
            .collect::<Result<Vec<_>, CompileError>>()?;
        for element in 0..count {
            for (lane, &value) in values.iter().enumerate() {
                self.insert(
                    checked_reg_offset(dst_start, element * lanes + lane, "tensor fill output")?,
                    value,
                )?;
            }
        }
        Ok(())
    }

    fn lower_tensor_identity(
        &mut self,
        dst_start: u32,
        size: usize,
        lanes: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let count = size
            .checked_mul(size)
            .ok_or_else(|| CompileError::Backend("tensor identity extent overflow".into()))?;
        let Some(regs_ptr) = self.backing_regs_ptr else {
            self.lower_static_tensor_identity(dst_start, size, lanes)?;
            return Ok(None);
        };
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count)
                .map_err(|_| CompileError::Backend("tensor identity extent exceeds i64".into()))?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let row = self.fb.ins().udiv_imm(element, size as i64);
        let column = self.fb.ins().urem_imm(element, size as i64);
        let diagonal = self.fb.ins().icmp(IntCC::Equal, row, column);
        let one = self.fb.ins().f64const(1.0);
        let zero_value = self.fb.ins().f64const(0.0);
        let primal = self.fb.ins().select(diagonal, one, zero_value);
        let dst_register = self.fb.ins().imul_imm(element, lanes as i64);
        let dst_register = self.fb.ins().iadd_imm(dst_register, i64::from(dst_start));
        let dst_offset = self.fb.ins().imul_imm(dst_register, 8);
        let dst_address = self.fb.ins().iadd(regs_ptr, dst_offset);
        self.fb.ins().store(self.flags, primal, dst_address, 0);
        if lanes == 2 {
            self.fb.ins().store(self.flags, zero_value, dst_address, 8);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn lower_static_tensor_identity(
        &mut self,
        dst_start: u32,
        size: usize,
        lanes: usize,
    ) -> Result<(), CompileError> {
        for row in 0..size {
            for column in 0..size {
                self.lower_static_tensor_identity_cell(dst_start, size, lanes, row, column)?;
            }
        }
        Ok(())
    }

    fn lower_static_tensor_identity_cell(
        &mut self,
        dst_start: u32,
        size: usize,
        lanes: usize,
        row: usize,
        column: usize,
    ) -> Result<(), CompileError> {
        for lane in 0..lanes {
            let value = self
                .fb
                .ins()
                .f64const(f64::from(lane == 0 && row == column));
            self.insert(
                checked_reg_offset(
                    dst_start,
                    (row * size + column) * lanes + lane,
                    "tensor identity output",
                )?,
                value,
            )?;
        }
        Ok(())
    }

    fn lower_tensor_load(
        &mut self,
        request: TensorLoadRequest,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let TensorLoadRequest {
            dst_start,
            input,
            input_start,
            count,
            seed_start,
            lanes,
        } = request;
        let input_ptr = match input {
            rumoca_ir_solve::TensorInputKind::Y => self.y_ptr,
            rumoca_ir_solve::TensorInputKind::P => self.p_ptr,
        };
        let Some(regs_ptr) = self.backing_regs_ptr else {
            self.lower_static_tensor_load(request)?;
            return Ok(None);
        };
        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);
        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count)
                .map_err(|_| CompileError::Backend("tensor load extent exceeds i64".into()))?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);
        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let input_element = self.fb.ins().iadd_imm(
            element,
            i64::try_from(input_start)
                .map_err(|_| CompileError::Backend("tensor load input exceeds i64".into()))?,
        );
        let input_offset = self.fb.ins().imul_imm(input_element, 8);
        let input_address = self.fb.ins().iadd(input_ptr, input_offset);
        let value = self.fb.ins().load(types::F64, self.flags, input_address, 0);
        let dst_register = self.fb.ins().imul_imm(element, lanes as i64);
        let dst_register = self.fb.ins().iadd_imm(dst_register, i64::from(dst_start));
        let dst_offset = self.fb.ins().imul_imm(dst_register, 8);
        let dst_address = self.fb.ins().iadd(regs_ptr, dst_offset);
        self.fb.ins().store(self.flags, value, dst_address, 0);
        if lanes == 2 {
            let tangent = self.dynamic_tensor_load_tangent(seed_start, element)?;
            self.fb.ins().store(self.flags, tangent, dst_address, 8);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(None)
    }

    fn dynamic_tensor_load_tangent(
        &mut self,
        seed_start: Option<usize>,
        element: cranelift_codegen::ir::Value,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let Some(seed_start) = seed_start else {
            return Ok(self.fb.ins().f64const(0.0));
        };
        let seed_ptr = self.v_ptr.ok_or_else(|| {
            CompileError::Backend("seeded tensor load escaped a seed-aware kernel".into())
        })?;
        let seed_start = i64::try_from(seed_start)
            .map_err(|_| CompileError::Backend("tensor load seed exceeds i64".into()))?;
        let seed_element = self.fb.ins().iadd_imm(element, seed_start);
        let seed_offset = self.fb.ins().imul_imm(seed_element, 8);
        let seed_address = self.fb.ins().iadd(seed_ptr, seed_offset);
        Ok(self.fb.ins().load(types::F64, self.flags, seed_address, 0))
    }

    fn lower_static_tensor_load(&mut self, request: TensorLoadRequest) -> Result<(), CompileError> {
        let TensorLoadRequest {
            dst_start,
            input,
            input_start,
            count,
            seed_start,
            lanes,
        } = request;
        for element in 0..count {
            let dst = checked_reg_offset(dst_start, element * lanes, "tensor load output")?;
            match input {
                rumoca_ir_solve::TensorInputKind::Y => {
                    self.lower_loaded_y_reg(dst, input_start + element)?;
                }
                rumoca_ir_solve::TensorInputKind::P => {
                    self.lower_loaded_p_reg(dst, input_start + element)?;
                }
            }
            if lanes == 2 {
                let tangent = self.static_tensor_load_tangent(seed_start, element)?;
                self.insert(dst + 1, tangent)?;
            }
        }
        Ok(())
    }

    fn static_tensor_load_tangent(
        &mut self,
        seed_start: Option<usize>,
        element: usize,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let Some(seed_start) = seed_start else {
            return Ok(self.fb.ins().f64const(0.0));
        };
        let seed_ptr = self.v_ptr.ok_or_else(|| {
            CompileError::Backend("seeded tensor load escaped a seed-aware kernel".into())
        })?;
        load_f64(self.fb, self.flags, seed_ptr, seed_start + element)
    }

    /// Lower `mem[base_ptr + 8*(base + clamp(round(index_reg), 0, count-1))]`,
    /// matching [`rumoca_ir_solve::resolve_indexed_slot`]: round the runtime
    /// f64 index to nearest, clamp into `[0, count-1]`, convert to an integer
    /// byte offset, then add the run-relative `base` and dereference.
    fn lower_indexed_loaded_reg(
        &mut self,
        dst: u32,
        base_ptr: cranelift_codegen::ir::Value,
        base: usize,
        count: usize,
        index: u32,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let idx = self.lookup(index)?;
        let rounded = self.fb.ins().nearest(idx);
        let zero = self.fb.ins().f64const(0.0);
        let lo = self.fb.ins().fmax(rounded, zero);
        let last_index = if count == 0 { 0 } else { count - 1 };
        let last = self.fb.ins().f64const(last_index as f64);
        let clamped = self.fb.ins().fmin(lo, last);
        let idx_i = self.fb.ins().fcvt_to_sint(types::I64, clamped);
        let byte_off = self
            .fb
            .ins()
            .imul_imm(idx_i, std::mem::size_of::<f64>() as i64);
        let base_bytes = base
            .checked_mul(std::mem::size_of::<f64>())
            .ok_or_else(|| {
                CompileError::Backend("indexed load base byte offset overflow".to_string())
            })?;
        let base_bytes = i64::try_from(base_bytes)
            .map_err(|_| CompileError::Backend("indexed load base exceeds i64".to_string()))?;
        let abs_off = self.fb.ins().iadd_imm(byte_off, base_bytes);
        let addr = self.fb.ins().iadd(base_ptr, abs_off);
        let value = self.fb.ins().load(types::F64, self.flags, addr, 0);
        self.insert(dst, value)
    }

    fn lower_indexed_register(
        &mut self,
        dst: u32,
        base: u32,
        stride: usize,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if dimensions.len() != indices.len() {
            return Err(CompileError::Backend(
                "runtime tensor projection rank mismatch".to_string(),
            ));
        }
        if let Some(offset) = self.constant_tensor_offset(dimensions, indices) {
            let value = match offset {
                Some(offset) => self.lookup(checked_strided_register(
                    base,
                    offset,
                    stride,
                    "constant tensor projection source",
                )?)?,
                None => self.invalid_tensor_projection(dimensions, indices)?,
            };
            return self.insert(dst, value);
        }
        let count = dimensions
            .iter()
            .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))
            .ok_or_else(|| {
                CompileError::Backend("runtime tensor projection extent overflow".to_string())
            })?;
        let byte_count = count
            .checked_mul(std::mem::size_of::<f64>())
            .and_then(|bytes| u32::try_from(bytes).ok())
            .ok_or_else(|| {
                CompileError::Backend("runtime tensor projection stack size overflow".to_string())
            })?;
        let slot = scratch::create_slot(self.fb, byte_count)?;
        for offset in 0..count {
            let register =
                checked_strided_register(base, offset, stride, "runtime tensor projection source")?;
            let value = self.lookup(register)?;
            let byte_offset = i32::try_from(offset * std::mem::size_of::<f64>()).map_err(|_| {
                CompileError::Backend(
                    "runtime tensor projection stack offset exceeds i32".to_string(),
                )
            })?;
            scratch::stack_store(self.fb, value, slot, byte_offset);
        }

        let flat = self.checked_tensor_projection_offset(dimensions, indices)?;
        let byte_offset = self
            .fb
            .ins()
            .imul_imm(flat, std::mem::size_of::<f64>() as i64);
        let stack = scratch::stack_addr(self.fb, types::I64, slot, 0);
        let address = self.fb.ins().iadd(stack, byte_offset);
        let value = self.fb.ins().load(types::F64, self.flags, address, 0);
        self.insert(dst, value)
    }

    fn lower_indexed_fold_carried(
        &mut self,
        dst: u32,
        base: usize,
        stride: usize,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let carried = self.fold_carried.ok_or_else(|| {
            CompileError::Backend("indexed function-fold carried load outside fold".to_string())
        })?;
        if dimensions.len() != indices.len() {
            return Err(CompileError::Backend(
                "runtime tensor projection rank mismatch".to_string(),
            ));
        }
        if let Some(offset) = self.constant_tensor_offset(dimensions, indices) {
            let value = match offset {
                Some(offset) => self.constant_fold_carried_value(carried, base, stride, offset)?,
                None => self.invalid_tensor_projection(dimensions, indices)?,
            };
            return self.insert(dst, value);
        }
        let flat = self.checked_tensor_projection_offset(dimensions, indices)?;
        let stride = i64::try_from(stride).map_err(|_| {
            CompileError::Backend("function-fold tensor stride exceeds i64".to_string())
        })?;
        let base = i64::try_from(base).map_err(|_| {
            CompileError::Backend("function-fold tensor base exceeds i64".to_string())
        })?;
        let element_offset = self.fb.ins().imul_imm(flat, stride);
        let element_offset = self.fb.ins().iadd_imm(element_offset, base);
        let byte_offset = self
            .fb
            .ins()
            .imul_imm(element_offset, std::mem::size_of::<f64>() as i64);
        let stack = scratch::stack_addr(self.fb, types::I64, carried, 0);
        let address = self.fb.ins().iadd(stack, byte_offset);
        let value = self.fb.ins().load(types::F64, self.flags, address, 0);
        self.insert(dst, value)
    }

    fn constant_fold_carried_value(
        &mut self,
        carried: StackSlot,
        base: usize,
        stride: usize,
        offset: usize,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let offset = offset
            .checked_mul(stride)
            .ok_or_else(|| CompileError::Backend("function-fold tensor offset overflow".into()))?;
        let element = base
            .checked_add(offset)
            .ok_or_else(|| CompileError::Backend("function-fold tensor offset overflow".into()))?;
        Ok(scratch::stack_load(
            self.fb,
            types::F64,
            carried,
            stack_element_byte_offset(element, "function-fold tensor")?,
        ))
    }

    fn lower_indexed_fold_capture(
        &mut self,
        dst: u32,
        base: usize,
        stride: usize,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if dimensions.len() != indices.len() {
            return Err(CompileError::Backend(
                "runtime tensor projection rank mismatch".to_string(),
            ));
        }
        if let Some(offset) = self.constant_tensor_offset(dimensions, indices) {
            let value = match offset {
                Some(offset) => self
                    .fold_captures
                    .and_then(|captures| captures.get(base + offset * stride))
                    .copied()
                    .ok_or_else(|| {
                        CompileError::Backend(
                            "constant function-fold capture projection is out of range".to_string(),
                        )
                    })?,
                None => self.invalid_tensor_projection(dimensions, indices)?,
            };
            return self.insert(dst, value);
        }
        let captures_ptr = self.fold_captures_ptr.ok_or_else(|| {
            CompileError::Backend(
                "indexed function-fold capture has no addressable capture tuple".to_string(),
            )
        })?;
        let flat = self.checked_tensor_projection_offset(dimensions, indices)?;
        let element = self.fb.ins().imul_imm(
            flat,
            i64::try_from(stride).map_err(|_| {
                CompileError::Backend("function-fold capture stride exceeds i64".to_string())
            })?,
        );
        let element = self.fb.ins().iadd_imm(
            element,
            i64::try_from(base).map_err(|_| {
                CompileError::Backend("function-fold capture base exceeds i64".to_string())
            })?,
        );
        let byte_offset = self.fb.ins().imul_imm(element, 8);
        let address = self.fb.ins().iadd(captures_ptr, byte_offset);
        let value = self.fb.ins().load(types::F64, self.flags, address, 0);
        self.insert(dst, value)
    }

    fn invalid_tensor_projection(
        &mut self,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        self.lower_tensor_offset(dimensions, indices, TensorOffsetPurpose::Access)?;
        let invalid = self.fb.ins().iconst(types::I8, 0);
        status::require_index(self.fb, invalid);
        // The failure returns before this unreachable, builder-typed continuation.
        Ok(self.fb.ins().f64const(0.0))
    }

    fn checked_tensor_projection_offset(
        &mut self,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        let (flat, valid) =
            self.lower_tensor_offset(dimensions, indices, TensorOffsetPurpose::Access)?;
        status::require_index(self.fb, valid);
        Ok(flat)
    }

    /// Resolve binder-derived tensor projections while a tiny fixed fold is
    /// unrolled at final machine-code emission. `Some(None)` is a statically
    /// invalid Modelica index; `None` means at least one coordinate is dynamic.
    fn constant_tensor_offset(
        &self,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
    ) -> Option<Option<usize>> {
        let mut flat = 0usize;
        for (&extent, index) in dimensions.iter().zip(indices) {
            let Some(coordinate) = self.constant_tensor_coordinate(extent, *index)? else {
                return Some(None);
            };
            if coordinate >= extent as usize {
                return Some(None);
            }
            flat = flat.checked_mul(extent as usize)?.checked_add(coordinate)?;
        }
        Some(Some(flat))
    }

    fn constant_tensor_coordinate(
        &self,
        extent: u32,
        index: rumoca_ir_solve::TensorIndex,
    ) -> Option<Option<usize>> {
        match index {
            rumoca_ir_solve::TensorIndex::Constant(coordinate) => Some(Some(coordinate as usize)),
            rumoca_ir_solve::TensorIndex::Runtime(register) => {
                let value = self.known_constants.get(&register).copied()?;
                let rounded = value.round_ties_even();
                let valid = value.is_finite()
                    && value == rounded
                    && rounded >= 1.0
                    && rounded <= f64::from(extent);
                Some(valid.then(|| rounded as usize - 1))
            }
        }
    }

    fn require_tensor_coordinate(
        &mut self,
        purpose: TensorOffsetPurpose,
        coordinate: (
            cranelift_codegen::ir::Value,
            cranelift_codegen::ir::Value,
            u32,
        ),
    ) -> Result<(), CompileError> {
        match purpose {
            TensorOffsetPurpose::Access => {
                native_fault::checked_index(self.module, self.fb, coordinate, std::ptr::null())
            }
            TensorOffsetPurpose::PatchMatch => Ok(()),
        }
    }

    fn lower_tensor_offset(
        &mut self,
        dimensions: &[u32],
        indices: &[rumoca_ir_solve::TensorIndex],
        purpose: TensorOffsetPurpose,
    ) -> Result<(cranelift_codegen::ir::Value, cranelift_codegen::ir::Value), CompileError> {
        if dimensions.len() != indices.len() {
            return Err(CompileError::Backend(
                "runtime tensor projection rank mismatch".to_string(),
            ));
        }
        let mut flat = self.fb.ins().iconst(types::I64, 0);
        let mut valid = self.fb.ins().iconst(types::I8, 1);
        for (&extent, index) in dimensions.iter().zip(indices) {
            let coordinate = match *index {
                rumoca_ir_solve::TensorIndex::Constant(coordinate) => {
                    self.fb.ins().iconst(types::I64, i64::from(coordinate))
                }
                rumoca_ir_solve::TensorIndex::Runtime(register) => {
                    let value = self.lookup(register)?;
                    let rounded = self.fb.ins().nearest(value);
                    let one = self.fb.ins().f64const(1.0);
                    let upper = self.fb.ins().f64const(f64::from(extent));
                    let integral = self.fb.ins().fcmp(FloatCC::Equal, value, rounded);
                    let above_lower = self
                        .fb
                        .ins()
                        .fcmp(FloatCC::GreaterThanOrEqual, rounded, one);
                    let below_upper = self.fb.ins().fcmp(FloatCC::LessThanOrEqual, rounded, upper);
                    let axis_valid = self.fb.ins().band(integral, above_lower);
                    let axis_valid = self.fb.ins().band(axis_valid, below_upper);
                    valid = self.fb.ins().band(valid, axis_valid);
                    self.require_tensor_coordinate(purpose, (axis_valid, value, extent))?;
                    let clamped = self.fb.ins().fmax(rounded, one);
                    let clamped = self.fb.ins().fmin(clamped, upper);
                    // Invalid coordinates must reach the caller's explicit status
                    // check instead of trapping during address calculation.
                    let one_based = self.fb.ins().fcvt_to_sint_sat(types::I64, clamped);
                    self.fb.ins().iadd_imm(one_based, -1)
                }
            };
            flat = self.fb.ins().imul_imm(flat, i64::from(extent));
            flat = self.fb.ins().iadd(flat, coordinate);
        }
        Ok((flat, valid))
    }

    // SPEC_0021: exhaustive dispatch over checked fold tensor-update nodes.
    #[expect(
        clippy::too_many_lines,
        clippy::excessive_nesting,
        reason = "fold tensor updates exhaustively lower every checked node and subscript"
    )]
    fn lower_fold_tensor_update(
        &mut self,
        carried: StackSlot,
        output_base: usize,
        store: FoldTensorUpdateStore<'_>,
    ) -> Result<(), CompileError> {
        let FoldTensorUpdateStore {
            source_base,
            source_stride,
            dimensions,
            updates,
            nodes,
            result,
            lanes,
        } = store;
        if output_base != source_base || updates.is_empty() {
            return Err(CompileError::Backend(
                "invalid compact function-fold tensor update".to_string(),
            ));
        }
        let count = dimensions
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
            .ok_or_else(|| {
                CompileError::Backend("function-fold tensor update extent overflow".to_string())
            })?;
        if self.try_lower_scalar_fold_tensor_update(carried, store)? {
            return Ok(());
        }
        let mut update_values = Vec::with_capacity(updates.len());
        for update in updates {
            if update.subscripts.len() != dimensions.len() {
                return Err(CompileError::Backend(
                    "function-fold tensor patch rank mismatch".to_string(),
                ));
            }
            let value_count = update.value_count(dimensions).ok_or_else(|| {
                CompileError::Backend(
                    "function-fold tensor update value extent overflow".to_string(),
                )
            })?;
            let value_bytes = value_count
                .checked_mul(lanes)
                .and_then(|count| count.checked_mul(std::mem::size_of::<f64>()))
                .and_then(|bytes| u32::try_from(bytes).ok())
                .ok_or_else(|| {
                    CompileError::Backend(
                        "function-fold tensor update value storage overflow".to_string(),
                    )
                })?;
            let values = scratch::create_slot(self.fb, value_bytes)?;
            for element in 0..value_count {
                for lane in 0..lanes {
                    let register = checked_strided_register(
                        update.value_start,
                        element,
                        update.value_stride,
                        "function-fold tensor update value",
                    )?
                    .checked_add(u32::try_from(lane).map_err(|_| {
                        CompileError::Backend(
                            "function-fold tensor update lane exceeds register identity"
                                .to_string(),
                        )
                    })?)
                    .ok_or_else(|| {
                        CompileError::Backend(
                            "function-fold tensor update value register overflow".to_string(),
                        )
                    })?;
                    let value = self.lookup(register)?;
                    scratch::stack_store(
                        self.fb,
                        value,
                        values,
                        i32::try_from((element * lanes + lane) * std::mem::size_of::<f64>())
                            .map_err(|_| {
                                CompileError::Backend(
                                    "function-fold tensor update value offset exceeds i32"
                                        .to_string(),
                                )
                            })?,
                    );
                }
            }
            update_values.push(values);
        }

        let header = self.fb.create_block();
        let body = self.fb.create_block();
        let exit = self.fb.create_block();
        self.fb.append_block_param(header, types::I64);
        let zero = self.fb.ins().iconst(types::I64, 0);
        self.fb.ins().jump(header, &[zero.into()]);

        self.fb.switch_to_block(header);
        let element = self.fb.block_params(header)[0];
        let in_range = self.fb.ins().icmp_imm(
            IntCC::UnsignedLessThan,
            element,
            i64::try_from(count).map_err(|_| {
                CompileError::Backend("function-fold tensor update count exceeds i64".to_string())
            })?,
        );
        self.fb.ins().brif(in_range, body, &[], exit, &[]);

        self.fb.switch_to_block(body);
        self.fb.seal_block(body);
        let mut patches = Vec::with_capacity(updates.len());
        for (update, values) in updates.iter().zip(update_values.iter().copied()) {
            let mut valid = self.fb.ins().iconst(types::I8, 1);
            if let Some(condition) = update.condition {
                let condition = self.lookup(condition)?;
                let zero = self.fb.ins().f64const(0.0);
                let enabled = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
                valid = self.fb.ins().band(valid, enabled);
            }
            let mut value_element = self.fb.ins().iconst(types::I64, 0);
            let mut axis_stride = count;
            for (&extent, subscript) in dimensions.iter().zip(update.subscripts.iter()) {
                axis_stride /= extent as usize;
                let coordinate = if axis_stride == 1 {
                    element
                } else {
                    self.fb.ins().udiv_imm(element, axis_stride as i64)
                };
                let coordinate = if extent == 1 {
                    self.fb.ins().iconst(types::I64, 0)
                } else {
                    self.fb.ins().urem_imm(coordinate, i64::from(extent))
                };
                match subscript {
                    rumoca_ir_solve::TensorUpdateSubscript::Whole => {
                        value_element = self.fb.ins().imul_imm(value_element, i64::from(extent));
                        value_element = self.fb.ins().iadd(value_element, coordinate);
                    }
                    rumoca_ir_solve::TensorUpdateSubscript::Index(index) => {
                        let selected = match *index {
                            rumoca_ir_solve::TensorIndex::Constant(selected) => {
                                self.fb.ins().iconst(types::I64, i64::from(selected))
                            }
                            rumoca_ir_solve::TensorIndex::Runtime(register) => {
                                let value = self.lookup(register)?;
                                let rounded = self.fb.ins().nearest(value);
                                let one = self.fb.ins().f64const(1.0);
                                let upper = self.fb.ins().f64const(f64::from(extent));
                                let integral = self.fb.ins().fcmp(FloatCC::Equal, value, rounded);
                                let above =
                                    self.fb
                                        .ins()
                                        .fcmp(FloatCC::GreaterThanOrEqual, rounded, one);
                                let below =
                                    self.fb.ins().fcmp(FloatCC::LessThanOrEqual, rounded, upper);
                                valid = self.fb.ins().band(valid, integral);
                                valid = self.fb.ins().band(valid, above);
                                valid = self.fb.ins().band(valid, below);
                                let clamped = self.fb.ins().fmax(rounded, one);
                                let clamped = self.fb.ins().fmin(clamped, upper);
                                let selected = self.fb.ins().fcvt_to_sint(types::I64, clamped);
                                self.fb.ins().iadd_imm(selected, -1)
                            }
                        };
                        let matches = self.fb.ins().icmp(IntCC::Equal, coordinate, selected);
                        valid = self.fb.ins().band(valid, matches);
                    }
                    rumoca_ir_solve::TensorUpdateSubscript::Slice {
                        start,
                        dimensions: slice_dimensions,
                    } => {
                        let slice_count = slice_dimensions
                            .iter()
                            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
                            .ok_or_else(|| {
                                CompileError::Backend("tensor update slice overflow".into())
                            })?;
                        let (found, position) =
                            self.lower_slice_position(*start, slice_count, coordinate)?;
                        valid = self.fb.ins().band(valid, found);
                        value_element = self.fb.ins().imul_imm(
                            value_element,
                            i64::try_from(slice_count).map_err(|_| {
                                CompileError::Backend("tensor update slice exceeds i64".into())
                            })?,
                        );
                        value_element = self.fb.ins().iadd(value_element, position);
                    }
                }
            }
            patches.push((valid, value_element, values));
        }
        let carried_base = scratch::stack_addr(self.fb, types::I64, carried, 0);
        for lane in 0..lanes {
            let source_element = self.fb.ins().imul_imm(
                element,
                i64::try_from(source_stride).map_err(|_| {
                    CompileError::Backend(
                        "function-fold tensor update source stride exceeds i64".to_string(),
                    )
                })?,
            );
            let source_element = self.fb.ins().iadd_imm(
                source_element,
                i64::try_from(source_base + lane).map_err(|_| {
                    CompileError::Backend(
                        "function-fold tensor update source offset exceeds i64".to_string(),
                    )
                })?,
            );
            let source_bytes = self
                .fb
                .ins()
                .imul_imm(source_element, std::mem::size_of::<f64>() as i64);
            let source_address = self.fb.ins().iadd(carried_base, source_bytes);
            let source = self
                .fb
                .ins()
                .load(types::F64, self.flags, source_address, 0);
            let mut node_values = Vec::with_capacity(nodes.len() + 1);
            node_values.push(source);
            for node in nodes {
                let value = match *node {
                    rumoca_ir_solve::FoldTensorNode::Update { base, update } => {
                        let (valid, value_element, values) = patches[update as usize];
                        let selected_element = self.fb.ins().imul_imm(
                            value_element,
                            i64::try_from(lanes).map_err(|_| {
                                CompileError::Backend(
                                    "function-fold tensor update lane count exceeds i64"
                                        .to_string(),
                                )
                            })?,
                        );
                        let selected_element = self.fb.ins().iadd_imm(
                            selected_element,
                            i64::try_from(lane).map_err(|_| {
                                CompileError::Backend(
                                    "function-fold tensor update value lane exceeds i64"
                                        .to_string(),
                                )
                            })?,
                        );
                        let selected_bytes = self
                            .fb
                            .ins()
                            .imul_imm(selected_element, std::mem::size_of::<f64>() as i64);
                        let values_base = scratch::stack_addr(self.fb, types::I64, values, 0);
                        let selected_address = self.fb.ins().iadd(values_base, selected_bytes);
                        let selected =
                            self.fb
                                .ins()
                                .load(types::F64, self.flags, selected_address, 0);
                        self.fb
                            .ins()
                            .select(valid, selected, node_values[base as usize])
                    }
                    rumoca_ir_solve::FoldTensorNode::Select {
                        condition,
                        if_true,
                        if_false,
                    } => {
                        let condition = self.lookup(condition)?;
                        let zero = self.fb.ins().f64const(0.0);
                        let condition = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
                        self.fb.ins().select(
                            condition,
                            node_values[if_true as usize],
                            node_values[if_false as usize],
                        )
                    }
                };
                node_values.push(value);
            }
            self.fb
                .ins()
                .store(self.flags, node_values[result as usize], source_address, 0);
        }
        let next = self.fb.ins().iadd_imm(element, 1);
        self.fb.ins().jump(header, &[next.into()]);
        self.fb.seal_block(header);
        self.fb.switch_to_block(exit);
        self.fb.seal_block(exit);
        Ok(())
    }

    /// Position of the zero-based `coordinate` in the packed one-based index
    /// range `start..start + count` of a fold-patch slice axis, and whether it
    /// is present. The registers are SSA values of the fold body, so the scan
    /// is unrolled over the constant slice extent; the first match wins.
    fn lower_slice_position(
        &mut self,
        start: u32,
        count: usize,
        coordinate: cranelift_codegen::ir::Value,
    ) -> Result<(cranelift_codegen::ir::Value, cranelift_codegen::ir::Value), CompileError> {
        let wanted = self.fb.ins().iadd_imm(coordinate, 1);
        let wanted = self.fb.ins().fcvt_from_uint(types::F64, wanted);
        let mut found = self.fb.ins().iconst(types::I8, 0);
        let mut position = self.fb.ins().iconst(types::I64, 0);
        for offset in (0..count).rev() {
            let candidate = self.lookup(checked_reg_offset(
                start,
                offset,
                "function-fold tensor update slice",
            )?)?;
            let matches = self.fb.ins().fcmp(FloatCC::Equal, candidate, wanted);
            let offset = self.fb.ins().iconst(
                types::I64,
                i64::try_from(offset).map_err(|_| {
                    CompileError::Backend("tensor update slice offset exceeds i64".into())
                })?,
            );
            position = self.fb.ins().select(matches, offset, position);
            found = self.fb.ins().bor(found, matches);
        }
        Ok((found, position))
    }

    fn try_lower_scalar_fold_tensor_update(
        &mut self,
        carried: StackSlot,
        store: FoldTensorUpdateStore<'_>,
    ) -> Result<bool, CompileError> {
        let FoldTensorUpdateStore {
            source_base,
            source_stride,
            dimensions,
            updates,
            nodes,
            result,
            lanes,
        } = store;
        let Some(first) = updates.first() else {
            return Ok(false);
        };
        if updates
            .iter()
            .any(|update| update.subscripts != first.subscripts)
        {
            return Ok(false);
        }
        let indices = first
            .subscripts
            .iter()
            .map(|subscript| match subscript {
                rumoca_ir_solve::TensorUpdateSubscript::Index(index) => Some(*index),
                rumoca_ir_solve::TensorUpdateSubscript::Whole
                | rumoca_ir_solve::TensorUpdateSubscript::Slice { .. } => None,
            })
            .collect::<Option<Vec<_>>>();
        let Some(indices) = indices else {
            return Ok(false);
        };

        let (element, address_valid) =
            self.lower_tensor_offset(dimensions, &indices, TensorOffsetPurpose::PatchMatch)?;
        let zero = self.fb.ins().iconst(types::I64, 0);
        let element = self.fb.ins().select(address_valid, element, zero);
        let carried_base = scratch::stack_addr(self.fb, types::I64, carried, 0);
        let source_element = self.fb.ins().imul_imm(
            element,
            i64::try_from(source_stride).map_err(|_| {
                CompileError::Backend(
                    "function-fold scalar update source stride exceeds i64".to_string(),
                )
            })?,
        );
        for lane in 0..lanes {
            let lane_element = self.fb.ins().iadd_imm(
                source_element,
                i64::try_from(source_base + lane).map_err(|_| {
                    CompileError::Backend(
                        "function-fold scalar update source offset exceeds i64".to_string(),
                    )
                })?,
            );
            let byte_offset = self.fb.ins().imul_imm(lane_element, 8);
            let address = self.fb.ins().iadd(carried_base, byte_offset);
            let source = self.fb.ins().load(types::F64, self.flags, address, 0);
            let mut node_values = Vec::with_capacity(nodes.len() + 1);
            node_values.push(source);
            for node in nodes {
                let value = self.lower_scalar_fold_tensor_node(
                    node,
                    updates,
                    &node_values,
                    address_valid,
                    lane,
                )?;
                node_values.push(value);
            }
            self.fb
                .ins()
                .store(self.flags, node_values[result as usize], address, 0);
        }
        Ok(true)
    }

    fn lower_scalar_fold_tensor_node(
        &mut self,
        node: &rumoca_ir_solve::FoldTensorNode,
        updates: &[rumoca_ir_solve::FoldTensorUpdate],
        values: &[cranelift_codegen::ir::Value],
        address_valid: cranelift_codegen::ir::Value,
        lane: usize,
    ) -> Result<cranelift_codegen::ir::Value, CompileError> {
        match *node {
            rumoca_ir_solve::FoldTensorNode::Update { base, update } => {
                let update = &updates[update as usize];
                let mut enabled = address_valid;
                if let Some(condition) = update.condition {
                    let condition = self.lookup(condition)?;
                    let zero = self.fb.ins().f64const(0.0);
                    let condition = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
                    enabled = self.fb.ins().band(enabled, condition);
                }
                let lane = u32::try_from(lane).map_err(|_| {
                    CompileError::Backend(
                        "function-fold scalar update lane exceeds register identity".into(),
                    )
                })?;
                let register = update.value_start.checked_add(lane).ok_or_else(|| {
                    CompileError::Backend("function-fold scalar update register overflow".into())
                })?;
                let selected = self.lookup(register)?;
                Ok(self
                    .fb
                    .ins()
                    .select(enabled, selected, values[base as usize]))
            }
            rumoca_ir_solve::FoldTensorNode::Select {
                condition,
                if_true,
                if_false,
            } => {
                let condition = self.lookup(condition)?;
                let zero = self.fb.ins().f64const(0.0);
                let condition = self.fb.ins().fcmp(FloatCC::NotEqual, condition, zero);
                Ok(self.fb.ins().select(
                    condition,
                    values[if_true as usize],
                    values[if_false as usize],
                ))
            }
        }
    }

    fn lower_seed_reg(
        &mut self,
        dst: u32,
        index: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let base = self.v_ptr.ok_or_else(|| {
            CompileError::Backend("LoadSeed in row without seed input".to_string())
        })?;
        self.lower_loaded_reg(dst, base, index)
    }

    fn lower_table_bounds(
        &mut self,
        dst: u32,
        table_id: u32,
        max: bool,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let table_id = self.lookup(table_id)?;
        let kind = if max {
            TableHostFn::BoundsMax
        } else {
            TableHostFn::BoundsMin
        };
        let value = call_table_host(self.fb, self.module, self.math, kind, &[table_id])?;
        self.insert(dst, value)
    }

    fn lower_table_lookup(
        &mut self,
        dst: u32,
        table_id: u32,
        column: u32,
        input: u32,
        kind: TableHostFn,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let table_id = self.lookup(table_id)?;
        let column = self.lookup(column)?;
        let input = self.lookup(input)?;
        let value = call_table_host(
            self.fb,
            self.module,
            self.math,
            kind,
            &[table_id, column, input],
        )?;
        self.insert(dst, value)
    }

    fn lower_table_next_event(
        &mut self,
        dst: u32,
        table_id: u32,
        time: u32,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        let table_id = self.lookup(table_id)?;
        let time = self.lookup(time)?;
        let value = call_table_host(
            self.fb,
            self.module,
            self.math,
            TableHostFn::NextEvent,
            &[table_id, time],
        )?;
        self.insert(dst, value)
    }

    fn lower_linear_solve_component(
        &mut self,
        dst: u32,
        matrix_start: u32,
        rhs_start: u32,
        n: usize,
        component: usize,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if n == 0 || component >= n {
            let value = self.fb.ins().f64const(f64::NAN);
            return self.insert(dst, value);
        }

        let matrix_len = n.checked_mul(n).ok_or_else(|| {
            CompileError::Backend("linear solve matrix size overflow".to_string())
        })?;

        let mut matrix = checked_vec_with_capacity(matrix_len, "linear solve matrix values")?;
        for offset in 0..matrix_len {
            let reg = checked_reg_offset(matrix_start, offset, "matrix")?;
            matrix.push(self.lookup(reg)?);
        }
        let mut rhs = checked_vec_with_capacity(n, "linear solve rhs values")?;
        for offset in 0..n {
            let reg = checked_reg_offset(rhs_start, offset, "rhs")?;
            rhs.push(self.lookup(reg)?);
        }

        let solution = emit_dense_linear_solve(self.fb, &mut matrix, &mut rhs, n)?;
        self.insert(dst, solution[component])
    }

    fn insert(
        &mut self,
        dst: u32,
        value: cranelift_codegen::ir::Value,
    ) -> Result<Option<cranelift_codegen::ir::Value>, CompileError> {
        if let Some(regs_ptr) = self.backing_regs_ptr {
            let offset = register_byte_offset(dst)?;
            self.fb.ins().store(self.flags, value, regs_ptr, offset);
            return Ok(None);
        }
        self.regs.insert(dst, value);
        Ok(None)
    }

    fn lookup(&mut self, register: u32) -> Result<cranelift_codegen::ir::Value, CompileError> {
        if let Some(regs_ptr) = self.backing_regs_ptr {
            return Ok(self.fb.ins().load(
                types::F64,
                self.flags,
                regs_ptr,
                register_byte_offset(register)?,
            ));
        }
        if let Some(value) = self.regs.get(&register).copied() {
            return Ok(value);
        }
        Err(CompileError::Backend(format!(
            "register r{register} used before definition"
        )))
    }
}

#[derive(Default)]
struct MathImports {
    unary: HashMap<UnaryMathFn, FuncId>,
    binary: HashMap<BinaryMathFn, FuncId>,
    table: HashMap<TableHostFn, FuncId>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum UnaryMathFn {
    Sin,
    Cos,
    Tan,
    Asin,
    Acos,
    Atan,
    Sinh,
    Cosh,
    Tanh,
    Exp,
    Log,
    Log10,
    Floor,
    Ceil,
    Trunc,
}

impl UnaryMathFn {
    fn symbol(self) -> &'static str {
        match self {
            Self::Sin => "rumoca_host_sin",
            Self::Cos => "rumoca_host_cos",
            Self::Tan => "rumoca_host_tan",
            Self::Asin => "rumoca_host_asin",
            Self::Acos => "rumoca_host_acos",
            Self::Atan => "rumoca_host_atan",
            Self::Sinh => "rumoca_host_sinh",
            Self::Cosh => "rumoca_host_cosh",
            Self::Tanh => "rumoca_host_tanh",
            Self::Exp => "rumoca_host_exp",
            Self::Log => "rumoca_host_log",
            Self::Log10 => "rumoca_host_log10",
            Self::Floor => "rumoca_host_floor",
            Self::Ceil => "rumoca_host_ceil",
            Self::Trunc => "rumoca_host_trunc",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum BinaryMathFn {
    Pow,
    Atan2,
}

impl BinaryMathFn {
    fn symbol(self) -> &'static str {
        match self {
            Self::Pow => "rumoca_host_powf",
            Self::Atan2 => "rumoca_host_atan2",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum TableHostFn {
    BoundsMin,
    BoundsMax,
    Lookup,
    LookupSlope,
    NextEvent,
}

impl TableHostFn {
    fn symbol(self) -> &'static str {
        match self {
            Self::BoundsMin => "rumoca_host_table_bounds_min",
            Self::BoundsMax => "rumoca_host_table_bounds_max",
            Self::Lookup => "rumoca_host_table_lookup",
            Self::LookupSlope => "rumoca_host_table_lookup_slope",
            Self::NextEvent => "rumoca_host_table_next_event",
        }
    }

    fn arity(self) -> usize {
        match self {
            Self::BoundsMin | Self::BoundsMax => 1,
            Self::Lookup | Self::LookupSlope => 3,
            Self::NextEvent => 2,
        }
    }
}

fn fold_unary_constant(op: UnaryOp, value: f64) -> Option<f64> {
    Some(match op {
        UnaryOp::Neg => -value,
        UnaryOp::Abs => value.abs(),
        UnaryOp::Sign => rumoca_core::modelica_sign(value),
        UnaryOp::Floor => value.floor(),
        UnaryOp::Ceil => value.ceil(),
        UnaryOp::Trunc => value.trunc(),
        _ => return None,
    })
}

fn fold_binary_constant(op: BinaryOp, lhs: f64, rhs: f64) -> Option<f64> {
    Some(match op {
        BinaryOp::Add => lhs + rhs,
        BinaryOp::Sub => lhs - rhs,
        BinaryOp::Mul => lhs * rhs,
        BinaryOp::Div => lhs / rhs,
        BinaryOp::Min => rumoca_ir_solve::real_extremum(lhs, rhs, true),
        BinaryOp::Max => rumoca_ir_solve::real_extremum(lhs, rhs, false),
        _ => return None,
    })
}

fn emit_unary_op(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    op: UnaryOp,
    x: cranelift_codegen::ir::Value,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let value = match op {
        UnaryOp::Neg => fb.ins().fneg(x),
        UnaryOp::Not => {
            let zero = fb.ins().f64const(0.0);
            let is_false = fb.ins().fcmp(FloatCC::Equal, x, zero);
            bool_to_f64(fb, is_false)
        }
        UnaryOp::Abs => fb.ins().fabs(x),
        UnaryOp::Sign => {
            let zero = fb.ins().f64const(0.0);
            let one = fb.ins().f64const(1.0);
            let neg_one = fb.ins().f64const(-1.0);
            let gt = fb.ins().fcmp(FloatCC::GreaterThan, x, zero);
            let lt = fb.ins().fcmp(FloatCC::LessThan, x, zero);
            let lt_value = fb.ins().select(lt, neg_one, zero);
            fb.ins().select(gt, one, lt_value)
        }
        UnaryOp::Sqrt => fb.ins().sqrt(x),
        UnaryOp::Floor => call_unary_math(fb, module, math, UnaryMathFn::Floor, x)?,
        UnaryOp::Ceil => call_unary_math(fb, module, math, UnaryMathFn::Ceil, x)?,
        UnaryOp::Trunc => call_unary_math(fb, module, math, UnaryMathFn::Trunc, x)?,
        UnaryOp::Sin => call_unary_math(fb, module, math, UnaryMathFn::Sin, x)?,
        UnaryOp::Cos => call_unary_math(fb, module, math, UnaryMathFn::Cos, x)?,
        UnaryOp::Tan => call_unary_math(fb, module, math, UnaryMathFn::Tan, x)?,
        UnaryOp::Asin => call_unary_math(fb, module, math, UnaryMathFn::Asin, x)?,
        UnaryOp::Acos => call_unary_math(fb, module, math, UnaryMathFn::Acos, x)?,
        UnaryOp::Atan => call_unary_math(fb, module, math, UnaryMathFn::Atan, x)?,
        UnaryOp::Sinh => call_unary_math(fb, module, math, UnaryMathFn::Sinh, x)?,
        UnaryOp::Cosh => call_unary_math(fb, module, math, UnaryMathFn::Cosh, x)?,
        UnaryOp::Tanh => call_unary_math(fb, module, math, UnaryMathFn::Tanh, x)?,
        UnaryOp::Exp => call_unary_math(fb, module, math, UnaryMathFn::Exp, x)?,
        UnaryOp::Log => call_unary_math(fb, module, math, UnaryMathFn::Log, x)?,
        UnaryOp::Log10 => call_unary_math(fb, module, math, UnaryMathFn::Log10, x)?,
    };
    Ok(value)
}

fn emit_tensor_binary_primal(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    op: BinaryOp,
    lhs: cranelift_codegen::ir::Value,
    rhs: cranelift_codegen::ir::Value,
    lanes: usize,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let raw = emit_binary_op(fb, module, math, op, lhs, rhs)?;
    if lanes != 2 || op != BinaryOp::Div {
        return Ok(raw);
    }
    let zero = fb.ins().f64const(0.0);
    let denominator_zero = fb.ins().fcmp(FloatCC::Equal, rhs, zero);
    let numerator_zero = fb.ins().fcmp(FloatCC::Equal, lhs, zero);
    let zero_over_zero = fb.ins().select(numerator_zero, zero, raw);
    Ok(fb.ins().select(denominator_zero, zero_over_zero, raw))
}

type DualValue = (
    cranelift_codegen::ir::Value,
    Option<cranelift_codegen::ir::Value>,
);

/// One element of an elementwise literal power on its primal and optional
/// tangent: the `TensorBinary` division `1 / x` for a negative exponent, then
/// each product of the plan with the `TensorBinary` product tangent, in order.
fn emit_integer_power_element(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    power: IntegerPower,
    element: DualValue,
    lanes: usize,
) -> Result<DualValue, CompileError> {
    let mut base = element;
    if power.reciprocal() {
        let one = fb.ins().f64const(1.0);
        let re = emit_tensor_binary_primal(fb, module, math, BinaryOp::Div, one, element.0, lanes)?;
        let du = match element.1 {
            Some(du) => {
                let zero = fb.ins().f64const(0.0);
                Some(emit_tensor_binary_tangent(
                    fb,
                    BinaryOp::Div,
                    one,
                    zero,
                    element.0,
                    du,
                )?)
            }
            None => None,
        };
        base = (re, du);
    }
    let mut result = base;
    for step in power.steps() {
        let (lhs, rhs) = match step {
            IntegerPowerStep::Seed => {
                result = base;
                continue;
            }
            IntegerPowerStep::Multiply => (result, base),
            IntegerPowerStep::Square => (base, base),
        };
        let re = emit_tensor_binary_primal(fb, module, math, BinaryOp::Mul, lhs.0, rhs.0, lanes)?;
        let du = match (lhs.1, rhs.1) {
            (Some(lhs_du), Some(rhs_du)) => Some(emit_tensor_binary_tangent(
                fb,
                BinaryOp::Mul,
                lhs.0,
                lhs_du,
                rhs.0,
                rhs_du,
            )?),
            _ => None,
        };
        match step {
            IntegerPowerStep::Square => base = (re, du),
            _ => result = (re, du),
        }
    }
    Ok(result)
}

/// `value` when finite, else zero: `value - value` is zero exactly for a
/// finite value and NaN otherwise.
fn emit_finite_or_zero(
    fb: &mut FunctionBuilder<'_>,
    value: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    let zero = fb.ins().f64const(0.0);
    let difference = fb.ins().fsub(value, value);
    let finite = fb.ins().fcmp(FloatCC::Equal, difference, zero);
    fb.ins().select(finite, value, zero)
}

fn emit_tensor_binary_tangent(
    fb: &mut FunctionBuilder<'_>,
    op: BinaryOp,
    lhs_re: cranelift_codegen::ir::Value,
    lhs_du: cranelift_codegen::ir::Value,
    rhs_re: cranelift_codegen::ir::Value,
    rhs_du: cranelift_codegen::ir::Value,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    Ok(match op {
        BinaryOp::Add => fb.ins().fadd(lhs_du, rhs_du),
        BinaryOp::Sub => fb.ins().fsub(lhs_du, rhs_du),
        BinaryOp::Mul => {
            let lhs_term = fb.ins().fmul(lhs_du, rhs_re);
            let rhs_term = fb.ins().fmul(lhs_re, rhs_du);
            fb.ins().fadd(lhs_term, rhs_term)
        }
        // `rumoca_eval_solve::reverse::division_tangent`: each local partial
        // when finite, else zero.
        BinaryOp::Div => {
            let one = fb.ins().f64const(1.0);
            let lhs_partial = fb.ins().fdiv(one, rhs_re);
            let lhs_partial = emit_finite_or_zero(fb, lhs_partial);
            let negated = fb.ins().fneg(lhs_re);
            let square = fb.ins().fmul(rhs_re, rhs_re);
            let rhs_partial = fb.ins().fdiv(negated, square);
            let rhs_partial = emit_finite_or_zero(fb, rhs_partial);
            let lhs_term = fb.ins().fmul(lhs_du, lhs_partial);
            let rhs_term = fb.ins().fmul(rhs_du, rhs_partial);
            fb.ins().fadd(lhs_term, rhs_term)
        }
        _ => {
            return Err(CompileError::Backend(
                "invalid compact tensor binary operator".to_string(),
            ));
        }
    })
}

fn emit_binary_op(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    op: BinaryOp,
    lhs: cranelift_codegen::ir::Value,
    rhs: cranelift_codegen::ir::Value,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let value = match op {
        BinaryOp::Add => fb.ins().fadd(lhs, rhs),
        BinaryOp::Sub => fb.ins().fsub(lhs, rhs),
        BinaryOp::Mul => fb.ins().fmul(lhs, rhs),
        BinaryOp::Div => fb.ins().fdiv(lhs, rhs),
        BinaryOp::Pow => call_binary_math(fb, module, math, BinaryMathFn::Pow, lhs, rhs)?,
        BinaryOp::And => {
            let zero = fb.ins().f64const(0.0);
            let l = fb.ins().fcmp(FloatCC::NotEqual, lhs, zero);
            let r = fb.ins().fcmp(FloatCC::NotEqual, rhs, zero);
            let and_bits = fb.ins().band(l, r);
            bool_to_f64(fb, and_bits)
        }
        BinaryOp::Or => {
            let zero = fb.ins().f64const(0.0);
            let l = fb.ins().fcmp(FloatCC::NotEqual, lhs, zero);
            let r = fb.ins().fcmp(FloatCC::NotEqual, rhs, zero);
            let or_bits = fb.ins().bor(l, r);
            bool_to_f64(fb, or_bits)
        }
        BinaryOp::Atan2 => call_binary_math(fb, module, math, BinaryMathFn::Atan2, lhs, rhs)?,
        BinaryOp::Min => emit_real_extremum(fb, lhs, rhs, true),
        BinaryOp::Max => emit_real_extremum(fb, lhs, rhs, false),
    };
    Ok(value)
}

/// `rumoca_ir_solve::real_extremum`: a single NaN operand is ignored, two give
/// the quiet NaN `lhs + rhs`, and a tie selects `rhs`.
fn emit_real_extremum(
    fb: &mut FunctionBuilder<'_>,
    lhs: cranelift_codegen::ir::Value,
    rhs: cranelift_codegen::ir::Value,
    minimum: bool,
) -> cranelift_codegen::ir::Value {
    let lhs_nan = fb.ins().fcmp(FloatCC::Unordered, lhs, lhs);
    let rhs_nan = fb.ins().fcmp(FloatCC::Unordered, rhs, rhs);
    let both_nan = fb.ins().band(lhs_nan, rhs_nan);
    let ordered = if minimum {
        FloatCC::LessThan
    } else {
        FloatCC::GreaterThan
    };
    let strictly = fb.ins().fcmp(ordered, lhs, rhs);
    let keep_lhs = fb.ins().bor(strictly, rhs_nan);
    let selected = fb.ins().select(keep_lhs, lhs, rhs);
    let quiet = fb.ins().fadd(lhs, rhs);
    fb.ins().select(both_nan, quiet, selected)
}

fn emit_compare_op(
    fb: &mut FunctionBuilder<'_>,
    op: CompareOp,
    lhs: cranelift_codegen::ir::Value,
    rhs: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    match op {
        CompareOp::Lt => fb.ins().fcmp(FloatCC::LessThan, lhs, rhs),
        CompareOp::Le => fb.ins().fcmp(FloatCC::LessThanOrEqual, lhs, rhs),
        CompareOp::Gt => fb.ins().fcmp(FloatCC::GreaterThan, lhs, rhs),
        CompareOp::Ge => fb.ins().fcmp(FloatCC::GreaterThanOrEqual, lhs, rhs),
        CompareOp::Eq => fb.ins().fcmp(FloatCC::Equal, lhs, rhs),
        CompareOp::Ne => fb.ins().fcmp(FloatCC::NotEqual, lhs, rhs),
    }
}

/// Emit an unrolled dense linear solve: Gaussian elimination with partial
/// pivoting followed by back substitution.
///
/// G. H. Golub and C. F. Van Loan, "Matrix Computations", 4th ed., Johns
/// Hopkins University Press 2013, sections 3.2 and 3.4. The pivot search and
/// row interchange are emitted rather than branched on, so the compiled code
/// takes the same path as the interpreter in
/// `rumoca_eval_solve::linear_solve` and the two agree bit for bit.
fn emit_dense_linear_solve(
    fb: &mut FunctionBuilder<'_>,
    matrix: &mut [cranelift_codegen::ir::Value],
    rhs: &mut [cranelift_codegen::ir::Value],
    n: usize,
) -> Result<Vec<cranelift_codegen::ir::Value>, CompileError> {
    for col in 0..n {
        emit_partial_pivot(fb, matrix, rhs, n, col);
        let pivot = emit_nonzero_pivot(fb, matrix[dense_index(n, col, col)]);
        for row in col + 1..n {
            let factor = fb.ins().fdiv(matrix[dense_index(n, row, col)], pivot);
            matrix[dense_index(n, row, col)] = fb.ins().f64const(0.0);
            for entry in col + 1..n {
                let term = fb.ins().fmul(factor, matrix[dense_index(n, col, entry)]);
                matrix[dense_index(n, row, entry)] =
                    fb.ins().fsub(matrix[dense_index(n, row, entry)], term);
            }
            let rhs_term = fb.ins().fmul(factor, rhs[col]);
            rhs[row] = fb.ins().fsub(rhs[row], rhs_term);
        }
    }

    let zero = fb.ins().f64const(0.0);
    let mut solution = checked_vec_with_capacity(n, "linear solve solution values")?;
    solution.resize(n, zero);
    for row in (0..n).rev() {
        let mut tail = zero;
        for col in row + 1..n {
            let term = fb
                .ins()
                .fmul(matrix[dense_index(n, row, col)], solution[col]);
            tail = fb.ins().fadd(tail, term);
        }
        let numerator = fb.ins().fsub(rhs[row], tail);
        let pivot = emit_nonzero_pivot(fb, matrix[dense_index(n, row, row)]);
        solution[row] = fb.ins().fdiv(numerator, pivot);
    }
    Ok(solution)
}

fn emit_partial_pivot(
    fb: &mut FunctionBuilder<'_>,
    matrix: &mut [cranelift_codegen::ir::Value],
    rhs: &mut [cranelift_codegen::ir::Value],
    n: usize,
    col: usize,
) {
    for row in col + 1..n {
        let pivot_abs = fb.ins().fabs(matrix[dense_index(n, col, col)]);
        let candidate_abs = fb.ins().fabs(matrix[dense_index(n, row, col)]);
        let use_candidate = fb
            .ins()
            .fcmp(FloatCC::GreaterThan, candidate_abs, pivot_abs);
        for entry in 0..n {
            let pivot_index = dense_index(n, col, entry);
            let candidate_index = dense_index(n, row, entry);
            let pivot_value = matrix[pivot_index];
            let candidate_value = matrix[candidate_index];
            matrix[pivot_index] = fb.ins().select(use_candidate, candidate_value, pivot_value);
            matrix[candidate_index] = fb.ins().select(use_candidate, pivot_value, candidate_value);
        }
        let pivot_rhs = rhs[col];
        let candidate_rhs = rhs[row];
        rhs[col] = fb.ins().select(use_candidate, candidate_rhs, pivot_rhs);
        rhs[row] = fb.ins().select(use_candidate, pivot_rhs, candidate_rhs);
    }
}

fn emit_nonzero_pivot(
    fb: &mut FunctionBuilder<'_>,
    pivot: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    let abs = fb.ins().fabs(pivot);
    let zero = fb.ins().f64const(0.0);
    let maximum = fb.ins().f64const(f64::MAX);
    let nonzero = fb.ins().fcmp(FloatCC::GreaterThan, abs, zero);
    let finite = fb.ins().fcmp(FloatCC::LessThanOrEqual, abs, maximum);
    let valid = fb.ins().band(nonzero, finite);
    let nan = fb.ins().f64const(f64::NAN);
    fb.ins().select(valid, pivot, nan)
}

fn dense_index(n: usize, row: usize, col: usize) -> usize {
    row * n + col
}

fn bool_to_f64(
    fb: &mut FunctionBuilder<'_>,
    value: cranelift_codegen::ir::Value,
) -> cranelift_codegen::ir::Value {
    let one = fb.ins().f64const(1.0);
    let zero = fb.ins().f64const(0.0);
    fb.ins().select(value, one, zero)
}

fn load_f64(
    fb: &mut FunctionBuilder<'_>,
    flags: MemFlags,
    base: cranelift_codegen::ir::Value,
    index: usize,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let byte_offset = index
        .checked_mul(std::mem::size_of::<f64>())
        .ok_or_else(|| CompileError::Backend("load index overflow".to_string()))?;
    let offset = i32::try_from(byte_offset)
        .map_err(|_| CompileError::Backend("load offset exceeds i32".to_string()))?;
    Ok(fb.ins().load(types::F64, flags, base, offset))
}

fn load_fold_captures(
    builder: &mut FunctionBuilder<'_>,
    flags: MemFlags,
    pointer: cranelift_codegen::ir::Value,
    count: usize,
) -> Result<Vec<cranelift_codegen::ir::Value>, CompileError> {
    (0..count)
        .map(|index| load_f64(builder, flags, pointer, index))
        .collect()
}

fn register_byte_offset(register: u32) -> Result<i32, CompileError> {
    register
        .checked_mul(std::mem::size_of::<f64>() as u32)
        .and_then(|offset| i32::try_from(offset).ok())
        .ok_or_else(|| CompileError::Backend("register tape offset exceeds i32".to_string()))
}

fn call_unary_math(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    function: UnaryMathFn,
    arg: cranelift_codegen::ir::Value,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let func_id = if let Some(existing) = math.unary.get(&function).copied() {
        existing
    } else {
        let mut sig = module.make_signature();
        sig.params.push(AbiParam::new(types::F64));
        sig.returns.push(AbiParam::new(types::F64));
        let func_id = module
            .declare_function(function.symbol(), Linkage::Import, &sig)
            .map_err(to_backend_err)?;
        math.unary.insert(function, func_id);
        func_id
    };
    let callee = declare_far_call_in_func(module, func_id, fb.func);
    let call = fb.ins().call(callee, &[arg]);
    let values = fb.inst_results(call);
    values
        .first()
        .copied()
        .ok_or_else(|| CompileError::Backend(format!("no return value for {}", function.symbol())))
}

fn call_binary_math(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    function: BinaryMathFn,
    lhs: cranelift_codegen::ir::Value,
    rhs: cranelift_codegen::ir::Value,
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let func_id = if let Some(existing) = math.binary.get(&function).copied() {
        existing
    } else {
        let mut sig = module.make_signature();
        sig.params.push(AbiParam::new(types::F64));
        sig.params.push(AbiParam::new(types::F64));
        sig.returns.push(AbiParam::new(types::F64));
        let func_id = module
            .declare_function(function.symbol(), Linkage::Import, &sig)
            .map_err(to_backend_err)?;
        math.binary.insert(function, func_id);
        func_id
    };
    let callee = declare_far_call_in_func(module, func_id, fb.func);
    let call = fb.ins().call(callee, &[lhs, rhs]);
    let values = fb.inst_results(call);
    values
        .first()
        .copied()
        .ok_or_else(|| CompileError::Backend(format!("no return value for {}", function.symbol())))
}

fn call_table_host(
    fb: &mut FunctionBuilder<'_>,
    module: &mut JITModule,
    math: &mut MathImports,
    function: TableHostFn,
    args: &[cranelift_codegen::ir::Value],
) -> Result<cranelift_codegen::ir::Value, CompileError> {
    let func_id = if let Some(existing) = math.table.get(&function).copied() {
        existing
    } else {
        let mut sig = module.make_signature();
        for _ in 0..function.arity() {
            sig.params.push(AbiParam::new(types::F64));
        }
        sig.params
            .push(AbiParam::new(module.target_config().pointer_type()));
        sig.returns.push(AbiParam::new(types::I8));
        let func_id = module
            .declare_function(function.symbol(), Linkage::Import, &sig)
            .map_err(to_backend_err)?;
        math.table.insert(function, func_id);
        func_id
    };
    let slot = scratch::create_slot(fb, std::mem::size_of::<f64>() as u32)?;
    let result = scratch::stack_addr(fb, module.target_config().pointer_type(), slot, 0);
    let mut operands = args.to_vec();
    operands.push(result);
    let callee = declare_far_call_in_func(module, func_id, fb.func);
    let call = fb.ins().call(callee, &operands);
    let status = fb
        .inst_results(call)
        .first()
        .copied()
        .ok_or_else(|| CompileError::Backend(format!("no status for {}", function.symbol())))?;
    status::propagate(fb, status);
    Ok(scratch::stack_load(fb, types::F64, slot, 0))
}

fn checked_reg_offset(base: u32, offset: usize, kind: &str) -> Result<u32, CompileError> {
    let offset = u32::try_from(offset)
        .map_err(|_| CompileError::Backend(format!("linear solve {kind} register overflow")))?;
    base.checked_add(offset)
        .ok_or_else(|| CompileError::Backend(format!("linear solve {kind} register overflow")))
}

fn stack_element_byte_offset(element: usize, kind: &str) -> Result<i32, CompileError> {
    element
        .checked_mul(std::mem::size_of::<f64>())
        .and_then(|offset| i32::try_from(offset).ok())
        .ok_or_else(|| CompileError::Backend(format!("{kind} stack offset exceeds i32")))
}

fn checked_f64_stack_bytes(count: usize, message: &str) -> Result<u32, CompileError> {
    count
        .checked_mul(std::mem::size_of::<f64>())
        .and_then(|bytes| u32::try_from(bytes).ok())
        .ok_or_else(|| CompileError::Backend(message.to_string()))
}

fn fold_index_constants(
    domain: &rumoca_core::StructuredIndexDomain,
    extents: &[usize],
    strides: &[usize],
    ordinal: usize,
) -> Vec<f64> {
    domain
        .binders
        .iter()
        .zip(extents.iter().copied())
        .zip(strides.iter().copied())
        .map(|((binder, extent), stride)| {
            let position = (ordinal / stride) % extent;
            (position as i64 * binder.step + binder.lower) as f64
        })
        .collect()
}

fn conditional_capture_range(operation: &LinearOp) -> Option<(usize, usize)> {
    match operation {
        LinearOp::LoadFunctionConditionalCapture { index, .. } => Some((*index, 1)),
        LinearOp::LoadFunctionConditionalCaptureRange {
            index_start, count, ..
        } => Some((*index_start, *count)),
        _ => None,
    }
}

fn is_fold_output(operation: &LinearOp) -> bool {
    matches!(
        operation,
        LinearOp::StoreOutput { .. }
            | LinearOp::StoreOutputRange { .. }
            | LinearOp::StoreOutputFoldTensorUpdate { .. }
            | LinearOp::StoreOutputFunctionFold { .. }
    )
}

fn checked_fold_output_cursor(cursor: usize, count: usize) -> Result<usize, CompileError> {
    checked_usize_add(cursor, count, "function-fold output cursor overflow")
}

fn checked_usize_add(lhs: usize, rhs: usize, message: &str) -> Result<usize, CompileError> {
    lhs.checked_add(rhs)
        .ok_or_else(|| CompileError::Backend(message.to_string()))
}

fn tensor_output_count(dimensions: &[u32], lanes: usize) -> Result<usize, CompileError> {
    dimensions
        .iter()
        .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
        .and_then(|count| count.checked_mul(lanes))
        .ok_or_else(|| {
            CompileError::Backend("function-fold aggregate output count overflow".to_string())
        })
}

// SPEC_0021: exhaustive classification of the complete LinearOp row vocabulary.
#[expect(
    clippy::too_many_lines,
    clippy::excessive_nesting,
    reason = "row planning must classify every LinearOp variant in one dispatch"
)]
fn plan_row(row: &[LinearOp]) -> Result<RowPlan, CompileError> {
    let mut reg_count = 0usize;
    let input_requirements = input_requirements_for_linear_ops(row)?;
    for op in row {
        if let Some(index) = max_reg_index(op.clone())? {
            reg_count = reg_count.max(index.checked_add(1).ok_or_else(|| {
                CompileError::Backend("compiled row register count overflow".to_string())
            })?);
        }
    }
    let mut defined = checked_vec_with_capacity(reg_count, "defined register flags")?;
    defined.resize(reg_count, false);
    for op in row {
        validate_row_sources(&defined, op.clone())?;
        if let Some(dst) = dst_reg(op.clone()) {
            let count = match op {
                LinearOp::FunctionFold { program, .. }
                | LinearOp::GuardedFunctionFold { program, .. } => program.carried_count,
                LinearOp::FunctionConditional { program, .. } => program.result_count,
                LinearOp::PureCall { site, .. } => site.output_scalar_count().ok_or_else(|| {
                    CompileError::Backend("typed pure-call output width overflows".to_string())
                })?,
                LinearOp::PureCallObservation { site, .. } => site.output_scalar_count(),
                LinearOp::PureCallDirectional { site, .. } => {
                    site.output_scalar_count().ok_or_else(|| {
                        CompileError::Backend(
                            "typed directional output width overflows".to_string(),
                        )
                    })?
                }
                LinearOp::MatrixMultiply {
                    rows,
                    columns,
                    lanes,
                    ..
                } => rows.saturating_mul(*columns).saturating_mul(*lanes),
                LinearOp::TensorBinary { count, lanes, .. }
                | LinearOp::TensorIntegerPower { count, lanes, .. } => count.saturating_mul(*lanes),
                LinearOp::TensorCross { lanes, .. } => 3usize.saturating_mul(*lanes),
                LinearOp::TensorTranspose {
                    rows,
                    columns,
                    element_width,
                    lanes,
                    ..
                } => rows
                    .saturating_mul(*columns)
                    .saturating_mul(*element_width)
                    .saturating_mul(*lanes),
                LinearOp::TensorConcatenate {
                    dimensions, lanes, ..
                } => dimensions.iter().fold(*lanes, |count, extent| {
                    count.saturating_mul(*extent as usize)
                }),
                LinearOp::TensorUpdate {
                    dimensions, lanes, ..
                } => dimensions.iter().fold(*lanes, |count, extent| {
                    count.saturating_mul(*extent as usize)
                }),
                LinearOp::TensorFill { count, lanes, .. } => count.saturating_mul(*lanes),
                LinearOp::TensorIdentity { size, lanes, .. } => {
                    size.saturating_mul(*size).saturating_mul(*lanes)
                }
                LinearOp::TensorLoad { count, lanes, .. } => count.saturating_mul(*lanes),
                _ => 1,
            };
            defined[dst..dst + count].fill(true);
        }
    }
    // Collect every checked output projection in order and keep compute ops as
    // the body. Compact ranges remain one Solve op until this final native
    // row-plan boundary, where target output slots become explicit.
    let mut output_srcs = Vec::new();
    let mut body: Vec<LinearOp> = Vec::with_capacity(row.len());
    for op in row {
        match op {
            LinearOp::StoreOutput { src } => output_srcs.push(*src as usize),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => {
                if *count == 0 {
                    return Err(CompileError::Backend(
                        "compiled row has an empty StoreOutputRange".to_string(),
                    ));
                }
                for ordinal in 0..*count {
                    output_srcs.push(checked_strided_register(
                        *start,
                        ordinal,
                        *stride,
                        "output range",
                    )? as usize);
                }
            }
            _ => body.push(op.clone()),
        }
    }
    if output_srcs.is_empty() {
        return Err(CompileError::Backend(
            "compiled row is missing an output projection".to_string(),
        ));
    }
    let output_srcs = output_srcs.into_boxed_slice();

    if body.iter().cloned().all(is_simple_linear_op) {
        #[cfg(test)]
        let mut ops = checked_vec_with_capacity(body.len(), "simple runtime ops")?;
        #[cfg(test)]
        for op in body.iter().cloned() {
            ops.push(lower_simple_op(op)?);
        }
        return Ok(RowPlan::Simple(SimpleRowPlan {
            #[cfg(test)]
            ops: ops.into_boxed_slice(),
            reg_count,
            output_srcs,
            input_requirements,
        }));
    }

    Ok(RowPlan::General(GeneralRowPlan {
        #[cfg(test)]
        ops: body.into_boxed_slice(),
        reg_count,
        output_srcs,
        input_requirements,
    }))
}

fn chunkable_op(op: LinearOp) -> bool {
    matches!(
        op,
        LinearOp::Const { .. }
            | LinearOp::LoadTime { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::Move { .. }
            | LinearOp::DotProduct { .. }
            | LinearOp::Unary { .. }
            | LinearOp::Binary { .. }
            | LinearOp::Compare { .. }
            | LinearOp::Select { .. }
            | LinearOp::StoreOutput { .. }
    )
}

fn is_simple_linear_op(op: LinearOp) -> bool {
    !matches!(
        op,
        LinearOp::LoadSeed { .. }
            | LinearOp::LoadIndexedP { .. }
            | LinearOp::LoadIndexedRegister { .. }
            | LinearOp::LoadIndexedFoldCarried { .. }
            | LinearOp::LoadIndexedFoldCapture { .. }
            | LinearOp::LoadIndexedSeed { .. }
            | LinearOp::LoadFoldCarried { .. }
            | LinearOp::LoadFoldIndex { .. }
            | LinearOp::LoadFoldCapture { .. }
            | LinearOp::LoadFunctionConditionalCapture { .. }
            | LinearOp::LoadFunctionConditionalCaptureRange { .. }
            | LinearOp::FunctionFold { .. }
            | LinearOp::GuardedFunctionFold { .. }
            | LinearOp::FunctionConditional { .. }
            | LinearOp::PureCall { .. }
            | LinearOp::PureCallObservation { .. }
            | LinearOp::PureCallDirectional { .. }
            | LinearOp::Move { .. }
            | LinearOp::LinearSolveComponent { .. }
            | LinearOp::DotProduct { .. }
            | LinearOp::MatrixMultiply { .. }
            | LinearOp::TensorBinary { .. }
            | LinearOp::TensorIntegerPower { .. }
            | LinearOp::TensorCross { .. }
            | LinearOp::TensorTranspose { .. }
            | LinearOp::TensorConcatenate { .. }
            | LinearOp::TensorUpdate { .. }
            | LinearOp::TensorFill { .. }
            | LinearOp::TensorIdentity { .. }
            | LinearOp::TensorLoad { .. }
            | LinearOp::TableBounds { .. }
            | LinearOp::TableLookup { .. }
            | LinearOp::TableLookupSlope { .. }
            | LinearOp::TableNextEvent { .. }
            | LinearOp::RandomInitialState { .. }
            | LinearOp::RandomResult { .. }
            | LinearOp::RandomState { .. }
            | LinearOp::ImpureRandomInit { .. }
            | LinearOp::ImpureRandom { .. }
            | LinearOp::ImpureRandomInteger { .. }
            | LinearOp::StoreOutputFoldTensorUpdate { .. }
            | LinearOp::StoreOutputFunctionFold { .. }
            | LinearOp::StoreOutputRange { .. }
            | LinearOp::StoreOutput { .. }
    )
}

#[cfg(test)]
fn lower_simple_op(op: LinearOp) -> Result<SimpleOp, CompileError> {
    match op {
        LinearOp::PureCallObservation { .. } => Err(CompileError::Backend(
            "assertion observation is outside the simple row contract".to_string(),
        )),
        LinearOp::Const { dst, value } => Ok(SimpleOp::Const { dst, value }),
        LinearOp::LoadTime { dst } => Ok(SimpleOp::LoadTime { dst }),
        LinearOp::LoadY { dst, index } => Ok(SimpleOp::LoadY {
            dst,
            index: lower_runtime_index(index, "LoadY")?,
        }),
        LinearOp::LoadP { dst, index } => Ok(SimpleOp::LoadP {
            dst,
            index: lower_runtime_index(index, "LoadP")?,
        }),
        LinearOp::Unary { dst, op, arg } => Ok(SimpleOp::Unary { dst, op, arg }),
        LinearOp::Binary { dst, op, lhs, rhs } => Ok(SimpleOp::Binary { dst, op, lhs, rhs }),
        LinearOp::Compare { dst, op, lhs, rhs } => Ok(SimpleOp::Compare { dst, op, lhs, rhs }),
        LinearOp::Select {
            dst,
            cond,
            if_true,
            if_false,
        } => Ok(SimpleOp::Select {
            dst,
            cond,
            if_true,
            if_false,
        }),
        LinearOp::LoadSeed { .. }
        | LinearOp::LoadIndexedP { .. }
        | LinearOp::LoadIndexedRegister { .. }
        | LinearOp::LoadIndexedFoldCarried { .. }
        | LinearOp::LoadIndexedFoldCapture { .. }
        | LinearOp::LoadIndexedSeed { .. }
        | LinearOp::LoadFoldCarried { .. }
        | LinearOp::LoadFoldIndex { .. }
        | LinearOp::LoadFoldCapture { .. }
        | LinearOp::LoadFunctionConditionalCapture { .. }
        | LinearOp::LoadFunctionConditionalCaptureRange { .. }
        | LinearOp::FunctionFold { .. }
        | LinearOp::GuardedFunctionFold { .. }
        | LinearOp::FunctionConditional { .. }
        | LinearOp::PureCall { .. }
        | LinearOp::PureCallDirectional { .. }
        | LinearOp::Move { .. }
        | LinearOp::LinearSolveComponent { .. }
        | LinearOp::DotProduct { .. }
        | LinearOp::MatrixMultiply { .. }
        | LinearOp::TensorBinary { .. }
        | LinearOp::TensorIntegerPower { .. }
        | LinearOp::TensorCross { .. }
        | LinearOp::TensorTranspose { .. }
        | LinearOp::TensorConcatenate { .. }
        | LinearOp::TensorUpdate { .. }
        | LinearOp::TensorFill { .. }
        | LinearOp::TensorIdentity { .. }
        | LinearOp::TensorLoad { .. }
        | LinearOp::TableBounds { .. }
        | LinearOp::TableLookup { .. }
        | LinearOp::TableLookupSlope { .. }
        | LinearOp::TableNextEvent { .. }
        | LinearOp::RandomInitialState { .. }
        | LinearOp::RandomResult { .. }
        | LinearOp::RandomState { .. }
        | LinearOp::ImpureRandomInit { .. }
        | LinearOp::ImpureRandom { .. }
        | LinearOp::ImpureRandomInteger { .. }
        | LinearOp::StoreOutputFoldTensorUpdate { .. }
        | LinearOp::StoreOutputFunctionFold { .. }
        | LinearOp::StoreOutputRange { .. }
        | LinearOp::StoreOutput { .. } => Err(CompileError::Backend(
            "attempted to lower non-simple runtime op onto the simple row path".to_string(),
        )),
    }
}

#[cfg(test)]
fn lower_runtime_index(index: usize, kind: &str) -> Result<u32, CompileError> {
    u32::try_from(index)
        .map_err(|_| CompileError::Backend(format!("{kind} index exceeds u32 runtime plan")))
}

fn checked_strided_register(
    start: u32,
    term: usize,
    stride: usize,
    kind: &str,
) -> Result<u32, CompileError> {
    let offset = term
        .checked_mul(stride)
        .and_then(|offset| u32::try_from(offset).ok())
        .ok_or_else(|| CompileError::Backend(format!("{kind} register offset overflows u32")))?;
    start
        .checked_add(offset)
        .ok_or_else(|| CompileError::Backend(format!("{kind} register index overflows u32")))
}

// SPEC_0021: exhaustive register-footprint dispatch over every LinearOp variant.
#[expect(
    clippy::too_many_lines,
    clippy::excessive_nesting,
    reason = "one exhaustive dispatch proves the register footprint of every LinearOp"
)]
fn max_reg_index(op: LinearOp) -> Result<Option<usize>, CompileError> {
    match op {
        LinearOp::Const { dst, .. }
        | LinearOp::LoadTime { dst }
        | LinearOp::LoadY { dst, .. }
        | LinearOp::LoadP { dst, .. }
        | LinearOp::LoadSeed { dst, .. }
        | LinearOp::LoadFoldCarried { dst, .. }
        | LinearOp::LoadFoldIndex { dst, .. }
        | LinearOp::LoadFoldCapture { dst, .. }
        | LinearOp::LoadFunctionConditionalCapture { dst, .. }
        | LinearOp::TableBounds { dst, .. }
        | LinearOp::TableLookup { dst, .. }
        | LinearOp::TableLookupSlope { dst, .. }
        | LinearOp::TableNextEvent { dst, .. } => Ok(Some(dst as usize)),
        LinearOp::LoadFunctionConditionalCaptureRange {
            dst_start, count, ..
        } => Ok(Some(checked_range_last_reg(
            dst_start,
            count,
            "function conditional capture range destination",
        )? as usize)),
        LinearOp::LoadIndexedP { dst, index, .. }
        | LinearOp::LoadIndexedSeed { dst, index, .. } => Ok(Some(dst.max(index) as usize)),
        LinearOp::LoadIndexedRegister {
            dst,
            base,
            stride,
            dimensions,
            indices,
        } => {
            let count = dimensions
                .iter()
                .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))
                .ok_or_else(|| {
                    CompileError::Backend("runtime tensor projection extent overflow".to_string())
                })?;
            let mut last = dst.max(checked_strided_register(
                base,
                count.saturating_sub(1),
                stride,
                "runtime tensor projection source",
            )?);
            for index in indices {
                if let rumoca_ir_solve::TensorIndex::Runtime(register) = index {
                    last = last.max(register);
                }
            }
            Ok(Some(last as usize))
        }
        LinearOp::LoadIndexedFoldCarried { dst, indices, .. }
        | LinearOp::LoadIndexedFoldCapture { dst, indices, .. } => {
            let mut last = dst;
            for index in indices {
                if let rumoca_ir_solve::TensorIndex::Runtime(register) = index {
                    last = last.max(register);
                }
            }
            Ok(Some(last as usize))
        }
        LinearOp::RandomInitialState {
            dst,
            local_seed,
            global_seed,
            ..
        } => Ok(Some(dst.max(local_seed).max(global_seed) as usize)),
        LinearOp::RandomResult {
            dst,
            state_start,
            state_len,
            ..
        }
        | LinearOp::RandomState {
            dst,
            state_start,
            state_len,
            ..
        } => Ok(Some(dst.max(checked_range_last_reg(
            state_start,
            state_len,
            "random state",
        )?) as usize)),
        LinearOp::ImpureRandomInit { dst, seed } => Ok(Some(dst.max(seed) as usize)),
        LinearOp::ImpureRandom { dst, id, .. } => Ok(Some(dst.max(id) as usize)),
        LinearOp::ImpureRandomInteger {
            dst,
            id,
            imin,
            imax,
            ..
        } => Ok(Some(dst.max(id).max(imin).max(imax) as usize)),
        LinearOp::Move { dst, src } => Ok(Some(dst.max(src) as usize)),
        LinearOp::LinearSolveComponent {
            dst,
            matrix_start,
            rhs_start,
            n,
            ..
        } => Ok(Some(
            dst.max(checked_range_last_reg(
                matrix_start,
                checked_square_len(n, "linear solve matrix")?,
                "linear solve matrix",
            )?)
            .max(checked_range_last_reg(rhs_start, n, "linear solve rhs")?) as usize,
        )),
        LinearOp::DotProduct {
            dst,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
        } => {
            let last = count.saturating_sub(1);
            let lhs = checked_strided_register(lhs_start, last, lhs_stride, "dot lhs")?;
            let rhs = checked_strided_register(rhs_start, last, rhs_stride, "dot rhs")?;
            Ok(Some(dst.max(lhs).max(rhs) as usize))
        }
        LinearOp::MatrixMultiply {
            dst_start,
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes,
        } => {
            let output = rows
                .checked_mul(columns)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("matrix multiply output range overflow".to_string())
                })?;
            let lhs = rows
                .checked_mul(inner)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("matrix multiply lhs range overflow".to_string())
                })?;
            let rhs = inner
                .checked_mul(columns)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("matrix multiply rhs range overflow".to_string())
                })?;
            Ok(Some(
                checked_range_last_reg(dst_start, output, "matrix multiply output")?
                    .max(checked_range_last_reg(
                        lhs_start,
                        lhs,
                        "matrix multiply lhs",
                    )?)
                    .max(checked_range_last_reg(
                        rhs_start,
                        rhs,
                        "matrix multiply rhs",
                    )?) as usize,
            ))
        }
        LinearOp::TensorIntegerPower {
            dst_start,
            src_start,
            count,
            lanes,
            ..
        } => {
            let width = count.checked_mul(lanes).ok_or_else(|| {
                CompileError::Backend("tensor integer power range overflow".to_string())
            })?;
            Ok(Some(
                checked_range_last_reg(dst_start, width, "tensor integer power output")?.max(
                    checked_range_last_reg(src_start, width, "tensor integer power source")?,
                ) as usize,
            ))
        }
        LinearOp::TensorBinary {
            dst_start,
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
            ..
        } => {
            let output_count = count.checked_mul(lanes).ok_or_else(|| {
                CompileError::Backend("tensor binary output range overflow".to_string())
            })?;
            let source_last = |start, stride, kind| {
                let element_offset = count
                    .saturating_sub(1)
                    .checked_mul(stride)
                    .and_then(|offset| offset.checked_mul(lanes))
                    .and_then(|offset| offset.checked_add(lanes.saturating_sub(1)))
                    .ok_or_else(|| CompileError::Backend(format!("{kind} range overflow")))?;
                checked_reg_offset(start, element_offset, kind)
            };
            Ok(Some(
                checked_range_last_reg(dst_start, output_count, "tensor binary output")?
                    .max(source_last(lhs_start, lhs_stride, "tensor binary lhs")?)
                    .max(source_last(rhs_start, rhs_stride, "tensor binary rhs")?)
                    as usize,
            ))
        }
        LinearOp::TensorCross {
            dst_start,
            lhs_start,
            rhs_start,
            lanes,
        } => {
            let count = 3usize.checked_mul(lanes).ok_or_else(|| {
                CompileError::Backend("tensor cross product range overflow".to_string())
            })?;
            Ok(Some(
                checked_range_last_reg(dst_start, count, "tensor cross product output")?
                    .max(checked_range_last_reg(
                        lhs_start,
                        count,
                        "tensor cross product lhs",
                    )?)
                    .max(checked_range_last_reg(
                        rhs_start,
                        count,
                        "tensor cross product rhs",
                    )?) as usize,
            ))
        }
        LinearOp::TensorTranspose {
            dst_start,
            src_start,
            rows,
            columns,
            element_width,
            lanes,
        } => {
            let count = rows
                .checked_mul(columns)
                .and_then(|count| count.checked_mul(element_width))
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("tensor transpose range overflow".to_string())
                })?;
            Ok(Some(
                checked_range_last_reg(dst_start, count, "tensor transpose output")?.max(
                    checked_range_last_reg(src_start, count, "tensor transpose source")?,
                ) as usize,
            ))
        }
        LinearOp::TensorConcatenate {
            dst_start,
            sources,
            dimensions,
            lanes,
            ..
        } => {
            let output_count = dimensions
                .iter()
                .try_fold(lanes, |count, extent| count.checked_mul(*extent as usize))
                .ok_or_else(|| {
                    CompileError::Backend("tensor concatenate output overflow".to_string())
                })?;
            let mut last =
                checked_range_last_reg(dst_start, output_count, "tensor concatenate output")?;
            for source in sources {
                let count = source
                    .dimensions
                    .iter()
                    .try_fold(lanes, |count, extent| count.checked_mul(*extent as usize))
                    .ok_or_else(|| {
                        CompileError::Backend("tensor concatenate source overflow".to_string())
                    })?;
                last = last.max(checked_range_last_reg(
                    source.start,
                    count,
                    "tensor concatenate source",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::TensorUpdate {
            dst_start,
            base_start,
            value_start,
            dimensions,
            subscripts,
            lanes,
        } => {
            let output_count = dimensions
                .iter()
                .try_fold(lanes, |count, extent| count.checked_mul(*extent as usize))
                .ok_or_else(|| CompileError::Backend("tensor update output overflow".into()))?;
            let mut last =
                checked_range_last_reg(dst_start, output_count, "tensor update output")?.max(
                    checked_range_last_reg(base_start, output_count, "tensor update base")?,
                );
            let mut value_count = lanes;
            for (&extent, subscript) in dimensions.iter().zip(subscripts.iter()) {
                match subscript {
                    rumoca_ir_solve::TensorUpdateSubscript::Whole => {
                        value_count =
                            value_count.checked_mul(extent as usize).ok_or_else(|| {
                                CompileError::Backend("tensor update value overflow".into())
                            })?;
                    }
                    rumoca_ir_solve::TensorUpdateSubscript::Index(
                        rumoca_ir_solve::TensorIndex::Runtime(register),
                    ) => last = last.max(*register),
                    rumoca_ir_solve::TensorUpdateSubscript::Index(
                        rumoca_ir_solve::TensorIndex::Constant(_),
                    ) => {}
                    rumoca_ir_solve::TensorUpdateSubscript::Slice { start, dimensions } => {
                        let count = dimensions
                            .iter()
                            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
                            .ok_or_else(|| {
                                CompileError::Backend("tensor update slice overflow".into())
                            })?;
                        last = last.max(checked_range_last_reg(
                            *start,
                            count,
                            "tensor update slice",
                        )?);
                        value_count = value_count.checked_mul(count).ok_or_else(|| {
                            CompileError::Backend("tensor update sliced value overflow".into())
                        })?;
                    }
                }
            }
            last = last.max(checked_range_last_reg(
                value_start,
                value_count,
                "tensor update value",
            )?);
            Ok(Some(last as usize))
        }
        LinearOp::TensorFill {
            dst_start,
            value_start,
            count,
            lanes,
        } => Ok(Some(
            checked_range_last_reg(
                dst_start,
                count
                    .checked_mul(lanes)
                    .ok_or_else(|| CompileError::Backend("tensor fill overflow".into()))?,
                "tensor fill output",
            )?
            .max(checked_range_last_reg(
                value_start,
                lanes,
                "tensor fill value",
            )?) as usize,
        )),
        LinearOp::TensorIdentity {
            dst_start,
            size,
            lanes,
        } => Ok(Some(checked_range_last_reg(
            dst_start,
            size.checked_mul(size)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| CompileError::Backend("tensor identity overflow".into()))?,
            "tensor identity output",
        )? as usize)),
        LinearOp::TensorLoad {
            dst_start,
            count,
            lanes,
            ..
        } => Ok(Some(checked_range_last_reg(
            dst_start,
            count
                .checked_mul(lanes)
                .ok_or_else(|| CompileError::Backend("tensor load overflow".into()))?,
            "tensor load output",
        )? as usize)),
        LinearOp::Unary { dst, arg, .. } => Ok(Some((dst.max(arg)) as usize)),
        LinearOp::Binary { dst, lhs, rhs, .. } | LinearOp::Compare { dst, lhs, rhs, .. } => {
            Ok(Some(dst.max(lhs).max(rhs) as usize))
        }
        LinearOp::Select {
            dst,
            cond,
            if_true,
            if_false,
        } => Ok(Some(dst.max(cond).max(if_true).max(if_false) as usize)),
        LinearOp::FunctionFold {
            dst_start,
            initial_start,
            capture_start,
            program,
        } => {
            let output =
                checked_range_last_reg(dst_start, program.carried_count, "function fold output")?;
            let initial = checked_range_last_reg(
                initial_start,
                program.carried_count,
                "function fold initial",
            )?;
            let mut last = output.max(initial);
            if program.capture_count != 0 {
                last = last.max(checked_range_last_reg(
                    capture_start,
                    program.capture_count,
                    "function fold capture",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::GuardedFunctionFold {
            dst_start,
            initial_start,
            capture_start,
            activation,
            program,
        } => {
            let output = checked_range_last_reg(
                dst_start,
                program.carried_count,
                "guarded function fold output",
            )?;
            let initial = checked_range_last_reg(
                initial_start,
                program.carried_count,
                "guarded function fold initial",
            )?;
            let mut last = output.max(initial).max(activation);
            if program.capture_count != 0 {
                last = last.max(checked_range_last_reg(
                    capture_start,
                    program.capture_count,
                    "guarded function fold capture",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::FunctionConditional {
            dst_start,
            capture_start,
            program,
        } => {
            let mut last = checked_range_last_reg(
                dst_start,
                program.result_count,
                "function conditional output",
            )?;
            if program.capture_count != 0 {
                last = last.max(checked_range_last_reg(
                    capture_start,
                    program.capture_count,
                    "function conditional capture",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::StoreOutputFoldTensorUpdate {
            dimensions,
            updates,
            nodes,
            lanes,
            ..
        } => {
            let mut last = 0;
            for update in updates {
                let value_count = update.value_count(&dimensions).ok_or_else(|| {
                    CompileError::Backend("tensor update value extent overflow".to_string())
                })?;
                let value_last = checked_strided_register(
                    update.value_start,
                    value_count.saturating_sub(1),
                    update.value_stride,
                    "tensor update value",
                )?
                .checked_add(u32::try_from(lanes.saturating_sub(1)).map_err(|_| {
                    CompileError::Backend("tensor update lane exceeds u32".to_string())
                })?)
                .ok_or_else(|| {
                    CompileError::Backend("tensor update value register overflow".to_string())
                })?;
                last = last.max(value_last);
                if let Some(coordinate) = update.last_coordinate_register() {
                    last = last.max(coordinate);
                }
                if let Some(condition) = update.condition {
                    last = last.max(condition);
                }
            }
            for node in nodes {
                if let rumoca_ir_solve::FoldTensorNode::Select { condition, .. } = node {
                    last = last.max(condition);
                }
            }
            Ok(Some(last as usize))
        }
        LinearOp::StoreOutputFunctionFold {
            initial,
            capture_start,
            program,
            condition,
            ..
        } => {
            let mut last = 0;
            for source in initial {
                if let rumoca_ir_solve::FoldInitialSource::Registers { start, count } = source
                    && count != 0
                {
                    last = last.max(checked_range_last_reg(
                        start,
                        count,
                        "nested function fold initial",
                    )?);
                }
            }
            if program.capture_count != 0 {
                last = last.max(checked_range_last_reg(
                    capture_start,
                    program.capture_count,
                    "nested function fold capture",
                )?);
            }
            if let Some(condition) = condition {
                last = last.max(condition);
            }
            Ok(Some(last as usize))
        }
        LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } => Ok(Some(checked_strided_register(
            start,
            count.saturating_sub(1),
            stride,
            "output range",
        )? as usize)),
        LinearOp::PureCall {
            dst_start,
            input_starts,
            site,
        } => {
            let output_count = site.output_scalar_count().ok_or_else(|| {
                CompileError::Backend("typed pure-call output width overflows".to_string())
            })?;
            let mut last = checked_range_last_reg(dst_start, output_count, "pure call output")?;
            for (start, value_type) in input_starts.iter().zip(site.inputs()) {
                last = last.max(checked_range_last_reg(
                    *start,
                    value_type.scalar_count() as usize,
                    "pure call input",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::PureCallObservation {
            dst_start,
            input_starts,
            site,
        } => {
            let mut last = checked_range_last_reg(
                dst_start,
                site.output_scalar_count(),
                "assertion observation output",
            )?;
            for (start, value_type) in input_starts.iter().zip(site.value_site().inputs()) {
                last = last.max(checked_range_last_reg(
                    *start,
                    value_type.scalar_count() as usize,
                    "assertion observation input",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::PureCallDirectional {
            dst_start,
            input_starts,
            site,
        } => {
            let output_count = site.output_scalar_count().ok_or_else(|| {
                CompileError::Backend(
                    "typed directional pure-call output width overflows".to_string(),
                )
            })?;
            let mut last =
                checked_range_last_reg(dst_start, output_count, "directional pure call output")?;
            for (start, value_type) in input_starts.iter().zip(site.inputs()) {
                last = last.max(checked_range_last_reg(
                    *start,
                    value_type.scalar_count() as usize,
                    "directional pure call input",
                )?);
            }
            Ok(Some(last as usize))
        }
        LinearOp::StoreOutput { src } => Ok(Some(src as usize)),
    }
}

fn checked_square_len(n: usize, kind: &str) -> Result<usize, CompileError> {
    n.checked_mul(n)
        .ok_or_else(|| CompileError::Backend(format!("{kind} size overflow")))
}

fn checked_range_last_reg(base: u32, count: usize, kind: &str) -> Result<u32, CompileError> {
    let Some(offset) = count.checked_sub(1) else {
        return Ok(base);
    };
    checked_reg_offset(base, offset, kind)
}

fn dst_reg(op: LinearOp) -> Option<usize> {
    match op {
        LinearOp::Const { dst, .. }
        | LinearOp::LoadTime { dst }
        | LinearOp::LoadY { dst, .. }
        | LinearOp::LoadP { dst, .. }
        | LinearOp::LoadSeed { dst, .. }
        | LinearOp::LoadFoldCarried { dst, .. }
        | LinearOp::LoadFoldIndex { dst, .. }
        | LinearOp::LoadFoldCapture { dst, .. }
        | LinearOp::LoadFunctionConditionalCapture { dst, .. }
        | LinearOp::TableBounds { dst, .. }
        | LinearOp::TableLookup { dst, .. }
        | LinearOp::TableLookupSlope { dst, .. }
        | LinearOp::TableNextEvent { dst, .. }
        | LinearOp::RandomInitialState { dst, .. }
        | LinearOp::RandomResult { dst, .. }
        | LinearOp::RandomState { dst, .. }
        | LinearOp::ImpureRandomInit { dst, .. }
        | LinearOp::ImpureRandom { dst, .. }
        | LinearOp::ImpureRandomInteger { dst, .. }
        | LinearOp::Move { dst, .. }
        | LinearOp::LinearSolveComponent { dst, .. }
        | LinearOp::DotProduct { dst, .. }
        | LinearOp::Unary { dst, .. }
        | LinearOp::Binary { dst, .. }
        | LinearOp::Compare { dst, .. }
        | LinearOp::LoadIndexedP { dst, .. }
        | LinearOp::LoadIndexedRegister { dst, .. }
        | LinearOp::LoadIndexedFoldCarried { dst, .. }
        | LinearOp::LoadIndexedFoldCapture { dst, .. }
        | LinearOp::LoadIndexedSeed { dst, .. }
        | LinearOp::Select { dst, .. } => Some(dst as usize),
        LinearOp::LoadFunctionConditionalCaptureRange { dst_start, .. } => Some(dst_start as usize),
        LinearOp::FunctionFold { dst_start, .. }
        | LinearOp::GuardedFunctionFold { dst_start, .. }
        | LinearOp::FunctionConditional { dst_start, .. }
        | LinearOp::PureCall { dst_start, .. }
        | LinearOp::PureCallObservation { dst_start, .. }
        | LinearOp::PureCallDirectional { dst_start, .. }
        | LinearOp::MatrixMultiply { dst_start, .. }
        | LinearOp::TensorBinary { dst_start, .. }
        | LinearOp::TensorIntegerPower { dst_start, .. }
        | LinearOp::TensorCross { dst_start, .. } => Some(dst_start as usize),
        LinearOp::TensorTranspose { dst_start, .. } => Some(dst_start as usize),
        LinearOp::TensorConcatenate { dst_start, .. }
        | LinearOp::TensorUpdate { dst_start, .. }
        | LinearOp::TensorFill { dst_start, .. }
        | LinearOp::TensorIdentity { dst_start, .. }
        | LinearOp::TensorLoad { dst_start, .. } => Some(dst_start as usize),
        LinearOp::StoreOutputFoldTensorUpdate { .. }
        | LinearOp::StoreOutputFunctionFold { .. }
        | LinearOp::StoreOutputRange { .. }
        | LinearOp::StoreOutput { .. } => None,
    }
}

// SPEC_0021: exhaustive source-validation dispatch over every LinearOp variant.
#[expect(
    clippy::too_many_lines,
    clippy::excessive_nesting,
    reason = "one exhaustive dispatch validates every LinearOp source contract"
)]
fn validate_row_sources(defined: &[bool], op: LinearOp) -> Result<(), CompileError> {
    match op {
        LinearOp::PureCallObservation {
            input_starts, site, ..
        } => {
            if input_starts.len() != site.value_site().inputs().len() {
                return Err(CompileError::Backend(
                    "assertion observation input ABI mismatch".to_string(),
                ));
            }
            for (start, value_type) in input_starts.iter().zip(site.value_site().inputs()) {
                validate_reg_range_defined(defined, *start, value_type.scalar_count() as usize)?;
            }
            Ok(())
        }
        LinearOp::PureCall {
            input_starts, site, ..
        } => {
            if input_starts.len() != site.inputs().len() {
                return Err(CompileError::Backend(
                    "typed pure-call input ABI mismatch".to_string(),
                ));
            }
            for (start, value_type) in input_starts.iter().zip(site.inputs()) {
                validate_reg_range_defined(defined, *start, value_type.scalar_count() as usize)?;
            }
            Ok(())
        }
        LinearOp::PureCallDirectional {
            input_starts, site, ..
        } => {
            if input_starts.len() != site.inputs().len() {
                return Err(CompileError::Backend(
                    "typed directional pure-call input ABI mismatch".to_string(),
                ));
            }
            for (start, value_type) in input_starts.iter().zip(site.inputs()) {
                validate_reg_range_defined(defined, *start, value_type.scalar_count() as usize)?;
            }
            Ok(())
        }
        LinearOp::LoadIndexedP { index, .. } | LinearOp::LoadIndexedSeed { index, .. } => {
            validate_reg_defined(defined, index)
        }
        LinearOp::LoadIndexedRegister {
            base,
            stride,
            dimensions,
            indices,
            ..
        } => {
            let count = dimensions
                .iter()
                .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))
                .ok_or_else(|| {
                    CompileError::Backend("runtime tensor projection extent overflow".to_string())
                })?;
            for offset in 0..count {
                validate_reg_defined(
                    defined,
                    checked_strided_register(
                        base,
                        offset,
                        stride,
                        "runtime tensor projection source",
                    )?,
                )?;
            }
            for index in indices {
                if let rumoca_ir_solve::TensorIndex::Runtime(register) = index {
                    validate_reg_defined(defined, register)?;
                }
            }
            Ok(())
        }
        LinearOp::LoadIndexedFoldCarried { indices, .. }
        | LinearOp::LoadIndexedFoldCapture { indices, .. } => {
            for index in indices {
                if let rumoca_ir_solve::TensorIndex::Runtime(register) = index {
                    validate_reg_defined(defined, register)?;
                }
            }
            Ok(())
        }
        LinearOp::StoreOutputFoldTensorUpdate {
            dimensions,
            updates,
            nodes,
            lanes,
            ..
        } => {
            for update in updates {
                if let Some(condition) = update.condition {
                    validate_reg_defined(defined, condition)?;
                }
                let value_count = update.value_count(&dimensions).ok_or_else(|| {
                    CompileError::Backend("tensor update value extent overflow".to_string())
                })?;
                for element in 0..value_count {
                    let base = checked_strided_register(
                        update.value_start,
                        element,
                        update.value_stride,
                        "tensor update value",
                    )?;
                    for lane in 0..lanes {
                        validate_reg_defined(
                            defined,
                            base.checked_add(u32::try_from(lane).map_err(|_| {
                                CompileError::Backend("tensor update lane exceeds u32".to_string())
                            })?)
                            .ok_or_else(|| {
                                CompileError::Backend(
                                    "tensor update value register overflow".to_string(),
                                )
                            })?,
                        )?;
                    }
                }
                for (start, count) in update
                    .subscripts
                    .iter()
                    .filter_map(rumoca_ir_solve::TensorUpdateSubscript::runtime_registers)
                {
                    for offset in 0..count {
                        validate_reg_defined(
                            defined,
                            checked_reg_offset(start, offset, "tensor update slice index")?,
                        )?;
                    }
                }
            }
            for node in nodes {
                if let rumoca_ir_solve::FoldTensorNode::Select { condition, .. } = node {
                    validate_reg_defined(defined, condition)?;
                }
            }
            Ok(())
        }
        LinearOp::TableBounds { table_id, .. } => validate_reg_defined(defined, table_id),
        LinearOp::TableLookup {
            table_id,
            column,
            input,
            ..
        } => {
            validate_reg_defined(defined, table_id)?;
            validate_reg_defined(defined, column)?;
            validate_reg_defined(defined, input)
        }
        LinearOp::TableLookupSlope {
            table_id,
            column,
            input,
            ..
        } => {
            validate_reg_defined(defined, table_id)?;
            validate_reg_defined(defined, column)?;
            validate_reg_defined(defined, input)
        }
        LinearOp::TableNextEvent { table_id, time, .. } => {
            validate_reg_defined(defined, table_id)?;
            validate_reg_defined(defined, time)
        }
        LinearOp::RandomInitialState {
            local_seed,
            global_seed,
            ..
        } => {
            validate_reg_defined(defined, local_seed)?;
            validate_reg_defined(defined, global_seed)
        }
        LinearOp::RandomResult {
            state_start,
            state_len,
            ..
        }
        | LinearOp::RandomState {
            state_start,
            state_len,
            ..
        } => validate_reg_range_defined(defined, state_start, state_len),
        LinearOp::ImpureRandomInit { seed, .. } => validate_reg_defined(defined, seed),
        LinearOp::ImpureRandom { id, .. } => validate_reg_defined(defined, id),
        LinearOp::ImpureRandomInteger { id, imin, imax, .. } => {
            validate_reg_defined(defined, id)?;
            validate_reg_defined(defined, imin)?;
            validate_reg_defined(defined, imax)
        }
        LinearOp::Move { src, .. } => validate_reg_defined(defined, src),
        LinearOp::LinearSolveComponent {
            matrix_start,
            rhs_start,
            n,
            ..
        } => {
            validate_reg_range_defined(
                defined,
                matrix_start,
                checked_square_len(n, "linear solve matrix")?,
            )?;
            validate_reg_range_defined(defined, rhs_start, n)
        }
        LinearOp::DotProduct {
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            ..
        } => {
            for term in 0..count {
                validate_reg_defined(
                    defined,
                    checked_strided_register(lhs_start, term, lhs_stride, "dot lhs")?,
                )?;
                validate_reg_defined(
                    defined,
                    checked_strided_register(rhs_start, term, rhs_stride, "dot rhs")?,
                )?;
            }
            Ok(())
        }
        LinearOp::MatrixMultiply {
            lhs_start,
            rhs_start,
            rows,
            inner,
            columns,
            lanes,
            ..
        } => {
            let lhs_count = rows
                .checked_mul(inner)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("matrix multiply lhs range overflow".to_string())
                })?;
            let rhs_count = inner
                .checked_mul(columns)
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("matrix multiply rhs range overflow".to_string())
                })?;
            validate_reg_range_defined(defined, lhs_start, lhs_count)?;
            validate_reg_range_defined(defined, rhs_start, rhs_count)
        }
        LinearOp::TensorBinary {
            lhs_start,
            rhs_start,
            count,
            lhs_stride,
            rhs_stride,
            lanes,
            ..
        } => {
            for element in 0..count {
                let lhs = checked_strided_register(
                    lhs_start,
                    element,
                    lhs_stride.saturating_mul(lanes),
                    "tensor binary lhs",
                )?;
                let rhs = checked_strided_register(
                    rhs_start,
                    element,
                    rhs_stride.saturating_mul(lanes),
                    "tensor binary rhs",
                )?;
                validate_reg_range_defined(defined, lhs, lanes)?;
                validate_reg_range_defined(defined, rhs, lanes)?;
            }
            Ok(())
        }
        LinearOp::TensorIntegerPower {
            src_start,
            count,
            lanes,
            ..
        } => {
            let width = count.checked_mul(lanes).ok_or_else(|| {
                CompileError::Backend("tensor integer power range overflow".to_string())
            })?;
            validate_reg_range_defined(defined, src_start, width)
        }
        LinearOp::TensorCross {
            lhs_start,
            rhs_start,
            lanes,
            ..
        } => {
            let count = 3usize.checked_mul(lanes).ok_or_else(|| {
                CompileError::Backend("tensor cross product range overflow".to_string())
            })?;
            validate_reg_range_defined(defined, lhs_start, count)?;
            validate_reg_range_defined(defined, rhs_start, count)
        }
        LinearOp::TensorTranspose {
            src_start,
            rows,
            columns,
            element_width,
            lanes,
            ..
        } => {
            let count = rows
                .checked_mul(columns)
                .and_then(|count| count.checked_mul(element_width))
                .and_then(|count| count.checked_mul(lanes))
                .ok_or_else(|| {
                    CompileError::Backend("tensor transpose range overflow".to_string())
                })?;
            validate_reg_range_defined(defined, src_start, count)
        }
        LinearOp::TensorConcatenate { sources, lanes, .. } => {
            for source in sources {
                let count = source
                    .dimensions
                    .iter()
                    .try_fold(lanes, |count, extent| count.checked_mul(*extent as usize))
                    .ok_or_else(|| {
                        CompileError::Backend("tensor concatenate source overflow".to_string())
                    })?;
                validate_reg_range_defined(defined, source.start, count)?;
            }
            Ok(())
        }
        LinearOp::TensorUpdate {
            base_start,
            value_start,
            dimensions,
            subscripts,
            lanes,
            ..
        } => {
            let output_count = dimensions
                .iter()
                .try_fold(lanes, |count, extent| count.checked_mul(*extent as usize))
                .ok_or_else(|| CompileError::Backend("tensor update output overflow".into()))?;
            validate_reg_range_defined(defined, base_start, output_count)?;
            let mut value_count = lanes;
            for (&extent, subscript) in dimensions.iter().zip(subscripts.iter()) {
                match subscript {
                    rumoca_ir_solve::TensorUpdateSubscript::Whole => {
                        value_count =
                            value_count.checked_mul(extent as usize).ok_or_else(|| {
                                CompileError::Backend("tensor update value overflow".into())
                            })?;
                    }
                    rumoca_ir_solve::TensorUpdateSubscript::Index(
                        rumoca_ir_solve::TensorIndex::Runtime(register),
                    ) => validate_reg_defined(defined, *register)?,
                    rumoca_ir_solve::TensorUpdateSubscript::Index(
                        rumoca_ir_solve::TensorIndex::Constant(_),
                    ) => {}
                    rumoca_ir_solve::TensorUpdateSubscript::Slice { start, dimensions } => {
                        let count = dimensions
                            .iter()
                            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
                            .ok_or_else(|| {
                                CompileError::Backend("tensor update slice overflow".into())
                            })?;
                        validate_reg_range_defined(defined, *start, count)?;
                        value_count = value_count.checked_mul(count).ok_or_else(|| {
                            CompileError::Backend("tensor update sliced value overflow".into())
                        })?;
                    }
                }
            }
            validate_reg_range_defined(defined, value_start, value_count)
        }
        LinearOp::TensorFill {
            value_start, lanes, ..
        } => validate_reg_range_defined(defined, value_start, lanes),
        LinearOp::Unary { arg, .. } => validate_reg_defined(defined, arg),
        LinearOp::Binary { lhs, rhs, .. } | LinearOp::Compare { lhs, rhs, .. } => {
            validate_reg_defined(defined, lhs)?;
            validate_reg_defined(defined, rhs)
        }
        LinearOp::Select {
            cond,
            if_true,
            if_false,
            ..
        } => {
            validate_reg_defined(defined, cond)?;
            validate_reg_defined(defined, if_true)?;
            validate_reg_defined(defined, if_false)
        }
        LinearOp::StoreOutput { src } => validate_reg_defined(defined, src),
        LinearOp::FunctionFold {
            initial_start,
            capture_start,
            program,
            ..
        } => {
            validate_reg_range_defined(defined, initial_start, program.carried_count)?;
            validate_reg_range_defined(defined, capture_start, program.capture_count)
        }
        LinearOp::GuardedFunctionFold {
            initial_start,
            capture_start,
            activation,
            program,
            ..
        } => {
            validate_reg_defined(defined, activation)?;
            validate_reg_range_defined(defined, initial_start, program.carried_count)?;
            validate_reg_range_defined(defined, capture_start, program.capture_count)
        }
        LinearOp::FunctionConditional {
            capture_start,
            program,
            ..
        } => validate_reg_range_defined(defined, capture_start, program.capture_count),
        LinearOp::StoreOutputFunctionFold {
            initial,
            capture_start,
            program,
            condition,
            ..
        } => {
            for source in initial {
                if let rumoca_ir_solve::FoldInitialSource::Registers { start, count } = source {
                    validate_reg_range_defined(defined, start, count)?;
                }
            }
            validate_reg_range_defined(defined, capture_start, program.capture_count)?;
            if let Some(condition) = condition {
                validate_reg_defined(defined, condition)?;
            }
            Ok(())
        }
        LinearOp::Const { .. }
        | LinearOp::LoadTime { .. }
        | LinearOp::LoadY { .. }
        | LinearOp::LoadP { .. }
        | LinearOp::LoadSeed { .. }
        | LinearOp::LoadFoldCarried { .. }
        | LinearOp::LoadFoldIndex { .. }
        | LinearOp::LoadFoldCapture { .. }
        | LinearOp::LoadFunctionConditionalCapture { .. }
        | LinearOp::LoadFunctionConditionalCaptureRange { .. }
        | LinearOp::TensorIdentity { .. }
        | LinearOp::TensorLoad { .. } => Ok(()),
        LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } => {
            for ordinal in 0..count {
                validate_reg_defined(
                    defined,
                    checked_strided_register(start, ordinal, stride, "output range")?,
                )?;
            }
            Ok(())
        }
    }
}

fn validate_reg_defined(defined: &[bool], reg: u32) -> Result<(), CompileError> {
    if defined.get(reg as usize).copied().unwrap_or(false) {
        return Ok(());
    }
    Err(CompileError::Backend(format!(
        "compiled row references undefined register r{reg}"
    )))
}

fn validate_reg_range_defined(
    defined: &[bool],
    start: u32,
    count: usize,
) -> Result<(), CompileError> {
    for offset in 0..count {
        validate_reg_defined(defined, checked_reg_offset(start, offset, "source range")?)?;
    }
    Ok(())
}

fn to_backend_err<E: std::fmt::Display>(err: E) -> CompileError {
    CompileError::Backend(err.to_string())
}

#[cfg(test)]
thread_local! {
    static FINALIZATIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// How many JIT module finalizations this thread has run.
#[cfg(test)]
pub(crate) fn take_finalizations() -> usize {
    FINALIZATIONS.with(|count| count.replace(0))
}

// The closure returns cranelift-module's `ModuleError`, whose size this crate
// does not control; boxing it here would only move the allocation.
#[allow(clippy::result_large_err)]
fn finalize_jit_module(module: &mut OwnedJitModule) -> Result<(), CompileError> {
    #[cfg(test)]
    FINALIZATIONS.with(|count| count.set(count.get() + 1));
    define_queued_functions(module)?;
    catch_cranelift_unwind("finalization", || module.finalize_definitions())?
        .map_err(to_backend_err)
}

/// Compile and define a module's queued functions; a Cranelift panic becomes
/// an error here as it does in finalization.
fn define_queued_functions(module: &mut OwnedJitModule) -> Result<(), CompileError> {
    catch_cranelift_unwind("compilation", || module.define_queued())?.map_err(to_backend_err)
}

fn catch_cranelift_unwind<T>(
    operation: &str,
    action: impl FnOnce() -> T,
) -> Result<T, CompileError> {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(action)).map_err(|payload| {
        let detail = payload
            .downcast_ref::<&str>()
            .copied()
            .or_else(|| payload.downcast_ref::<String>().map(String::as_str))
            .unwrap_or("unknown Cranelift panic");
        CompileError::Backend(format!("Cranelift {operation} failed: {detail}"))
    })
}

#[cfg(test)]
mod emit_tests;
#[cfg(test)]
mod fold_tests;
#[cfg(test)]
mod interpreter_tests;

//! Ordered assignment rows compiled over one slot vector: each issued
//! segment commits its targets before the next one reads them.

use super::*;

pub(super) type AssignmentScheduleFn =
    unsafe extern "C" fn(*mut f64, *const f64, f64, *mut NativeScratch) -> u8;

pub(crate) struct CompiledAssignmentSchedule {
    _pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    pub(super) slices: Vec<AssignmentScheduleFn>,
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

/// Operations one native assignment function holds before the next segment
/// starts a new one. Segments are independent programs that commit their
/// targets in order, so a schedule cut between them computes the same values.
/// One function for a whole schedule compiles on one core, and the register
/// allocator's cost grows faster than the function: bounded slices compile
/// together on every core.
pub(super) const ASSIGNMENT_SLICE_OPERATIONS: usize = 4096;

/// How many leading segments of `rows` one native assignment function runs:
/// at least one, at most `segment_limit`, and no segment past the one that
/// reaches [`ASSIGNMENT_SLICE_OPERATIONS`].
pub(super) fn assignment_slice_segments<R: AsRef<[LinearOp]>>(
    rows: &[R],
    segment_limit: usize,
) -> usize {
    let mut operations = 0usize;
    let mut segments = 0usize;
    for row in rows.iter().take(segment_limit) {
        segments += 1;
        operations = operations.saturating_add(row.as_ref().len());
        if operations >= ASSIGNMENT_SLICE_OPERATIONS {
            break;
        }
    }
    segments.max(1).min(rows.len())
}

/// The most segments one native call of a schedule runs. Expanded schedules
/// keep each issued segment's commit boundary, and their source operation
/// counts omit the native work of an expanded conditional, so few of their
/// segments share one native call.
pub(super) fn assignment_slice_segment_limit(expanded: bool) -> usize {
    const EXPANDED_SEGMENTS_PER_SLICE: usize = 4;
    if expanded {
        EXPANDED_SEGMENTS_PER_SLICE
    } else {
        usize::MAX
    }
}

/// The row kind of an assignment schedule: a seeded schedule's rows are
/// forward-mode programs that read their seed.
pub(super) fn schedule_row_kind(seed: Option<usize>) -> RowKind {
    if seed.is_some() {
        RowKind::JacobianV
    } else {
        RowKind::Residual
    }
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

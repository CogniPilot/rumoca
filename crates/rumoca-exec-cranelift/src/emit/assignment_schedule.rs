//! Ordered assignment rows compiled over one slot vector: each issued
//! segment commits its targets before the next one reads them.

use super::*;

use cranelift_codegen::ir::Signature;

pub(super) type AssignmentScheduleFn =
    unsafe extern "C" fn(*mut f64, *const f64, f64, *mut NativeScratch) -> u8;

pub(crate) struct CompiledAssignmentSchedule {
    _pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
    entry: Option<AssignmentScheduleFn>,
    #[cfg(test)]
    pub(super) slices: usize,
    scratch: scratch::ScratchOwner,
    input_requirements: InputRequirements,
    required_y_len: usize,
    rows: usize,
    /// Schedules compiled together hold one module.
    _module: Rc<OwnedJitModule>,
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
        let Some(entry) = self.entry else {
            return Ok(());
        };
        with_active_external_tables(external_tables, || {
            // SAFETY: compilation validates every input load and target offset;
            // the checks above establish both against these exact slices.
            let status = self
                .scratch
                .invoke(|arena| unsafe { entry(y.as_mut_ptr(), p.as_ptr(), t, arena) });
            status::check(status)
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
    let part = AssignmentPart {
        rows: rows.iter().map(Vec::as_slice).collect(),
        targets: target_y_indices.to_vec(),
    };
    only_schedule(compile_assignment_parts(
        &[part],
        &[vec![0]],
        seed,
        pure_calls,
    )?)
}

fn only_schedule(
    schedules: Vec<CompiledAssignmentSchedule>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    let mut schedules = schedules.into_iter();
    match (schedules.next(), schedules.next()) {
        (Some(schedule), None) => Ok(schedule),
        _ => Err(CompileError::Backend(
            "one assignment schedule did not compile to one entry".to_string(),
        )),
    }
}

/// Compile `schedules` into one module, each distinct part of them once
/// (SPEC_0043 §6a). The compiled schedules keep the order they were given in.
pub(crate) fn compile_exact_assignment_schedules(
    source: &rumoca_ir_solve::ComputeBlock,
    owners: &rumoca_ir_solve::ContinuousRefreshOwners,
    schedules: &[rumoca_ir_solve::ExactRefreshAssignmentSchedule],
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<Vec<CompiledAssignmentSchedule>, CompileError> {
    let issued = owners.schedule_parts(source, schedules).map_err(|error| {
        CompileError::Input(format!("exact assignment segments failed: {error}"))
    })?;
    // Each segment is one row committing its targets before the next.
    let parts = issued
        .parts()
        .iter()
        .map(|part| AssignmentPart {
            rows: part.segments().iter().map(|row| row.ops()).collect(),
            targets: part
                .segments()
                .iter()
                .flat_map(|segment| segment.targets().iter().copied())
                .collect(),
        })
        .collect::<Vec<_>>();
    compile_assignment_parts(&parts, issued.schedules(), None, pure_calls)
}

pub(crate) fn compile_exact_assignment_schedule(
    source: &rumoca_ir_solve::ComputeBlock,
    owners: &rumoca_ir_solve::ContinuousRefreshOwners,
    schedule: &rumoca_ir_solve::ExactRefreshAssignmentSchedule,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<CompiledAssignmentSchedule, CompileError> {
    only_schedule(compile_exact_assignment_schedules(
        source,
        owners,
        std::slice::from_ref(schedule),
        pure_calls,
    )?)
}

/// Ordered rows some schedules run together, with the slot of every output.
struct AssignmentPart<'a> {
    rows: Vec<&'a [LinearOp]>,
    targets: Vec<usize>,
}

/// One part's native functions, in execution order, and what a call needs.
struct CompiledPart {
    slices: Vec<FuncId>,
    input_requirements: InputRequirements,
    required_y_len: usize,
    frame_cells: u64,
    rows: usize,
}

/// Compile each part once and give every schedule one entry running its parts
/// in order.
fn compile_assignment_parts(
    parts: &[AssignmentPart<'_>],
    schedules: &[Vec<usize>],
    seed: Option<usize>,
    pure_calls: Option<Rc<typed_program::CompiledPureCallTable>>,
) -> Result<Vec<CompiledAssignmentSchedule>, CompileError> {
    let mut emitter = CraneliftEmitter::new(pure_calls.clone())?;
    let compiled = parts
        .iter()
        .map(|part| compile_part(&mut emitter, part, seed))
        .collect::<Result<Vec<_>, _>>()?;
    // Schedules with the same parts are one program and share its entry.
    let mut entries = HashMap::new();
    for schedule in schedules {
        if !entries.contains_key(schedule.as_slice()) {
            let slices = schedule
                .iter()
                .flat_map(|&part| compiled[part].slices.iter().copied())
                .collect::<Vec<_>>();
            let entry = match slices.as_slice() {
                [] => None,
                [slice] => Some(*slice),
                slices => Some(emitter.compile_assignment_entry(slices)?),
            };
            entries.insert(schedule.as_slice(), entry);
        }
    }
    finalize_jit_module(&mut emitter.module)?;
    let module = Rc::new(emitter.module);
    let reservation = calls_reservation(pure_calls.as_deref());
    schedules
        .iter()
        .map(|schedule| {
            let parts = schedule.iter().map(|&part| &compiled[part]);
            // Parts run one after another, each on the frame stack the one
            // before it left as it found.
            let frame_cells = parts
                .clone()
                .map(|part| part.frame_cells)
                .max()
                .unwrap_or(0)
                .saturating_add(reservation);
            Ok(CompiledAssignmentSchedule {
                _pure_calls: pure_calls.clone(),
                entry: entries[schedule.as_slice()]
                    .map(|entry| finalized_assignment_schedule_fn(&module, entry))
                    .transpose()?,
                #[cfg(test)]
                slices: parts.clone().map(|part| part.slices.len()).sum(),
                scratch: scratch::ScratchOwner::with_first_chunk(frame_cells),
                input_requirements: parts
                    .clone()
                    .map(|part| part.input_requirements)
                    .fold(InputRequirements::default(), InputRequirements::merge),
                required_y_len: parts
                    .clone()
                    .map(|part| part.required_y_len)
                    .max()
                    .unwrap_or(0),
                rows: parts.map(|part| part.rows).sum(),
                _module: module.clone(),
            })
        })
        .collect()
}

fn compile_part(
    emitter: &mut CraneliftEmitter,
    part: &AssignmentPart<'_>,
    seed: Option<usize>,
) -> Result<CompiledPart, CompileError> {
    let AssignmentPart { rows, targets } = part;
    let kind = schedule_row_kind(seed);
    let output_count = rows.iter().try_fold(0usize, |count, row| {
        count.checked_add(ScalarProgramBlock::program_output_count(row))
    });
    if output_count != Some(targets.len()) {
        return Err(CompileError::Input(format!(
            "assignment schedule has {} outputs but {} targets",
            output_count.map_or(usize::MAX, |count| count),
            targets.len()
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
    Ok(CompiledPart {
        slices: emitter.compile_assignment_schedule(rows, targets, seed)?,
        input_requirements,
        required_y_len: targets
            .iter()
            .copied()
            .max()
            .map_or(0, |index| index.saturating_add(1)),
        frame_cells: entry_frame_cells(rows, RowKind::Residual, 0),
        rows: rows.len(),
    })
}

impl CraneliftEmitter {
    /// One entry calling `slices` in order on the caller's scratch arena. The
    /// first failing slice ends the call with its status, leaving what the
    /// slices before it committed.
    fn compile_assignment_entry(&mut self, slices: &[FuncId]) -> Result<FuncId, CompileError> {
        let signature = assignment_schedule_signature(&self.module);
        let entry_id = NEXT_ASSIGNMENT_KERNEL_ID.fetch_add(1, Ordering::Relaxed);
        let func_id = self
            .module
            .declare_function(
                &format!("rumoca_assignment_entry_{entry_id}"),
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
            for slice in slices {
                let callee = declare_far_call_in_func(&mut self.module, *slice, fb.func);
                let call = fb.ins().call(callee, &params);
                let status = fb.inst_results(call)[0];
                status::propagate(&mut fb, status);
            }
            status::succeed(&mut fb);
            scratch::finalize(fb);
        }
        self.module.queue_function(func_id, &mut context)?;
        self.module.clear_context(&mut context);
        Ok(func_id)
    }
}

/// The ABI of [`AssignmentScheduleFn`].
pub(super) fn assignment_schedule_signature(module: &JITModule) -> Signature {
    let pointer_type = module.target_config().pointer_type();
    let mut signature = module.make_signature();
    signature.returns.push(AbiParam::new(types::I8));
    signature.params.push(AbiParam::new(pointer_type)); // mutable y
    signature.params.push(AbiParam::new(pointer_type)); // p
    signature.params.push(AbiParam::new(types::F64)); // t
    signature.params.push(AbiParam::new(pointer_type)); // caller-owned scratch
    signature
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

#[cfg(test)]
mod tests;

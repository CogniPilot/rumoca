//! Caller-owned physical storage for private native register tapes.
//!
//! A stack slot holds only a pointer. Its compilation-issued slot index names
//! one reusable buffer in the active call frame. Moving frame/buffer descriptors
//! never moves their separately allocated cells; an active buffer cannot resize.

use super::CompileError;
use cranelift_codegen::ir::{
    AbiParam, InstBuilder, MemFlags, Signature, StackSlot, StackSlotData, StackSlotKind, Type,
    Value, types,
};
use cranelift_frontend::FunctionBuilder;
use std::cell::{RefCell, RefMut};
use std::collections::HashMap;

pub(super) const FAILURE: u8 = 9;

/// One owner's frame stack. Generated code reads and writes `top` and `end`
/// in place (at [`TOP_OFFSET`] and [`END_OFFSET`]): a frame is `cells` cells
/// bumped from `top` while they fit before `end`, and given back by restoring
/// both on return. Only a frame that does not fit calls the host
/// ([`grow_native`]), which moves `top` to the next chunk. Chunks are never
/// moved or freed while the owner lives, so a live frame never moves.
#[repr(C)]
pub(crate) struct NativeScratch {
    top: usize,
    end: usize,
    chunks: Vec<Box<[u64]>>,
    /// Cells of the first chunk: the issued initial reservation for the
    /// programs this owner runs. A run that needs more links further chunks.
    first_chunk_cells: usize,
    /// Chunks added after the first, for the growth-count row.
    grown: usize,
    /// The trial-fault code a value-form check of this invocation recorded
    /// (see `rumoca_ir_solve::SolveTrialFaultCode`); zero when none. Only the
    /// first fault of an invocation is kept. A struct field, never a frame
    /// cell, so no frame reuse discards it.
    trial_fault: u64,
    /// Runtime descriptors in this invocation, keyed by their native tape
    /// cell addresses. Reusing a cell replaces its former descriptor.
    pub(super) runtime_tensors: HashMap<usize, rumoca_eval_solve::RuntimeTensorValue>,
}

/// Offsets of `top` and `end` in [`NativeScratch`], read by generated code.
const TOP_OFFSET: i32 = std::mem::offset_of!(NativeScratch, top) as i32;
const END_OFFSET: i32 = std::mem::offset_of!(NativeScratch, end) as i32;
/// Offset of `trial_fault`, read before a result is kept.
const TRIAL_FAULT_OFFSET: i32 = std::mem::offset_of!(NativeScratch, trial_fault) as i32;

/// Storage with no issued size grows to exactly what its first frame asks.
impl Default for NativeScratch {
    fn default() -> Self {
        Self::with_first_chunk(0)
    }
}

impl NativeScratch {
    /// Point `top` and `end` at the first chunk, so an invocation's outermost
    /// frame bumps there inline instead of taking the growth path. Nothing to
    /// do before the first chunk exists: that invocation grows it.
    fn rewind(&mut self) {
        if let Some(first) = self.chunks.first_mut() {
            let cells = first.as_mut_ptr_range();
            self.top = cells.start as usize;
            self.end = cells.end as usize;
        }
    }

    fn with_first_chunk(cells: usize) -> Self {
        Self {
            top: 0,
            end: 0,
            chunks: Vec::new(),
            first_chunk_cells: cells.max(1),
            grown: 0,
            trial_fault: 0,
            runtime_tensors: HashMap::new(),
        }
    }

    /// A frame of `cells` cells in the chunk after the one `end` closes, or
    /// in a new chunk placed there when that one is too small. Returns the
    /// frame's base and leaves `top` and `end` on the chunk.
    fn grow(&mut self, cells: usize) -> Option<*mut u64> {
        let next = self
            .chunks
            .iter()
            .position(|chunk| chunk.as_ptr_range().end as usize == self.end)
            .map_or(0, |current| current + 1);
        if self
            .chunks
            .get(next)
            .is_none_or(|chunk| chunk.len() < cells)
        {
            let previous = next.checked_sub(1).and_then(|index| self.chunks.get(index));
            let len = cells
                .max(self.first_chunk_cells)
                .max(previous.map_or(0, |chunk| chunk.len().saturating_mul(2)));
            let mut chunk = Vec::new();
            chunk.try_reserve_exact(len).ok()?;
            chunk.resize(len, 0u64);
            if !self.chunks.is_empty() {
                self.grown += 1;
                #[cfg(test)]
                GROWN_CHUNKS.with(|count| count.set(count.get() + 1));
            }
            self.chunks.insert(next, chunk.into_boxed_slice());
        }
        let chunk = self.chunks.get_mut(next)?;
        let base = chunk.as_mut_ptr();
        self.top = base as usize + cells.checked_mul(8)?;
        self.end = chunk.as_ptr_range().end as usize;
        Some(base)
    }
}

/// One compiled owner's physical storage; a lease excludes overlapping entry,
/// so one owner's frame stack is never entered twice at once.
#[derive(Default)]
pub(crate) struct ScratchOwner(RefCell<NativeScratch>);

impl ScratchOwner {
    /// Storage whose first chunk holds `cells` cells (the table's issued
    /// frame reservation).
    pub(crate) fn with_first_chunk(cells: u64) -> Self {
        let cells = usize::try_from(cells).unwrap_or(usize::MAX);
        Self(RefCell::new(NativeScratch::with_first_chunk(cells)))
    }

    #[inline]
    /// The issued size of the first chunk.
    #[cfg(test)]
    pub(crate) fn first_chunk_cells(&self) -> usize {
        self.0.borrow().first_chunk_cells
    }

    pub(super) fn invoke(&self, call: impl FnOnce(*mut NativeScratch) -> u8) -> u8 {
        // A refused entry runs nothing, so it leaves the fault record of the
        // invocation that holds this owner as it is.
        let Ok(scratch) = self.0.try_borrow_mut() else {
            return FAILURE;
        };
        super::native_fault::clear();
        let mut lease = ScratchLease {
            scratch,
            completed: false,
        };
        lease.scratch.rewind();
        let result = call(&mut *lease.scratch);
        lease.scratch.runtime_tensors.clear();
        if lease.scratch.trial_fault != 0 {
            forward_trial_fault(&mut lease.scratch);
        }
        // Every return restores the frame stack it entered with, so only a
        // panic leaves the lease incomplete.
        lease.completed = true;
        result
    }
}

/// Hand an invocation's recorded trial fault to the open evaluation scope.
/// Out of line and cold: a successful call only compares the cell with zero.
#[cold]
#[inline(never)]
fn forward_trial_fault(scratch: &mut NativeScratch) {
    rumoca_eval_solve::forward_trial_fault(std::mem::take(&mut scratch.trial_fault));
}

struct ScratchLease<'a> {
    scratch: RefMut<'a, NativeScratch>,
    completed: bool,
}

impl Drop for ScratchLease<'_> {
    fn drop(&mut self) {
        if !self.completed {
            let first = self.scratch.first_chunk_cells;
            *self.scratch = NativeScratch::with_first_chunk(first);
        }
    }
}

unsafe extern "C" fn record_trial_fault_native(scratch: *mut NativeScratch, code: u64) {
    // SAFETY: the private ABI passes its live caller-owned arena.
    if let Some(scratch) = unsafe { scratch.as_mut() }
        && scratch.trial_fault == 0
    {
        scratch.trial_fault = code;
    }
}

/// Record `code` as this invocation's trial fault unless one is recorded
/// already, with the owner's part when the body takes it as an argument.
/// Emitted only on a failed recording check, so the success path is unchanged.
pub(super) fn record_trial_fault(
    builder: &mut FunctionBuilder<'_>,
    code: u64,
    owner_part: Option<Value>,
) {
    let arena = parameter(builder);
    let code = builder.ins().iconst(types::I64, code as i64);
    let code = owner_part.map_or(code, |owner| builder.ins().bor(owner, code));
    let _ = host_call(
        builder,
        record_trial_fault_native as *const () as usize,
        &[arena, code],
        None,
    );
}

/// Whether this invocation has recorded a trial fault so far: nonzero when it has.
pub(super) fn recorded_trial_fault(builder: &mut FunctionBuilder<'_>) -> Value {
    let arena = parameter(builder);
    builder
        .ins()
        .load(types::I64, MemFlags::new(), arena, TRIAL_FAULT_OFFSET)
}

unsafe extern "C" fn grow_native(scratch: *mut NativeScratch, cells: u64) -> *mut u64 {
    #[cfg(test)]
    GROWTH_CALLS.with(|count| count.set(count.get() + 1));
    // SAFETY: the private ABI passes its live caller-owned arena; generated
    // code reads `top` and `end` again only after this callback returns.
    unsafe { scratch.as_mut() }
        .and_then(|scratch| scratch.grow(usize::try_from(cells).ok()?))
        .unwrap_or(std::ptr::null_mut())
}

pub(super) fn parameter(builder: &FunctionBuilder<'_>) -> Value {
    let entry = builder
        .func
        .layout
        .entry_block()
        .expect("native function has an entry");
    *builder
        .block_params(entry)
        .last()
        .expect("native function has its scratch parameter")
}

pub(super) fn host_call(
    builder: &mut FunctionBuilder<'_>,
    address: usize,
    arguments: &[Value],
    result: Option<Type>,
) -> Option<Value> {
    let mut signature = Signature::new(builder.func.signature.call_conv);
    for argument in arguments {
        signature
            .params
            .push(AbiParam::new(builder.func.dfg.value_type(*argument)));
    }
    if let Some(result) = result {
        signature.returns.push(AbiParam::new(result));
    }
    let signature = builder.import_signature(signature);
    // Every private host callback receives its live arena first. Entry has not
    // inserted an instruction yet, so its block may not be in the layout.
    let arena = *arguments
        .first()
        .expect("native host call receives its arena");
    let pointer_type = builder.func.dfg.value_type(arena);
    let address = builder.ins().iconst(pointer_type, address as i64);
    let call = builder.ins().call_indirect(signature, address, arguments);
    result.map(|_| builder.inst_results(call)[0])
}

/// The frame of the function being built: the entry's cell-count constant
/// (rewritten as slots are added), the frame's base (a parameter of the
/// entry's body block, so it dominates every later slot), the `top` and
/// `end` read at entry (stored back on every return), the cells laid out so
/// far, and the instructions [`finalize`] removes when the frame stays empty.
#[derive(Clone)]
struct FrameLayout {
    cells: cranelift_codegen::ir::Inst,
    base: Value,
    top: Value,
    end: Value,
    used: i64,
    generation: u64,
    entry: EntryInsts,
    restores: Vec<cranelift_codegen::ir::Inst>,
}

/// What [`enter`] emitted before the body: the instructions in the entry
/// block from the `top` load to the overflow branch, and the blocks only an
/// overflow reaches.
#[derive(Clone)]
struct EntryInsts {
    insts: Vec<cranelift_codegen::ir::Inst>,
    branch: cranelift_codegen::ir::Inst,
    body: cranelift_codegen::ir::Block,
    bumped: cranelift_codegen::ir::Block,
    grow: cranelift_codegen::ir::Block,
    failed: cranelift_codegen::ir::Block,
}

thread_local! {
    // Keyed by the address of the function being built. [`enter`] inserts a
    // function's entry and [`finalize`] removes it, so an entry lives exactly
    // as long as its function is being built: a later function at a reused
    // address never reads an earlier function's layout.
    static FRAME_LAYOUTS: RefCell<HashMap<usize, FrameLayout>> = RefCell::new(HashMap::new());
    // Stamps each entered layout, so a guard removes only the entry it made.
    static FRAME_GENERATION: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// Holds a function's frame layout for as long as the function is being
/// built. [`finalize`] removes the layout on success; dropping the guard
/// removes it on every other path, such as a lowering error returned early
/// with `?`. The guard removes only the entry it made: a later function at
/// the same address has a different generation and keeps its own layout.
#[must_use = "the frame layout is removed when this guard drops; bind it for the whole build"]
pub(super) struct FrameGuard {
    key: usize,
    generation: u64,
}

impl Drop for FrameGuard {
    fn drop(&mut self) {
        FRAME_LAYOUTS.with(|layouts| {
            let mut layouts = layouts.borrow_mut();
            if layouts
                .get(&self.key)
                .is_some_and(|layout| layout.generation == self.generation)
            {
                layouts.remove(&self.key);
            }
        });
    }
}

/// Finish building a native function: remove a frame that stayed empty,
/// drop its frame layout, then finalize.
pub(super) fn finalize(builder: FunctionBuilder<'_>) {
    let key = function_key(&builder);
    let layout = FRAME_LAYOUTS.with(|layouts| layouts.borrow_mut().remove(&key));
    if let Some(layout) = layout
        && layout.used == 0
    {
        remove_empty_frame(builder.func, &layout);
    }
    builder.finalize();
}

/// Remove the frame of a body that laid out no slot: its entry bump, the
/// overflow blocks and every restore. The entry jumps straight to the body,
/// whose base parameter then reads no cell.
fn remove_empty_frame(func: &mut cranelift_codegen::ir::Function, layout: &FrameLayout) {
    let entry = &layout.entry;
    let null = func.dfg.first_result(entry.insts[0]);
    func.dfg
        .replace(entry.branch)
        .jump(entry.body, &[null.into()]);
    for inst in layout.restores.iter().chain(&entry.insts[1..]) {
        func.layout.remove_inst(*inst);
    }
    let pointer_type = func.dfg.value_type(null);
    func.dfg.replace(entry.insts[0]).iconst(pointer_type, 0);
    for block in [entry.bumped, entry.grow, entry.failed] {
        let insts = func.layout.block_insts(block).collect::<Vec<_>>();
        for inst in insts {
            func.layout.remove_inst(inst);
        }
        func.layout.remove_block(block);
    }
    #[cfg(test)]
    ELIDED_FRAMES.with(|count| count.set(count.get() + 1));
}

/// The frame layouts of functions still being built on this thread.
#[cfg(test)]
pub(crate) fn open_frame_layouts() -> usize {
    FRAME_LAYOUTS.with(|layouts| layouts.borrow().len())
}

fn function_key(builder: &FunctionBuilder<'_>) -> usize {
    std::ptr::from_ref::<cranelift_codegen::ir::Function>(builder.func) as usize
}

/// Open the frame of the function being built: bump `cells` cells from the
/// arena's `top` while they fit before `end`, or ask the host for the next
/// chunk ([`grow_native`]) when they do not. `cells` starts at zero and is
/// rewritten as the body lays out slots; a frame that stays empty is removed
/// by [`finalize`].
pub(super) fn enter(builder: &mut FunctionBuilder<'_>) -> FrameGuard {
    use cranelift_codegen::ir::condcodes::IntCC;
    // Only entry acquisition uses the construction block. All later accesses
    // use parameter() and therefore retain the actual layout entry identity.
    let entry = builder.current_block().expect("native entry is selected");
    let arena = *builder
        .block_params(entry)
        .last()
        .expect("native entry has its scratch parameter");
    let pointer_type = builder.func.dfg.value_type(arena);
    let flags = MemFlags::trusted();
    let top = builder.ins().load(pointer_type, flags, arena, TOP_OFFSET);
    let end = builder.ins().load(pointer_type, flags, arena, END_OFFSET);
    let cells = builder.ins().iconst(types::I64, 0);
    let bytes = builder.ins().ishl_imm(cells, 3);
    let bytes = if pointer_type == types::I64 {
        bytes
    } else {
        builder.ins().ireduce(pointer_type, bytes)
    };
    let bumped_top = builder.ins().iadd(top, bytes);
    let over = builder
        .ins()
        .icmp(IntCC::UnsignedGreaterThan, bumped_top, end);
    let bumped = builder.create_block();
    let grow = builder.create_block();
    let failed = builder.create_block();
    let body = builder.create_block();
    let base = builder.append_block_param(body, pointer_type);
    let branch = builder.ins().brif(over, grow, &[], bumped, &[]);
    let insts = [top, end, cells, bytes, bumped_top, over]
        .iter()
        .filter_map(|value| builder.func.dfg.value_def(*value).inst())
        .collect::<Vec<_>>();
    builder.set_cold_block(grow);
    builder.switch_to_block(bumped);
    builder.seal_block(bumped);
    builder.ins().store(flags, bumped_top, arena, TOP_OFFSET);
    builder.ins().jump(body, &[top.into()]);
    builder.switch_to_block(grow);
    builder.seal_block(grow);
    let grown = host_call(
        builder,
        grow_native as *const () as usize,
        &[arena, cells],
        Some(pointer_type),
    )
    .expect("native frame growth returns a pointer");
    builder
        .ins()
        .brif(grown, body, &[grown.into()], failed, &[]);
    builder.switch_to_block(failed);
    builder.seal_block(failed);
    let failure = builder.ins().iconst(types::I8, i64::from(FAILURE));
    builder.ins().return_(&[failure]);
    builder.switch_to_block(body);
    builder.seal_block(body);
    let cells_inst = builder
        .func
        .dfg
        .value_def(cells)
        .inst()
        .expect("an iconst result has its instruction");
    let key = function_key(builder);
    let generation = FRAME_GENERATION.with(|next| {
        let generation = next.get();
        next.set(generation.wrapping_add(1));
        generation
    });
    FRAME_LAYOUTS.with(|layouts| {
        layouts.borrow_mut().insert(
            key,
            FrameLayout {
                cells: cells_inst,
                base,
                top,
                end,
                used: 0,
                generation,
                entry: EntryInsts {
                    insts,
                    branch,
                    body,
                    bumped,
                    grow,
                    failed,
                },
                restores: Vec::new(),
            },
        );
    });
    FrameGuard { key, generation }
}

/// Give the frame back on a return: restore the `top` and `end` read at
/// entry. A function without a frame has nothing to restore.
pub(super) fn leave(builder: &mut FunctionBuilder<'_>) {
    let arena = parameter(builder);
    let key = function_key(builder);
    let Some((top, end)) = FRAME_LAYOUTS.with(|layouts| {
        layouts
            .borrow()
            .get(&key)
            .map(|layout| (layout.top, layout.end))
    }) else {
        return;
    };
    let flags = MemFlags::trusted();
    let restore_top = builder.ins().store(flags, top, arena, TOP_OFFSET);
    let restore_end = builder.ins().store(flags, end, arena, END_OFFSET);
    FRAME_LAYOUTS.with(|layouts| {
        if let Some(layout) = layouts.borrow_mut().get_mut(&key) {
            layout.restores.extend([restore_top, restore_end]);
        }
    });
}

pub(super) fn create_slot(
    builder: &mut FunctionBuilder<'_>,
    bytes: u32,
) -> Result<StackSlot, CompileError> {
    if !bytes.is_multiple_of(8) {
        return Err(CompileError::Backend(
            "native tape is not a complete 64-bit cell range".into(),
        ));
    }
    let pointer_type = builder.func.dfg.value_type(parameter(builder));
    let slot = builder.create_sized_stack_slot(StackSlotData::new(
        StackSlotKind::ExplicitSlot,
        pointer_type.bytes(),
        3,
    ));
    let cells = i64::from(bytes.max(8) / 8);
    let key = function_key(builder);
    let layout = FRAME_LAYOUTS.with(|layouts| {
        let mut layouts = layouts.borrow_mut();
        let layout = layouts.get_mut(&key)?;
        let offset = layout.used;
        layout.used = offset.checked_add(cells)?;
        Some((layout.cells, layout.base, layout.used, offset))
    });
    if let Some((cells_inst, base, used, offset)) = layout {
        builder
            .func
            .dfg
            .replace(cells_inst)
            .iconst(types::I64, used);
        let pointer = builder.ins().iadd_imm(base, offset * 8);
        builder.ins().stack_store(pointer, slot, 0);
        return Ok(slot);
    }
    Err(CompileError::Backend(
        "a native tape slot outside an entered frame has no storage".into(),
    ))
}

pub(super) fn stack_addr(
    builder: &mut FunctionBuilder<'_>,
    pointer_type: Type,
    slot: StackSlot,
    offset: i32,
) -> Value {
    let pointer = builder.ins().stack_load(pointer_type, slot, 0);
    builder.ins().iadd_imm(pointer, i64::from(offset))
}

pub(super) fn stack_load(
    builder: &mut FunctionBuilder<'_>,
    value_type: Type,
    slot: StackSlot,
    offset: i32,
) -> Value {
    let pointer_type = builder.func.dfg.value_type(parameter(builder));
    let pointer = stack_addr(builder, pointer_type, slot, offset);
    builder.ins().load(value_type, MemFlags::new(), pointer, 0)
}

pub(super) fn stack_store(
    builder: &mut FunctionBuilder<'_>,
    value: Value,
    slot: StackSlot,
    offset: i32,
) {
    let pointer_type = builder.func.dfg.value_type(parameter(builder));
    let pointer = stack_addr(builder, pointer_type, slot, offset);
    builder.ins().store(MemFlags::new(), value, pointer, 0);
}

#[cfg(test)]
mod tests;

#[cfg(test)]
thread_local! {
    static ELIDED_FRAMES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
thread_local! {
    static GROWTH_CALLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Host growth calls generated code made on this thread: frames that did not
/// fit where `top` and `end` pointed.
#[cfg(test)]
pub(crate) fn growth_calls_on_this_thread() -> usize {
    GROWTH_CALLS.with(std::cell::Cell::get)
}

#[cfg(test)]
thread_local! {
    static GROWN_CHUNKS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Chunks linked after an arena's first on this thread: a run whose frames
/// fit the issued first chunk links none.
#[cfg(test)]
pub(crate) fn grown_chunks_on_this_thread() -> usize {
    GROWN_CHUNKS.with(std::cell::Cell::get)
}

/// Empty frames [`finalize`] removed on this thread (tests run one per thread).
#[cfg(test)]
pub(crate) fn elided_frames_on_this_thread() -> usize {
    ELIDED_FRAMES.with(std::cell::Cell::get)
}

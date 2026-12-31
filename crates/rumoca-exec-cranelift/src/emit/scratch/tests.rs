use super::*;
use crate::emit::status;

/// A frame of `cells` cells taken the way generated code takes it: bumped
/// from `top` while it fits before `end`, or grown. Returns the frame's base
/// and the `top` and `end` to restore.
fn take(scratch: &mut NativeScratch, cells: usize) -> (*mut u64, usize, usize) {
    let (top, end) = (scratch.top, scratch.end);
    let bumped = top + cells * 8;
    if bumped <= end && top != 0 {
        scratch.top = bumped;
        return (top as *mut u64, top, end);
    }
    (scratch.grow(cells).unwrap(), top, end)
}

fn give_back(scratch: &mut NativeScratch, (top, end): (usize, usize)) {
    scratch.top = top;
    scratch.end = end;
}

#[test]
fn live_frames_keep_their_cells_while_deeper_frames_grow_new_chunks() {
    let mut scratch = NativeScratch::with_first_chunk(16);
    let (parent, top, end) = take(&mut scratch, 3);
    let exact = [i64::MAX as u64, (-0.0_f64).to_bits(), 0x7ff8_0000_0000_0123];
    // SAFETY: the parent frame holds these three cells.
    unsafe { std::ptr::copy_nonoverlapping(exact.as_ptr(), parent, exact.len()) };
    let mut restores = Vec::new();
    for depth in 1..64 {
        let (_, top, end) = take(&mut scratch, depth);
        restores.push((top, end));
    }
    assert!(scratch.grown > 0, "deep frames needed further chunks");
    for restore in restores.into_iter().rev() {
        give_back(&mut scratch, restore);
    }
    // SAFETY: the parent frame is still live; no chunk moved under it.
    assert_eq!(
        unsafe { std::slice::from_raw_parts(parent, exact.len()) },
        exact
    );
    give_back(&mut scratch, (top, end));
}

#[test]
fn growth_reuses_the_chunks_an_earlier_invocation_linked() {
    let mut scratch = NativeScratch::with_first_chunk(8);
    let (_, top, end) = take(&mut scratch, 8);
    let (second, inner_top, inner_end) = take(&mut scratch, 4);
    give_back(&mut scratch, (inner_top, inner_end));
    give_back(&mut scratch, (top, end));
    let grown = scratch.grown;
    for _ in 0..1_000 {
        let (_, top, end) = take(&mut scratch, 8);
        let (again, inner_top, inner_end) = take(&mut scratch, 4);
        assert_eq!(again, second);
        give_back(&mut scratch, (inner_top, inner_end));
        give_back(&mut scratch, (top, end));
    }
    assert_eq!(scratch.grown, grown, "no chunk is linked twice");
}

#[test]
fn a_frame_larger_than_any_chunk_gets_a_chunk_of_its_own() {
    let mut scratch = NativeScratch::with_first_chunk(4);
    let (base, ..) = take(&mut scratch, 100_000);
    assert!(!base.is_null());
    assert!(scratch.end - (base as usize) >= 100_000 * 8);
    assert!(scratch.grow(usize::MAX).is_none());
    // SAFETY: a null arena is refused, not dereferenced.
    assert!(unsafe { grow_native(std::ptr::null_mut(), 1) }.is_null());
}

/// The frame stack is reachable only through `invoke`'s exclusive lease: a
/// nested invoke on the same owner is refused before its callback runs, and
/// the outer invocation's live frame and result are unchanged by the attempt.
#[test]
fn active_owner_refuses_reentry_and_other_owners_remain_independent() {
    let owner = ScratchOwner::default();
    let other = ScratchOwner::default();
    let exact = [7_u64, (-0.0_f64).to_bits(), u64::MAX];
    assert_eq!(
        owner.invoke(|arena| {
            // SAFETY: this closure holds the arena's exclusive lease.
            let scratch = unsafe { &mut *arena };
            let (frame, top, end) = take(scratch, exact.len());
            // SAFETY: the frame holds these cells.
            unsafe { std::ptr::copy_nonoverlapping(exact.as_ptr(), frame, exact.len()) };
            let live_top = scratch.top;
            super::super::native_fault::foreign("the outer invocation's fault");
            let refused = owner.invoke(|_| panic!("overlapping callback must not run"));
            assert_eq!(refused, FAILURE);
            assert!(matches!(
                status::check(refused),
                Err(CompileError::Backend(_))
            ));
            assert!(
                matches!(
                    status::check(status::NATIVE_BODY_FOREIGN_ERROR),
                    Err(CompileError::SourceOperation { message, .. })
                        if message == "the outer invocation's fault"
                ),
                "a refused entry keeps the holder's fault record"
            );
            assert_eq!(other.invoke(|_| 0), 0);
            // SAFETY: the outer frame is still live.
            assert_eq!(
                unsafe { std::slice::from_raw_parts(frame, exact.len()) },
                exact
            );
            assert_eq!(scratch.top, live_top, "the refused entry moved no frame");
            give_back(scratch, (top, end));
            5
        }),
        5
    );
    assert_eq!(owner.invoke(|_| 3), 3);
}

#[test]
fn runtime_tensor_descriptors_expire_on_success_and_failure() {
    use rumoca_core::{ExtentConstraint, SourceId, Span};
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolveRuntimeTensorType, SolveScalarType, SolveValueKind,
    };

    let owner = ScratchOwner::default();
    let ty = SolveRuntimeTensorType::construct(
        SolveScalarType::real(SolveArithmeticProfile::BINARY64),
        Box::new([ExtentConstraint::Flexible]),
    )
    .unwrap();
    let span = Span::from_offsets(SourceId::from_source_name("runtime_tensor.mo"), 1, 2);
    for result in [0, FAILURE, 0] {
        let value = rumoca_eval_solve::RuntimeTensorValue::fill(
            &ty,
            &[1],
            SolveValueKind::Real64(1.0_f64.to_bits()),
            span,
        )
        .unwrap();
        let code = owner.invoke(|arena| {
            // SAFETY: the callback holds the exclusive scratch lease.
            let scratch = unsafe { &mut *arena };
            scratch.runtime_tensors.insert(0, value);
            result
        });
        assert_eq!(code, result);
        assert!(owner.0.borrow().runtime_tensors.is_empty());
    }
}

#[test]
fn separately_owned_concurrent_arenas_preserve_their_active_cells() {
    let barrier = std::sync::Barrier::new(2);
    std::thread::scope(|scope| {
        for lane in 0..2_u64 {
            let barrier = &barrier;
            scope.spawn(move || run_concurrent_owner(barrier, lane));
        }
    });
}

fn run_concurrent_owner(barrier: &std::sync::Barrier, lane: u64) {
    let owner = ScratchOwner::default();
    for call in 0..20_u64 {
        assert_eq!(
            owner.invoke(|arena| {
                let value = (lane << 32) | call;
                // SAFETY: this thread owns this exclusively leased arena.
                let scratch = unsafe { &mut *arena };
                let (cell, top, end) = take(scratch, 1);
                // SAFETY: the frame holds this cell.
                unsafe { cell.write(value) };
                barrier.wait();
                // SAFETY: the other owner cannot acquire or mutate this cell.
                unsafe { assert_eq!(cell.read(), value) };
                barrier.wait();
                give_back(scratch, (top, end));
                0
            }),
            0
        );
    }
}

#[test]
fn an_unwound_lease_discards_storage_and_releases_entry() {
    let owner = ScratchOwner::default();
    let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        owner.invoke(|arena| {
            // SAFETY: unwind happens in this Rust test closure, outside generated code.
            take(unsafe { &mut *arena }, 8);
            panic!("test cancellation");
        });
    }));
    assert!(unwound.is_err());
    assert!(owner.0.borrow().chunks.is_empty());
    assert_eq!(owner.invoke(|_| 0), 0);
}

#[test]
fn repeated_native_calls_read_current_inputs_and_selected_lazy_regions() {
    use rumoca_ir_solve::{CompareOp, FunctionConditionalProgram, LinearOp as L, UnaryOp};
    let program = FunctionConditionalProgram::checked(
        0,
        [1],
        [(
            vec![L::LoadP { dst: 0, index: 0 }, L::StoreOutput { src: 0 }],
            vec![
                L::LoadY { dst: 0, index: 0 },
                L::Unary {
                    dst: 1,
                    op: UnaryOp::Sqrt,
                    arg: 0,
                },
                L::LoadTime { dst: 2 },
                L::Compare {
                    dst: 3,
                    op: CompareOp::Lt,
                    lhs: 1,
                    rhs: 2,
                },
                L::StoreOutput { src: 3 },
            ],
        )],
        vec![L::LoadP { dst: 0, index: 1 }, L::StoreOutput { src: 0 }],
    )
    .unwrap();
    let row = vec![
        L::FunctionConditional {
            dst_start: 0,
            capture_start: 0,
            program: std::sync::Arc::new(program),
        },
        L::StoreOutput { src: 0 },
    ];
    let residual = crate::emit::compile_residual_rows(&[row]).unwrap();
    let jacobian = crate::emit::compile_jacobian_rows(&[vec![
        L::LoadSeed { dst: 0, index: 0 },
        L::StoreOutput { src: 0 },
    ]])
    .unwrap();
    let mut output = [0.0];
    for i in 0..100 {
        let (y, p, time, expected): (f64, [f64; 2], f64, f64) = match i % 4 {
            0 => (4.0, [1.0, 0.0], 3.0, 1.0),
            1 => (4.0, [1.0, 1.0], 1.0, 0.0),
            2 => (-1.0, [0.0, 1.0], 3.0, 1.0),
            _ => (-1.0, [0.0, -0.0], 3.0, -0.0),
        };
        residual.call(&[y], &p, time, &mut output).unwrap();
        assert_eq!(output[0].to_bits(), expected.to_bits());
        let seed = if i % 2 == 0 {
            -0.0_f64
        } else {
            f64::from_bits(0x7ff8_0000_0000_0123)
        };
        jacobian.call(&[y], &p, time, &[seed], &mut output).unwrap();
        assert_eq!(output[0].to_bits(), seed.to_bits());
    }
}

#[test]
fn materialized_tensor_extents_only_allocate_pointer_sized_stack_handles() {
    let mut context = cranelift_codegen::Context::new();
    context
        .func
        .signature
        .params
        .push(AbiParam::new(types::I64));
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::I8));
    let mut frontend = cranelift_frontend::FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
    let entry = builder.create_block();
    builder.append_block_params_for_function_params(entry);
    builder.switch_to_block(entry);
    builder.seal_block(entry);
    let arena = builder.block_params(entry)[0];
    assert!(builder.func.layout.entry_block().is_none());
    let _frame = enter(&mut builder);
    assert_eq!(builder.func.layout.entry_block(), Some(entry));
    assert_eq!(parameter(&builder), arena);
    create_slot(&mut builder, 512 * 512 * 8).unwrap();
    create_slot(&mut builder, 8).unwrap();
    assert!(create_slot(&mut builder, 7).is_err());
    status::succeed(&mut builder);
    finalize(builder);
    assert_eq!(context.func.sized_stack_slots.len(), 2);
    assert!(
        context
            .func
            .sized_stack_slots
            .values()
            .all(|slot| slot.size == 8)
    );
}

/// A builder for one native function with the arena as its only parameter.
fn with_native_function(
    body: impl FnOnce(&mut FunctionBuilder<'_>),
) -> cranelift_codegen::ir::Function {
    let mut context = cranelift_codegen::Context::new();
    context
        .func
        .signature
        .params
        .push(AbiParam::new(types::I64));
    context
        .func
        .signature
        .returns
        .push(AbiParam::new(types::I8));
    let mut frontend = cranelift_frontend::FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
    let entry = builder.create_block();
    builder.append_block_params_for_function_params(entry);
    builder.switch_to_block(entry);
    builder.seal_block(entry);
    let _frame = enter(&mut builder);
    body(&mut builder);
    status::succeed(&mut builder);
    finalize(builder);
    context.func
}

/// The native callbacks a function calls, by address, in layout order.
fn callbacks(func: &cranelift_codegen::ir::Function) -> Vec<i64> {
    use cranelift_codegen::ir::{InstructionData, Opcode};
    let mut constants = std::collections::HashMap::new();
    let mut called = Vec::new();
    for block in func.layout.blocks() {
        for inst in func.layout.block_insts(block) {
            match &func.dfg.insts[inst] {
                InstructionData::UnaryImm {
                    opcode: Opcode::Iconst,
                    imm,
                } => {
                    constants.insert(func.dfg.first_result(inst), imm.bits());
                }
                InstructionData::CallIndirect { args, .. } => {
                    let callee = args.as_slice(&func.dfg.value_lists)[0];
                    called.extend(constants.get(&callee).copied());
                }
                _ => {}
            }
        }
    }
    called
}

#[test]
fn a_frame_calls_the_host_only_on_its_cold_growth_path() {
    let grow = grow_native as *const () as usize as i64;
    let func = with_native_function(|builder| {
        for bytes in [8, 64, 512 * 8, 8] {
            create_slot(builder, bytes).unwrap();
        }
    });
    assert_eq!(callbacks(&func), vec![grow]);
}

#[test]
fn a_function_without_slots_builds_only_its_body() {
    let before = elided_frames_on_this_thread();
    let func = with_native_function(|builder| {
        assert_eq!(builder.func.dfg.num_insts(), 0);
        assert_eq!(builder.current_block(), builder.func.layout.entry_block());
    });
    assert_eq!(func.layout.blocks().count(), 1);
    assert_eq!(func.dfg.num_insts(), 2);
    assert!(callbacks(&func).is_empty());
    assert_eq!(elided_frames_on_this_thread(), before + 1);
}

#[test]
fn an_exit_before_the_first_slot_restores_the_same_frame_as_success() {
    let func = with_native_function(|builder| {
        let failed = builder.ins().iconst(types::I8, 1);
        status::propagate(builder, failed);
        create_slot(builder, 64).unwrap();
    });
    let flags = cranelift_codegen::settings::Flags::new(cranelift_codegen::settings::builder());
    cranelift_codegen::verify_function(&func, &flags).unwrap();
    let entry = func.layout.entry_block().unwrap();
    let saved = func
        .layout
        .block_insts(entry)
        .filter(|&inst| func.dfg.insts[inst].opcode() == Opcode::Load)
        .map(|inst| func.dfg.first_result(inst))
        .collect::<Vec<_>>();
    assert_eq!(saved.len(), 2);
    let mut restored = 0;
    let mut unacquired = 0;
    for block in func.layout.blocks() {
        let exit = func.layout.last_inst(block).unwrap();
        if func.dfg.insts[exit].opcode() != Opcode::Return {
            continue;
        }
        let stores = func
            .layout
            .block_insts(block)
            .filter(|&inst| func.dfg.insts[inst].opcode() == Opcode::Store)
            .map(|inst| func.dfg.inst_args(inst)[0])
            .collect::<Vec<_>>();
        if stores.is_empty() {
            unacquired += 1;
        } else {
            assert_eq!(stores, saved);
            restored += 1;
        }
    }
    assert_eq!(restored, 2);
    assert_eq!(unacquired, 1, "only growth failure acquired no frame");
}

/// A function's frame layout lives only while the function is built:
/// finishing it removes the layout, so a later function at the same address
/// can never read it.
#[test]
fn a_finished_function_leaves_no_frame_layout_behind() {
    let before = open_frame_layouts();
    let mut during = 0;
    let _ = with_native_function(|builder| {
        create_slot(builder, 64).unwrap();
        during = open_frame_layouts();
    });
    assert_eq!(during, before + 1);
    assert_eq!(open_frame_layouts(), before);
}

/// A lowering that fails after its frame is entered returns early with `?`
/// and never reaches [`finalize`]; the frame's guard still removes the
/// function's layout when the lowering unwinds.
#[test]
fn a_failed_lowering_leaves_no_frame_layout_behind() {
    fn lower_with_an_incomplete_cell_range() -> Result<(), CompileError> {
        let mut context = cranelift_codegen::Context::new();
        context
            .func
            .signature
            .params
            .push(AbiParam::new(types::I64));
        context
            .func
            .signature
            .returns
            .push(AbiParam::new(types::I8));
        let mut frontend = cranelift_frontend::FunctionBuilderContext::new();
        let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
        let entry = builder.create_block();
        builder.append_block_params_for_function_params(entry);
        builder.switch_to_block(entry);
        builder.seal_block(entry);
        let _frame = enter(&mut builder);
        create_slot(&mut builder, 3)?;
        status::succeed(&mut builder);
        finalize(builder);
        Ok(())
    }
    let before = open_frame_layouts();
    assert!(lower_with_an_incomplete_cell_range().is_err());
    assert_eq!(open_frame_layouts(), before);
}

/// A guard removes only the layout it entered: when a newer layout has
/// replaced it at the same function address, dropping the older guard
/// leaves the newer layout in place.
#[test]
fn a_stale_frame_guard_keeps_the_newer_layout() {
    let before = open_frame_layouts();
    let mut context = cranelift_codegen::Context::new();
    context
        .func
        .signature
        .params
        .push(AbiParam::new(types::I64));
    let mut frontend = cranelift_frontend::FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut context.func, &mut frontend);
    let entry = builder.create_block();
    builder.append_block_params_for_function_params(entry);
    builder.switch_to_block(entry);
    builder.seal_block(entry);
    let older = enter(&mut builder);
    // Enter the same function again from a block that carries its own
    // scratch parameter, as a re-entered build would.
    let again = builder.create_block();
    builder.append_block_param(again, types::I64);
    let arena = parameter(&builder);
    builder.ins().jump(again, &[arena.into()]);
    builder.switch_to_block(again);
    builder.seal_block(again);
    let newer = enter(&mut builder);
    drop(older);
    assert_eq!(open_frame_layouts(), before + 1);
    drop(newer);
    assert_eq!(open_frame_layouts(), before);
}

/// Every live frame owns its cells: each frame is filled with its own value as
/// it is taken, and after the deepest one every frame still holds only its
/// own value. A growth that handed out a chunk a live frame is in, or a frame
/// that overlapped its parent, fails here.
#[test]
fn live_frames_never_share_a_cell() {
    let mut scratch = NativeScratch::with_first_chunk(16);
    let mut frames = Vec::new();
    for depth in 1..64_usize {
        let (base, top, end) = take(&mut scratch, depth);
        // SAFETY: the frame just taken holds `depth` cells.
        unsafe { std::slice::from_raw_parts_mut(base, depth) }.fill(depth as u64);
        frames.push((base, depth, top, end));
    }
    assert!(scratch.grown > 0, "deep frames needed further chunks");
    for &(base, depth, ..) in &frames {
        // SAFETY: every frame is still live.
        let cells = unsafe { std::slice::from_raw_parts(base, depth) };
        assert!(
            cells.iter().all(|&cell| cell == depth as u64),
            "frame {depth} was overwritten: {cells:?}"
        );
    }
    for &(.., top, end) in frames.iter().rev() {
        give_back(&mut scratch, (top, end));
    }
}

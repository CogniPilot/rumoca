//! Lifecycle evaluation of a Solve algorithm block (#483).
//!
//! A block's persistent state outlives each method: the caller keeps one
//! value per block slot (`None` while the slot was never written) and each
//! method runs over it, leaving the slots it stored updated. Method locals are
//! not part of that state; they start unwritten on every call.

use rumoca_ir_solve::{SolveAlgorithmBlock, SolveBlockMethodKind, SolveStorageClass};

use super::{
    AssertionPolicy, EvalFrame, EvaluationMode, FrameStorage, RecursionChain, SolvePureCallOwnerId,
    TypedProgramEvalError, TypedValue, invalid,
};

/// Run `method` of `block` over the persistent `state` (one entry per block
/// slot, in slot order). Faulting in `InitializeStatesAndOutputs` restores
/// all persistent values except raised signals. Other functions keep
/// stores completed before the fault.
pub fn eval_algorithm_method(
    block: &SolveAlgorithmBlock,
    method: SolveBlockMethodKind,
    state: &mut [Option<TypedValue>],
) -> Result<(), TypedProgramEvalError> {
    let program = block.method(method).program();
    let bound = state.len() == block.slots().len()
        && block.slots().iter().zip(state.iter()).all(|(slot, value)| {
            value
                .as_ref()
                .is_none_or(|value| value.value_type() == slot.value_type())
        });
    if !bound {
        return Err(TypedProgramEvalError::InvalidBlockMethod {
            operation: "bind algorithm block state",
        });
    }
    if let Some(slot) = block
        .slots()
        .iter()
        .zip(state.iter())
        .find_map(|(slot, value)| {
            (value.is_none() && slot.initializer().is_some_and(|kind| method.needs(kind)))
                .then_some(slot)
        })
    {
        return invalid(
            "run a lifecycle method before its block state is initialized",
            slot.source().span(),
        );
    }
    // The block's functions are the only pure-call owners a method calls;
    // the table also carries the block's arithmetic, which types fold
    // iterators.
    let mut storage = FrameStorage::default();
    let mut frame = EvalFrame::new(
        block.functions(),
        program,
        &mut storage,
        EvaluationMode::primal(AssertionPolicy::Value),
        RecursionChain::ROOT,
        SolvePureCallOwnerId::LIFECYCLE_METHOD,
    );
    frame.block = Some(block);
    frame.bound = true;
    for (slot, value) in frame.storage.slots.iter_mut().zip(state.iter()) {
        slot.clone_from(value);
    }
    frame.run();
    if let Some(error) = frame.fault.take() {
        // Preserve raised signals even when rolling back state initialization.
        // Lowering refuses regions that could delay a fault-visible store.
        for ((value, slot), declared) in state
            .iter_mut()
            .zip(frame.storage.slots.iter())
            .zip(block.slots())
        {
            if method != SolveBlockMethodKind::InitializeStatesAndOutputs
                || declared.storage() == SolveStorageClass::SignalStatus
            {
                value.clone_from(slot);
            }
        }
        return Err(error);
    }
    if frame.stopped.is_some() {
        return Err(TypedProgramEvalError::InvalidBlockMethod {
            operation: "a lifecycle method stopped on an assertion",
        });
    }
    for (value, slot) in state.iter_mut().zip(frame.storage.slots.iter()) {
        value.clone_from(slot);
    }
    Ok(())
}

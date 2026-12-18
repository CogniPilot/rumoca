//! Bind a checked guarded update chain to the invoking fold's private carry.

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterId as Reg, SolveRegisterPlacement as Placement,
    SolveSlotPlacement, SolveStorageClass as Storage, TypedProgram,
};
use serde::Serialize;

use super::{PrivateStagedOutputs, StagedCallOutput, private_root};

/// Storage choices for one complete carry under the staged host interface.
#[derive(Serialize)]
pub struct InPlaceCarry {
    root: usize,
    prepare: usize,
    step: usize,
    first_update: usize,
    prepare_output: usize,
    unchanged_store: usize,
    completed_store: usize,
}

pub(super) fn prepare(
    plans: &PrivateStagedOutputs<'_>,
    parent: &TypedProgram,
    index: usize,
    output: &StagedCallOutput,
) -> Option<InPlaceCarry> {
    let Op::Fold { transition, .. } = parent.operations()[index].operation() else {
        return None;
    };
    let body = transition.body();
    let step = output.operation.checked_sub(1)?;
    let prepare = step.checked_sub(1)?;
    let Op::Conditional {
        condition,
        captures,
        destinations,
        if_true,
        otherwise,
        else_ifs,
    } = body.operations()[prepare].operation()
    else {
        return None;
    };
    if !else_ifs.is_empty() {
        return None;
    }
    let homes = body.storage_plan().aliases().registers();
    let (prepared, completed) = guarded_fold(body, step, *condition)?;
    let root = private_root(homes, prepared)?;
    if private_root(homes, completed)? != root || root != prepared.index() {
        return None;
    }
    let prepare_output = destinations.iter().position(|&reg| reg == prepared)?;
    let unchanged = input_result(otherwise.body(), prepare_output)?;
    let seed = *captures.get(unchanged.argument)?;
    if input_argument(body, seed) != Some(output.caller_output)
        || !last_carry_use(body, output.caller_output, prepare, unchanged.argument)
        || !body.register_moves_at(prepared, step)
    {
        return None;
    }
    let first_update = seed_update(plans, if_true.body(), unchanged.argument, prepare_output)?;
    let completed_store = completed_result(body, output, *condition, completed)?;
    Some(InPlaceCarry {
        root,
        prepare,
        step,
        first_update,
        prepare_output,
        unchanged_store: unchanged.store,
        completed_store,
    })
}

/// The continuation reads only the same Boolean that chose the seed.
fn guarded_fold(body: &TypedProgram, step: usize, condition: Reg) -> Option<(Reg, Reg)> {
    let Op::Fold {
        initial,
        destinations,
        captures,
        state_captures,
        continuation: Some(continuation),
        ..
    } = body.operations()[step].operation()
    else {
        return None;
    };
    if !state_captures.is_empty() || initial.len() != 1 || body.print_plan().has_fold_limit(step) {
        return None;
    }
    let input = continuation.broadcast_input()?.checked_sub(initial.len())?;
    (*captures.get(input)? == condition && defined_once(body, condition))
        .then_some((initial[0], destinations[0]))
}

fn completed_result(
    body: &TypedProgram,
    output: &StagedCallOutput,
    condition: Reg,
    completed: Reg,
) -> Option<usize> {
    let Op::Conditional {
        condition: guard,
        captures,
        if_true,
        else_ifs,
        ..
    } = body.operations()[output.operation].operation()
    else {
        return None;
    };
    if condition != *guard || !else_ifs.is_empty() {
        return None;
    }
    let result = input_result(if_true.body(), output.child_output)?;
    (*captures.get(result.argument)? == completed).then_some(result.store)
}

fn seed_update(
    plans: &PrivateStagedOutputs<'_>,
    body: &TypedProgram,
    seed_argument: usize,
    output: usize,
) -> Option<usize> {
    let (_, source) = super::super::final_output(body, output)?;
    let plan = plans.bound_updates(body)?;
    let (&root, _) = plan
        .homes
        .iter()
        .find(|&(_, &register)| register == source.index())?;
    for (index, issued) in body.operations().iter().enumerate() {
        let Op::UpdateElement {
            destination,
            aggregate,
            ..
        } = *issued.operation()
        else {
            continue;
        };
        if destination.index() == root
            && input_argument(body, aggregate) == Some(seed_argument)
            && last_carry_use(body, seed_argument, index, 0)
        {
            return Some(index);
        }
    }
    None
}

struct InputResult {
    argument: usize,
    store: usize,
}

fn input_result(body: &TypedProgram, output: usize) -> Option<InputResult> {
    let id = body
        .slots()
        .iter()
        .filter(|slot| slot.storage() == Storage::Output)
        .nth(output)?
        .id();
    let mut found = None;
    for (index, issued) in body.operations().iter().enumerate() {
        match *issued.operation() {
            Op::Store { slot, source } if slot == id => {
                if found.is_some() || !defined_once(body, source) {
                    return None;
                }
                found = Some(InputResult {
                    argument: input_argument(body, source)?,
                    store: index,
                });
            }
            Op::Load { slot, .. } if slot == id => return None,
            _ => {}
        }
    }
    found
}

fn input_argument(body: &TypedProgram, register: Reg) -> Option<usize> {
    let storage = body.storage_plan();
    let Placement::View { slot } = storage.registers()[register.index()] else {
        return None;
    };
    let SolveSlotPlacement::Argument { argument } = storage.slots()[slot] else {
        return None;
    };
    Some(argument)
}

fn defined_once(body: &TypedProgram, register: Reg) -> bool {
    let mut count = 0;
    for issued in body.operations() {
        issued
            .operation()
            .visit_output_registers(|written| count += usize::from(written == register));
    }
    count == 1
}

/// Conservatively follow tensor values that could borrow the old carry.
/// Scalar loads from tensor elements complete before the first write.
fn last_carry_use(
    body: &TypedProgram,
    argument: usize,
    first_write: usize,
    allowed: usize,
) -> bool {
    let mut borrowed = vec![false; body.register_types().len()];
    for (index, issued) in body.operations().iter().enumerate() {
        let op = issued.operation();
        let mut reads = Vec::new();
        op.visit_input_registers(|r| reads.push(r));
        if index == first_write {
            let seed = match op {
                Op::Conditional { captures, .. } => captures.get(allowed).copied(),
                Op::UpdateElement { aggregate, .. } => Some(*aggregate),
                _ => None,
            };
            if !exclusive_seed(&reads, &borrowed, seed) {
                return false;
            }
            continue;
        }
        let reads_old = reads.iter().any(|r| borrowed[r.index()]);
        if reads_old && (index > first_write || matches!(op, Op::Store { .. })) {
            return false;
        }
        op.visit_output_registers(|register| {
            let input = input_argument(body, register) == Some(argument);
            let tensor = !body.register_types()[register.index()]
                .dimensions()
                .is_empty();
            borrowed[register.index()] |= input || (reads_old && tensor);
        });
    }
    true
}

fn exclusive_seed(reads: &[Reg], borrowed: &[bool], seed: Option<Reg>) -> bool {
    reads
        .iter()
        .copied()
        .filter(|r| borrowed[r.index()])
        .eq(seed)
}

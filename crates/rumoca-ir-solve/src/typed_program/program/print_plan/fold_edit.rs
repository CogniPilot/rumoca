//! Return sparse replacements to the caller, which already owns each carry.
//! Reads still see the incoming arrays until the transition completes.
use serde::Serialize;

use super::super::{
    SolveOperation, SolveRegisterId, SolveRegisterPlacement, SolveSlotPlacement, SolveStorageClass,
    TypedProgram,
};
use updates::{RegisterUses, SparseUpdates};

mod span;
mod updates;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct FoldEdit {
    output: usize,
    slot: usize,
    store: usize,
    result: usize,
    producer: usize,
    capacity: u32,
    change: Change,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Change {
    Unchanged,
    Updates(SparseUpdates),
    Branch {
        yes: Box<FoldEdit>,
        no: Box<FoldEdit>,
    },
}

pub(super) fn plan(op: &SolveOperation) -> Option<Vec<FoldEdit>> {
    let SolveOperation::Fold { transition, .. } = op else {
        return None;
    };
    let uses = RegisterUses::new(transition.body());
    let edits: Vec<_> = transition
        .outputs()
        .iter()
        .enumerate()
        .filter(|(_, ty)| ty.scalar_count() > 1)
        .filter_map(|(output, _)| region(transition.body(), &uses, output, &[output], true))
        .collect();
    (!edits.is_empty()).then_some(edits)
}

fn input(program: &TypedProgram, register: SolveRegisterId) -> Option<usize> {
    let storage = program.storage_plan();
    let SolveRegisterPlacement::View { slot } = storage.registers()[register.index()] else {
        return None;
    };
    let SolveSlotPlacement::Argument { argument } = storage.slots()[slot] else {
        return None;
    };
    Some(argument)
}

fn region(
    program: &TypedProgram,
    uses: &RegisterUses,
    output: usize,
    inputs: &[usize],
    allow_span: bool,
) -> Option<FoldEdit> {
    let slot = program
        .slots()
        .iter()
        .filter(|s| s.storage() == SolveStorageClass::Output)
        .nth(output)?
        .id();
    let ops = program.operations();
    let mut stores = ops
        .iter()
        .enumerate()
        .filter_map(|(i, op)| match op.operation() {
            SolveOperation::Store {
                slot: target,
                source,
            } if *target == slot => Some((i, *source)),
            _ => None,
        });
    let (store, result) = stores.next()?;
    if stores.next().is_some()
        || ops.iter().any(
            |op| matches!(op.operation(), SolveOperation::Load { slot: read, .. } if *read == slot),
        )
    {
        return None;
    }
    let producer = uses.producer(result, store)?;
    let change = if input(program, result).is_some_and(|arg| inputs.contains(&arg)) {
        Change::Unchanged
    } else {
        match ops[producer].operation() {
            SolveOperation::UpdateElement { .. }
            | SolveOperation::UpdateSlice { .. }
            | SolveOperation::UpdateView { .. } => Change::Updates(SparseUpdates::collect(
                program, uses, result, store, inputs, allow_span,
            )?),
            SolveOperation::Conditional {
                destinations,
                captures,
                if_true,
                if_false,
                ..
            } if destinations.len() == 1 && uses.only_used_at(result, store) => {
                let child_inputs: Vec<_> = captures
                    .iter()
                    .enumerate()
                    .filter_map(|(i, r)| {
                        input(program, *r)
                            .is_some_and(|arg| inputs.contains(&arg))
                            .then_some(i)
                    })
                    .collect();
                if child_inputs.is_empty() {
                    return None;
                }
                let child = |program| {
                    region(
                        program,
                        &RegisterUses::new(program),
                        0,
                        &child_inputs,
                        false,
                    )
                    .map(Box::new)
                };
                Change::Branch {
                    yes: child(if_true.body())?,
                    no: child(if_false.body())?,
                }
            }
            _ => return None,
        }
    };
    Some(FoldEdit {
        output,
        slot: slot.index(),
        store,
        result: result.index(),
        producer,
        capacity: match &change {
            Change::Unchanged => 1,
            Change::Updates(updates) => updates.capacity(),
            Change::Branch { yes, no } => yes.capacity.max(no.capacity),
        },
        change,
    })
}

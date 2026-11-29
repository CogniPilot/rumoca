//! A fold's private carries can receive sparse replacements or provide the
//! storage for a checked chain of consuming updates and nested folds.
use serde::Serialize;

use super::super::{
    SolveOperation, SolveRegisterId, SolveRegisterPlacement, SolveSlotPlacement, SolveStorageClass,
    TypedProgram,
};
use super::register_uses::RegisterUses;
use updates::SparseUpdates;

mod direct;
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
    Direct {
        registers: Vec<usize>,
    },
}

pub(super) fn plan(op: &SolveOperation) -> Option<Vec<FoldEdit>> {
    let SolveOperation::Fold { transition, .. } = op else {
        return None;
    };
    let uses = RegisterUses::for_program(transition.body());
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
    whole_carry_abi: bool,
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
    let change = change(
        program,
        uses,
        result,
        producer,
        store,
        inputs,
        whole_carry_abi,
    )?;
    Some(FoldEdit {
        output,
        slot: slot.index(),
        store,
        result: result.index(),
        producer,
        capacity: match &change {
            Change::Unchanged | Change::Direct { .. } => 1,
            Change::Updates(updates) => updates.capacity(),
            Change::Branch { yes, no } => yes.capacity.max(no.capacity),
        },
        change,
    })
}

fn change(
    program: &TypedProgram,
    uses: &RegisterUses,
    result: SolveRegisterId,
    producer: usize,
    store: usize,
    inputs: &[usize],
    whole_carry_abi: bool,
) -> Option<Change> {
    if input(program, result).is_some_and(|arg| inputs.contains(&arg)) {
        return Some(Change::Unchanged);
    }
    let sparse = match program.operations()[producer].operation() {
        SolveOperation::UpdateElement { .. }
        | SolveOperation::UpdateSlice { .. }
        | SolveOperation::UpdateView { .. } => {
            SparseUpdates::collect(program, uses, result, store, inputs, whole_carry_abi)
                .map(Change::Updates)
        }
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
                    &RegisterUses::for_program(program),
                    0,
                    &child_inputs,
                    false,
                )
                .map(Box::new)
            };
            Some(Change::Branch {
                yes: child(if_true.body())?,
                no: child(if_false.body())?,
            })
        }
        _ => None,
    };
    sparse.or_else(|| {
        if !whole_carry_abi {
            return None;
        }
        let registers = direct::registers(program, uses, result, store, inputs)?;
        Some(Change::Direct { registers })
    })
}

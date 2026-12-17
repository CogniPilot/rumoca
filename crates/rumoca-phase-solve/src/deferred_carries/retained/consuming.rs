//! Reuse a retained private carry when a nested fold consumes its last reader.

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterHome as Home, SolveRegisterId as Reg,
    SolveRegisterPlacement, TypedProgram,
};
use std::collections::{BTreeMap, BTreeSet};

use super::{CarryHome, DeferredFoldCarries, argument, private_root};

pub(super) fn prepare(
    enclosing: &TypedProgram,
    operation: &Op,
    deferred: Option<&DeferredFoldCarries>,
    consumable: &BTreeSet<usize>,
) -> BTreeMap<usize, usize> {
    let Some(deferred) = deferred.filter(|_| !consumable.is_empty()) else {
        return BTreeMap::new();
    };
    let Op::Fold {
        destinations,
        captures,
        state_captures,
        transition,
        ..
    } = operation
    else {
        return BTreeMap::new();
    };
    let body = transition.body();
    if !state_captures.is_empty()
        || !body.assigned_state_inputs().is_empty()
        || !body.assigned_state_outputs().is_empty()
        || body.runtime_tensor_count() != 0
        || !disjoint_inputs(enclosing, captures)
    {
        return BTreeMap::new();
    }
    let storage = enclosing.storage_plan();
    let eligible = |carry| {
        consumable.contains(&carry)
            && destinations.get(carry).is_some_and(|reg| {
                matches!(
                    storage.registers()[reg.index()],
                    SolveRegisterPlacement::Frame { .. }
                ) && matches!(
                    private_root(storage.aliases().registers(), reg.index()),
                    Some(CarryHome::Register(_))
                )
            })
    };
    deferred
        .folds()
        .iter()
        .flat_map(|(&index, positions)| {
            positions
                .iter()
                .filter_map(move |&position| consume_seed(body, index, position, eligible))
        })
        .collect()
}

fn disjoint_inputs(body: &TypedProgram, captures: &[Reg]) -> bool {
    let homes = body.storage_plan().aliases().registers();
    captures
        .iter()
        .all(|reg| matches!(homes[reg.index()], Home::InputSlot { .. }))
}

fn consume_seed(
    body: &TypedProgram,
    index: usize,
    position: usize,
    eligible: impl Fn(usize) -> bool,
) -> Option<(usize, usize)> {
    let Op::Fold {
        initial,
        captures,
        state_captures,
        destinations,
        ..
    } = body.operations()[index].operation()
    else {
        return None;
    };
    if !state_captures.is_empty()
        || body.print_plan().has_fold_limit(index)
        || !body.print_plan().has_fold_edit(index)
    {
        return None;
    }
    let source = *initial.get(position)?;
    let homes = body.storage_plan().aliases().registers();
    let Home::InputSlot { slot } = homes[source.index()] else {
        return None;
    };
    let carry = argument(body, slot)?;
    let matches_source = |reg: Reg| homes[reg.index()] == Home::InputSlot { slot };
    if !eligible(carry)
        || initial
            .iter()
            .copied()
            .filter(|&r| matches_source(r))
            .count()
            != 1
        || captures.iter().copied().any(matches_source)
        || has_reader_outside_fold(body, index, matches_source)
    {
        return None;
    }
    Some((destinations.get(position)?.index(), carry))
}

fn has_reader_outside_fold(
    body: &TypedProgram,
    fold: usize,
    matches_source: impl Fn(Reg) -> bool,
) -> bool {
    body.operations().iter().enumerate().any(|(index, issued)| {
        if index == fold {
            return false;
        }
        let mut reads = false;
        issued
            .operation()
            .visit_input_registers(|register| reads |= matches_source(register));
        reads
    })
}

//! A fold's private carries can receive sparse replacements or provide the
//! storage for a checked chain of consuming updates and nested folds.
use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveOperation, SolveRegisterId, SolveRegisterPlacement, SolveSlotPlacement, SolveStorageClass,
    TypedProgram,
};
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
    Direct(direct::Trace),
}

impl FoldEdit {
    pub(super) fn arms(&self, operation: usize) -> Option<[&Self; 2]> {
        match &self.change {
            Change::Branch { yes, no } if self.producer == operation => Some([yes, no]),
            Change::Direct(trace) => trace.arms(operation),
            _ => None,
        }
    }

    /// For a whole-carry Direct edit: the carried output and the transition
    /// registers that keep that carry's storage.
    pub(super) fn direct_carry(&self) -> Option<(usize, &[usize])> {
        match &self.change {
            Change::Direct(trace) => Some((self.output, trace.registers())),
            Change::Unchanged | Change::Updates(_) | Change::Branch { .. } => None,
        }
    }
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
    let output_write = OutputWrite::find(program, uses, output)?;
    let change = change(program, uses, &output_write, inputs, whole_carry_abi)?;
    Some(output_write.edit(change))
}

struct OutputWrite {
    output: usize,
    slot: usize,
    store: usize,
    result: SolveRegisterId,
    producer: usize,
}

impl OutputWrite {
    fn find(program: &TypedProgram, uses: &RegisterUses, output: usize) -> Option<Self> {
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
        let output_is_read = ops.iter().any(
            |op| matches!(op.operation(), SolveOperation::Load { slot: read, .. } if *read == slot),
        );
        if stores.next().is_some() || output_is_read {
            return None;
        }
        let producer = uses.producer(result, store)?;
        Some(Self {
            output,
            slot: slot.index(),
            store,
            result,
            producer,
        })
    }

    fn edit(self, change: Change) -> FoldEdit {
        FoldEdit {
            output: self.output,
            slot: self.slot,
            store: self.store,
            result: self.result.index(),
            producer: self.producer,
            capacity: match &change {
                Change::Unchanged | Change::Direct(_) => 1,
                Change::Updates(updates) => updates.capacity(),
                Change::Branch { yes, no } => yes.capacity.max(no.capacity),
            },
            change,
        }
    }
}

fn change(
    program: &TypedProgram,
    uses: &RegisterUses,
    output: &OutputWrite,
    inputs: &[usize],
    whole_carry_abi: bool,
) -> Option<Change> {
    let OutputWrite {
        result,
        producer,
        store,
        ..
    } = *output;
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
        // An `elseif` arm reads the tuple its guard returned, so only a
        // two-way conditional forwards the carry through its arms.
        SolveOperation::Conditional {
            destinations,
            captures,
            if_true,
            else_ifs,
            otherwise: if_false,
            ..
        } if else_ifs.is_empty() && destinations.len() == 1 && uses.only_used_at(result, store) => {
            (|| {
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
            })()
        }
        _ => None,
    };
    sparse.or_else(|| {
        if !whole_carry_abi {
            return None;
        }
        let (argument, trace) = direct::trace(program, uses, result, store)?;
        inputs.contains(&argument).then_some(Change::Direct(trace))
    })
}

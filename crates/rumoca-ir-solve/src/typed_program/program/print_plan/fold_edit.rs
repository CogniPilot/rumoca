//! A fold's private carries can receive sparse replacements or provide the
//! storage for a checked chain of consuming updates and nested folds.
use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveFoldHome, SolveOperation, SolveRegisterId, SolveRegisterPlacement, SolveSlotPlacement,
    SolveSpannedOperation, SolveStorageClass, TypedProgram,
};
use updates::SparseUpdates;

mod cells;
mod direct;
mod updates;

pub use cells::SolvePassCells;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct FoldEdit {
    output: usize,
    slot: usize,
    store: usize,
    result: usize,
    producer: usize,
    capacity: u32,
    change: Change,
    /// A checked direct trace for a sparse edit. An update must also match
    /// the home issued by Solve lowering. A branch retains this trace when
    /// both arms consume the same private carry or leave it unchanged.
    #[serde(skip)]
    home: Option<direct::Trace>,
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
    /// The fold output (carry position) this edit describes.
    pub(super) const fn output(&self) -> usize {
        self.output
    }

    /// Whether this carry leaves a pass as one contiguous span written by one
    /// update and read by nothing else in the pass.
    pub(super) fn is_one_contiguous_write(&self) -> bool {
        matches!(&self.change, Change::Updates(updates) if updates.is_one_contiguous_write())
    }

    /// The checked trace along which a pass can edit this carry in its own
    /// storage: a Direct edit's, or the one sparse updates or a sparse
    /// branch keep beside their edit (`home`).
    fn in_place_trace(&self) -> Option<&direct::Trace> {
        match (&self.change, &self.home) {
            (Change::Direct(trace), _)
            | (Change::Updates(_) | Change::Branch { .. }, Some(trace)) => Some(trace),
            (Change::Unchanged, _) | (Change::Updates(_) | Change::Branch { .. }, None) => None,
        }
    }

    /// Whether a pass edits this carry in its own storage along a checked
    /// trace.
    pub(super) fn has_in_place_trace(&self) -> bool {
        self.in_place_trace().is_some()
    }

    /// The checked whole-carry interface for a sparse branch, if available.
    #[must_use]
    pub fn direct_branch(&self) -> Option<Self> {
        if !matches!(self.change, Change::Branch { .. }) {
            return None;
        }
        Some(Self {
            output: self.output,
            slot: self.slot,
            store: self.store,
            result: self.result,
            producer: self.producer,
            capacity: 1,
            change: Change::Direct(self.home.clone()?),
            home: None,
        })
    }

    /// The edits of the arms of the conditional at `operation`, in region
    /// order: the true arm, each `elseif` body, then `otherwise`.
    pub(super) fn arms(&self, operation: usize) -> Option<Vec<&Self>> {
        match &self.change {
            Change::Branch { yes, no } if self.producer == operation => Some(vec![yes, no]),
            Change::Direct(trace) => trace.arms(operation),
            _ => None,
        }
    }

    /// For a whole-carry edit that keeps the carry in its own storage: the
    /// carried output and the transition registers that keep that storage.
    /// A Direct edit always does. Sparse updates do when their chain also
    /// traces to the carried input as a Direct edit would (`home`): one
    /// checked element update of a large carry is planned as sparse
    /// updates, and the same chain can still run on the carry's own cells.
    pub(super) fn direct_carry(&self) -> Option<(usize, &[usize])> {
        match (&self.change, &self.home) {
            (Change::Direct(trace), _) | (Change::Updates(_), Some(trace)) => {
                Some((self.output, trace.registers()))
            }
            (Change::Unchanged | Change::Updates(_) | Change::Branch { .. }, _) => None,
        }
    }
}

pub(super) fn plan(spanned: &SolveSpannedOperation) -> Option<Vec<FoldEdit>> {
    let SolveOperation::Fold { transition, .. } = spanned.operation() else {
        return None;
    };
    let issued = |output: usize| {
        spanned
            .fold_homes()
            .and_then(|homes| homes.get(output))
            .and_then(Option::as_ref)
    };
    let uses = RegisterUses::for_program(transition.body());
    let edits: Vec<_> = transition
        .outputs()
        .iter()
        .enumerate()
        .filter(|(_, ty)| ty.scalar_count() > 1)
        .filter_map(|(output, _)| {
            region(
                transition.body(),
                &uses,
                output,
                &[output],
                true,
                issued(output),
            )
        })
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
    issued: Option<&SolveFoldHome>,
) -> Option<FoldEdit> {
    let output_write = OutputWrite::find(program, uses, output)?;
    let change = change(program, uses, &output_write, inputs, whole_carry_abi)?;
    let home = match &change {
        Change::Branch { .. } => {
            whole_carry_trace(program, uses, &output_write, inputs, whole_carry_abi)
        }
        Change::Updates(_) => issued.and_then(|issued| {
            whole_carry_trace(program, uses, &output_write, inputs, whole_carry_abi)
                .filter(|trace| traces(trace, issued))
        }),
        _ => None,
    };
    let mut edit = output_write.edit(change);
    edit.home = home;
    Some(edit)
}

/// Whether `trace` (from the output store's source back) is the issued
/// chain (first link to last).
fn traces(trace: &direct::Trace, issued: &SolveFoldHome) -> bool {
    trace
        .registers()
        .iter()
        .rev()
        .copied()
        .eq(issued.registers().iter().map(|register| register.index()))
}

/// The Direct trace of a whole carry's output write, when it reaches one of
/// the carried `inputs` and the carry has the whole-carry interface.
fn whole_carry_trace(
    program: &TypedProgram,
    uses: &RegisterUses,
    output: &OutputWrite,
    inputs: &[usize],
    whole_carry_abi: bool,
) -> Option<direct::Trace> {
    if !whole_carry_abi {
        return None;
    }
    let (argument, trace) = direct::trace(program, uses, output.result, output.store)?;
    inputs.contains(&argument).then_some(trace)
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
            home: None,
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
        // A sparse branch returns one delta per arm and is dispatched two
        // ways; an `elseif` chain keeps the carry in place along a Direct
        // trace instead (below), when every arm reaches the same carry.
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
                        None,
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
        whole_carry_trace(program, uses, output, inputs, whole_carry_abi).map(Change::Direct)
    })
}

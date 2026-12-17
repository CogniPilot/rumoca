//! Bind a staged fold branch to a private carry after its last incoming read.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRealFormat, SolveRegisterHome as Home, SolveRegisterId as Reg,
    SolveRegisterPlacement, SolveScalarType, SolveSlotPlacement, SolveStorageClass, TypedProgram,
};
use serde::Serialize;

use super::super::final_output;

/// The result registers which can use the calling fold's own output buffers.
#[derive(Debug, Default, Serialize)]
pub struct EarlyFoldOutputs {
    candidates: BTreeMap<usize, PublishedRegister>,
}

#[derive(Clone, Copy, Debug, Serialize)]
struct PublishedRegister {
    output: usize,
    producer: usize,
}

/// The cases eligible for the selected fold ABI.
#[derive(Serialize)]
pub struct PublishedFoldOutputs {
    registers: BTreeMap<usize, usize>,
    published: BTreeSet<usize>,
    staged_producers: BTreeSet<usize>,
}

impl EarlyFoldOutputs {
    /// Reuse the private plan only for results the fold will actually publish.
    pub fn publishing(&self, retained: &[usize]) -> Option<PublishedFoldOutputs> {
        let mut outputs = PublishedFoldOutputs {
            registers: BTreeMap::new(),
            published: BTreeSet::new(),
            staged_producers: BTreeSet::new(),
        };
        for (&reg, selected) in &self.candidates {
            if !retained.contains(&selected.output) {
                outputs.registers.insert(reg, selected.output);
                outputs.published.insert(selected.output);
                outputs.staged_producers.insert(selected.producer);
            }
        }
        (!outputs.registers.is_empty()).then_some(outputs)
    }
}

pub(super) fn prepare(parent: &TypedProgram, ordinal: usize) -> Option<EarlyFoldOutputs> {
    let Op::Fold {
        destinations,
        captures,
        transition,
        state_captures,
        ..
    } = parent.operations()[ordinal].operation()
    else {
        return None;
    };
    if !state_captures.is_empty()
        || parent.print_plan().has_fold_edit(ordinal)
        || parent.print_plan().has_fold_limit(ordinal)
    {
        return None;
    }
    let transition = transition.body();
    if !transition.assigned_state_inputs().is_empty()
        || !transition.assigned_state_outputs().is_empty()
        || transition.runtime_tensor_count() != 0
    {
        return None;
    }
    let roots = private_roots(parent, destinations, captures)?;
    let mut plan = EarlyFoldOutputs::default();
    for (output, root) in roots.into_iter().enumerate() {
        if !matches!(root, PrivateRoot::Register(_)) {
            continue;
        }
        let Some((register, producer)) = published_register(transition, output) else {
            continue;
        };
        plan.candidates
            .insert(register.index(), PublishedRegister { output, producer });
    }
    (!plan.candidates.is_empty()).then_some(plan)
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum PrivateRoot {
    Register(usize),
    Output(usize),
}

fn private_roots(
    parent: &TypedProgram,
    destinations: &[Reg],
    captures: &[Reg],
) -> Option<Vec<PrivateRoot>> {
    let storage = parent.storage_plan();
    let homes = storage.aliases().registers();
    let root = |register: Reg| match homes[register.index()] {
        Home::Own => Some(PrivateRoot::Register(register.index())),
        Home::Register { register } if homes[register] == Home::Own => {
            Some(PrivateRoot::Register(register))
        }
        Home::OutputSlot { slot } => Some(PrivateRoot::Output(slot)),
        _ => None,
    };
    let roots = destinations
        .iter()
        .copied()
        .map(root)
        .collect::<Option<Vec<_>>>()?;
    let disjoint: BTreeSet<_> = roots.iter().copied().collect();
    if disjoint.len() != destinations.len()
        || captures
            .iter()
            .copied()
            .filter_map(root)
            .any(|root| disjoint.contains(&root))
        || destinations.iter().any(|register| {
            !matches!(
                storage.registers()[register.index()],
                SolveRegisterPlacement::Frame { .. }
            )
        })
    {
        return None;
    }
    Some(roots)
}

fn published_register(body: &TypedProgram, output: usize) -> Option<(Reg, usize)> {
    let (store, source) = final_output(body, output)?;
    let slot = body
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .nth(output)?;
    let ty = &body.register_types()[source.index()];
    let homes = body.storage_plan().aliases().registers();
    if ty.scalar_count() <= 1
        || ty.element_type()
            != (SolveScalarType::Real {
                format: SolveRealFormat::Binary64,
            })
        || homes[source.index()]
            != (Home::OutputSlot {
                slot: slot.id().index(),
            })
        || homes
            .iter()
            .enumerate()
            .any(|(index, home)| index != source.index() && *home == homes[source.index()])
        || body
            .storage_plan()
            .private_assigned_publications()
            .any(|(register, _)| register == source.index())
    {
        return None;
    }
    let mut producers = body.operations().iter().enumerate().filter(|(_, issued)| {
        let mut writes = false;
        issued
            .operation()
            .visit_output_registers(|register| writes |= register == source);
        writes
    });
    let (producer, issued) = producers.next()?;
    if producers.next().is_some()
        || producer >= store
        || !staged_branch(issued.operation())
        || !staged_input_uses(body, output, producer)
    {
        return None;
    }
    Some((source, producer))
}

fn staged_branch(operation: &Op) -> bool {
    match operation {
        Op::AssignedConditional { .. } => true,
        Op::Conditional { else_ifs, .. } => else_ifs.is_empty(),
        _ => false,
    }
}

fn staged_input_uses(body: &TypedProgram, argument: usize, producer: usize) -> bool {
    let storage = body.storage_plan();
    let roots = storage.aliases().registers();
    let input = storage
        .slots()
        .iter()
        .position(|slot| *slot == SolveSlotPlacement::Argument { argument });
    let Some(slot) = input else {
        // Written arguments have local copies made before the transition runs.
        return storage.slots().iter().any(|slot| {
            matches!(slot, SolveSlotPlacement::Frame { argument: Some(input), .. } if *input == argument)
        });
    };
    let borrowed = |register: Reg| roots[register.index()] == Home::InputSlot { slot };
    let last_reads = storage.fusion().last_reads();
    if roots.iter().enumerate().any(|(register, home)| {
        *home == (Home::InputSlot { slot })
            && last_reads[register].is_some_and(|last| last > producer)
    }) {
        return false;
    }
    // A staged conditional copies its returned values. A view, call identity
    // result, or assigned-state snapshot may retain the incoming address.
    body.operations().iter().all(|issued| {
        let operation = issued.operation();
        let mut uses = false;
        operation.visit_input_registers(|register| uses |= borrowed(register));
        !uses || staged_branch(operation)
    })
}

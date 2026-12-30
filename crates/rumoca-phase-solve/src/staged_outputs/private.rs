//! Reuse privately owned result storage at the proved producer.

mod device;
mod early_publication;
mod in_place;

pub use early_publication::{EarlyFoldOutputs, PublishedFoldOutputs};

pub use in_place::InPlaceCarry;

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::marker::PhantomData;

use rumoca_ir_solve::{
    SolveFoldEdit, SolveOperation as Op, SolvePureCallTable, SolveRegisterHome as Home,
    SolveRegisterId as Reg, SolveRegisterPlacement, SolveStorageClass as Storage, SolveVisitor,
    TypedProgram, walk_typed_program,
};
use serde::Serialize;

use super::{StagedCallOutput, final_output, last_producer};

/// A temporary update chain whose last element update can use the same
/// buffer as its earlier updates when the output is a bound private array.
#[derive(Default, Serialize)]
pub struct BoundUpdates {
    homes: BTreeMap<usize, usize>,
    consumed: BTreeSet<usize>,
}

impl BoundUpdates {
    pub fn is_empty(&self) -> bool {
        self.homes.is_empty()
    }
}

/// Host interfaces that keep the first call result in disjoint frame cells.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum LocalCallResult {
    StagedOnly,
    AlsoBound,
}

/// Plans for exact typed bodies and their checked private host interfaces.
#[derive(Default)]
pub struct PrivateStagedOutputs<'a> {
    updates: BTreeMap<usize, BoundUpdates>,
    transitions: BTreeMap<usize, BTreeMap<usize, StagedCallOutput>>,
    branches: BTreeMap<usize, StagedCallOutput>,
    in_place: BTreeMap<usize, BTreeMap<usize, InPlaceCarry>>,
    early_outputs: BTreeMap<usize, BTreeMap<usize, EarlyFoldOutputs>>,
    local_call_results: BTreeMap<usize, BTreeMap<usize, LocalCallResult>>,
    private_destination_calls: BTreeMap<usize, BTreeSet<usize>>,
    direct_fold_edits: BTreeMap<usize, BTreeMap<usize, Vec<SolveFoldEdit>>>,
    source: PhantomData<&'a TypedProgram>,
}

impl<'a> PrivateStagedOutputs<'a> {
    pub fn for_table(table: &'a SolvePureCallTable) -> Self {
        let mut plans = Self::default();
        let mut collector = Collector(&mut plans);
        for owner in table.owners() {
            let Ok(()) = collector.visit_typed_program(owner.body());
        }
        plans
    }

    pub fn for_body(body: &'a TypedProgram) -> Self {
        let mut plans = Self::default();
        let Ok(()) = Collector(&mut plans).visit_typed_program(body);
        plans
    }

    pub fn bound_updates(&self, body: &TypedProgram) -> Option<&BoundUpdates> {
        self.updates.get(&std::ptr::from_ref(body).addr())
    }

    pub fn fold_output(
        &self,
        parent: &TypedProgram,
        operation: usize,
    ) -> Option<&StagedCallOutput> {
        self.transitions
            .get(&std::ptr::from_ref(parent).addr())?
            .get(&operation)
    }

    /// The result a conditional arm builds directly in the conditional's
    /// destination, when that destination is a fresh private cell.
    pub fn branch_output(&self, branch: &TypedProgram) -> Option<&StagedCallOutput> {
        self.branches.get(&std::ptr::from_ref(branch).addr())
    }

    pub fn early_outputs(
        &self,
        parent: &TypedProgram,
        operation: usize,
    ) -> Option<&EarlyFoldOutputs> {
        self.early_outputs
            .get(&std::ptr::from_ref(parent).addr())?
            .get(&operation)
    }

    pub fn in_place_carry(&self, parent: &TypedProgram, operation: usize) -> Option<&InPlaceCarry> {
        self.in_place
            .get(&std::ptr::from_ref(parent).addr())?
            .get(&operation)
    }

    /// Interfaces with fresh private cells for this exact call's first result.
    pub fn local_call_result(
        &self,
        body: &TypedProgram,
        operation: usize,
    ) -> Option<LocalCallResult> {
        self.local_call_results
            .get(&std::ptr::from_ref(body).addr())?
            .get(&operation)
            .copied()
    }

    /// Whether this call passes every result fresh cells of the caller's own,
    /// disjoint from each argument and from every other result, which no
    /// printer binding moves into a caller output. Such a call site meets the
    /// callee's private-output interface: it may build each result in place.
    pub fn private_call_destinations(&self, body: &TypedProgram, operation: usize) -> bool {
        self.private_destination_calls
            .get(&std::ptr::from_ref(body).addr())
            .is_some_and(|calls| calls.contains(&operation))
    }

    /// The branch edits that can use the calling fold's private carry.
    pub fn direct_fold_edits(
        &self,
        body: &TypedProgram,
    ) -> Option<&BTreeMap<usize, Vec<SolveFoldEdit>>> {
        self.direct_fold_edits.get(&std::ptr::from_ref(body).addr())
    }
}

// Only the constructors can populate plans. The walk follows regions owned
// by the source borrowed for the lifetime of the resulting proof.
struct Collector<'plans, 'source>(&'plans mut PrivateStagedOutputs<'source>);

impl SolveVisitor for Collector<'_, '_> {
    type Error = Infallible;

    fn visit_typed_program(&mut self, program: &TypedProgram) -> Result<(), Self::Error> {
        walk_typed_program(self, program)?;
        let updates = bound_updates(program);
        let key = std::ptr::from_ref(program).addr();
        if !updates.is_empty() {
            self.0.updates.insert(key, updates);
        }
        let calls = local_call_results(program, self.0.updates.get(&key));
        if !calls.is_empty() {
            self.0.local_call_results.insert(key, calls);
        }
        let private = private_destination_calls(program, self.0.updates.get(&key));
        if !private.is_empty() {
            self.0.private_destination_calls.insert(key, private);
        }
        let edits = direct_fold_edits(program);
        if !edits.is_empty() {
            self.0.direct_fold_edits.insert(key, edits);
        }
        let early: BTreeMap<_, _> = program
            .operations()
            .iter()
            .enumerate()
            .filter_map(|(index, _)| Some((index, early_publication::prepare(program, index)?)))
            .collect();
        if !early.is_empty() {
            self.0.early_outputs.insert(key, early);
        }
        let folds = program
            .operations()
            .iter()
            .enumerate()
            .filter_map(|(i, _)| {
                let (operation, caller_output, child_output) = private_transition(program, i)?;
                Some((
                    i,
                    StagedCallOutput {
                        operation,
                        caller_output,
                        child_output,
                    },
                ))
            })
            .collect::<BTreeMap<_, _>>();
        if !folds.is_empty() {
            let in_place: BTreeMap<_, _> = folds
                .iter()
                .filter_map(|(&index, output)| {
                    Some((index, in_place::prepare(self.0, program, index, output)?))
                })
                .collect();
            if !in_place.is_empty() {
                self.0.in_place.insert(key, in_place);
            }
            self.0.transitions.insert(key, folds);
        }
        for issued in program.operations() {
            self.0
                .branches
                .extend(branch_outputs(program, issued.operation()));
        }
        Ok(())
    }
}

fn direct_fold_edits(body: &TypedProgram) -> BTreeMap<usize, Vec<SolveFoldEdit>> {
    body.print_plan()
        .fold_edit_plans()
        .filter_map(|(operation, edits)| {
            let mut replacement = None;
            for (index, original) in edits.iter().enumerate() {
                if let Some(direct) = original.direct_branch() {
                    replacement.get_or_insert_with(|| edits.to_vec())[index] = direct;
                }
            }
            replacement.map(|edits| (operation, edits))
        })
        .collect()
}

fn local_call_results(
    body: &TypedProgram,
    updates: Option<&BoundUpdates>,
) -> BTreeMap<usize, LocalCallResult> {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let assigned = storage
        .private_assigned_publications()
        .map(|(register, _)| register)
        .collect::<BTreeSet<_>>();
    let mut first_definition = vec![None; homes.len()];
    let mut calls = BTreeMap::new();
    for (index, issued) in body.operations().iter().enumerate() {
        let operation = issued.operation();
        operation.visit_output_registers(|register| {
            if let Some(root) = staged_root(homes, register) {
                first_definition[root].get_or_insert(index);
            }
        });
        let Op::Call {
            arguments,
            destinations,
            ..
        } = operation
        else {
            continue;
        };
        let Some(&result) = destinations.first() else {
            continue;
        };
        let root = result.index();
        if staged_root(homes, result) == Some(root)
            && !body.register_types()[root].dimensions().is_empty()
            && first_definition[root] == Some(index)
            && arguments
                .iter()
                .all(|&arg| staged_root(homes, arg) != Some(root))
        {
            let remains_local = homes[root] == Home::Own
                && !assigned.contains(&root)
                && !updates.is_some_and(|plan| plan.homes.contains_key(&root));
            let plan = if remains_local {
                LocalCallResult::AlsoBound
            } else {
                LocalCallResult::StagedOnly
            };
            calls.insert(index, plan);
        }
    }
    calls
}

/// SOLVE-C145: calls whose results each own fresh cells first defined by the call.
/// A register homed in its own cells shares them with no argument (those
/// are defined earlier) and with no other result. A register homed in an
/// output slot is the slot's only final producer: a staged interface pins
/// it to cells of its own, and a private or bound interface binds it to the
/// caller's destination, which is private in turn. An assigned publication
/// or a bound update chain would print the register into a caller output
/// outside these rules, so either one refuses the call.
fn private_destination_calls(
    body: &TypedProgram,
    updates: Option<&BoundUpdates>,
) -> BTreeSet<usize> {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let assigned = storage
        .private_assigned_publications()
        .map(|(register, _)| register)
        .collect::<BTreeSet<_>>();
    let mut defined = vec![false; homes.len()];
    let mut calls = BTreeSet::new();
    for (index, issued) in body.operations().iter().enumerate() {
        let operation = issued.operation();
        if let Op::Call { destinations, .. } = operation
            && !destinations.is_empty()
            && destinations.iter().all(|&result| {
                let root = result.index();
                matches!(homes[root], Home::Own | Home::OutputSlot { .. })
                    && !defined[root]
                    && !assigned.contains(&root)
                    && !updates.is_some_and(|plan| plan.homes.contains_key(&root))
            })
        {
            calls.insert(index);
        }
        operation.visit_output_registers(|register| {
            if let Some(slot) = defined.get_mut(register.index()) {
                *slot = true;
            }
        });
    }
    calls
}

fn staged_root(homes: &[Home], register: Reg) -> Option<usize> {
    // A staged ABI allocates a pinned cell for an output-homed register.
    match homes[register.index()] {
        Home::OutputSlot { .. } => Some(register.index()),
        _ => private_root(homes, register),
    }
}

fn bound_updates(body: &TypedProgram) -> BoundUpdates {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let mut starts = BTreeSet::new();
    let mut result = BoundUpdates::default();
    for (index, issued) in body.operations().iter().enumerate() {
        let Op::UpdateElement {
            destination,
            aggregate,
            ..
        } = *issued.operation()
        else {
            continue;
        };
        if homes[destination.index()] == Home::Own {
            starts.insert(destination.index());
        }
        let Home::OutputSlot { slot } = homes[destination.index()] else {
            continue;
        };
        let Some(root) = private_root(homes, aggregate) else {
            continue;
        };
        if !starts.contains(&root)
            || storage.fusion().last_reads()[aggregate.index()] != Some(index)
        {
            continue;
        }
        let Some(output) = output_ordinal(body, slot) else {
            continue;
        };
        let Some((store, source)) = final_output(body, output) else {
            continue;
        };
        if store > index && source == destination {
            result.homes.insert(root, destination.index());
            result.consumed.insert(index);
        }
    }
    result
}

fn output_ordinal(body: &TypedProgram, slot: usize) -> Option<usize> {
    body.slots()
        .iter()
        .filter(|slot| slot.storage() == Storage::Output)
        .position(|output| output.id().index() == slot)
}

fn private_root(homes: &[Home], register: Reg) -> Option<usize> {
    match homes[register.index()] {
        Home::Own => Some(register.index()),
        Home::Register { register } if homes[register] == Home::Own => Some(register),
        _ => None,
    }
}

fn private_transition(parent: &TypedProgram, ordinal: usize) -> Option<(usize, usize, usize)> {
    let Op::Fold {
        destinations,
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
        || !private_carries(parent, destinations)
    {
        return None;
    }
    let body = transition.body();
    if !body.assigned_state_types().is_empty() || body.runtime_tensor_count() != 0 {
        return None;
    }
    let (operation, results) = last_producer(body)?;
    if !matches!(
        body.operations()[operation].operation(),
        Op::Conditional { .. }
    ) {
        return None;
    }
    let (output, child) =
        largest_forwarded_output(body, operation, results, destinations.len(), |source| {
            body.register_types()[source.index()]
                .dimensions()
                .is_empty()
        })?;
    Some((operation, output, child))
}

/// The plans of a conditional's arms, keyed by each arm body's address.
fn branch_outputs(program: &TypedProgram, operation: &Op) -> Vec<(usize, StagedCallOutput)> {
    let Op::Conditional {
        destinations,
        if_true,
        else_ifs,
        otherwise,
        ..
    } = operation
    else {
        return Vec::new();
    };
    if !fresh_destinations(program, destinations) {
        return Vec::new();
    }
    std::iter::once(&**if_true)
        .chain(else_ifs.iter().map(|arm| arm.body()))
        .chain(std::iter::once(&**otherwise))
        .filter_map(|arm| {
            let plan = private_branch(arm.body(), destinations.len())?;
            Some((std::ptr::from_ref(arm.body()).addr(), plan))
        })
        .collect()
}

/// A conditional arm builds its largest final call result in the
/// conditional's destination. The destination is a fresh cell of the parent,
/// disjoint from every capture, so no arm input observes it early, and the
/// arm's other results are its own frame arrays, so any of them may be stored
/// after. A nested conditional is not forwarded: that would print its arms
/// with staged outputs in place of the bound outputs they have now.
fn private_branch(body: &TypedProgram, outputs: usize) -> Option<StagedCallOutput> {
    if !body.assigned_state_types().is_empty() || body.runtime_tensor_count() != 0 {
        return None;
    }
    let (operation, results) = last_producer(body)?;
    if !matches!(body.operations()[operation].operation(), Op::Call { .. }) {
        return None;
    }
    let (caller_output, child_output) =
        largest_forwarded_output(body, operation, results, outputs, |_| true)?;
    Some(StagedCallOutput {
        operation,
        caller_output,
        child_output,
    })
}

/// The largest output whose final value is a result of `operation`, read
/// only by its store, after which the body only stores completed values. A
/// value stored after the forwarded one must be a frame array the `tail`
/// admits.
fn largest_forwarded_output(
    body: &TypedProgram,
    operation: usize,
    results: &[Reg],
    outputs: usize,
    tail: impl Fn(Reg) -> bool + Copy,
) -> Option<(usize, usize)> {
    let mut selected = None;
    for output in 0..outputs {
        let Some((store, source)) = final_output(body, output) else {
            continue;
        };
        if store <= operation
            || body.register_sole_read(source) != Some(store)
            || !private_tail(body, operation, source, tail)
        {
            continue;
        }
        let Some(child_output) = results.iter().position(|&result| result == source) else {
            continue;
        };
        let extent = body.register_types()[source.index()].scalar_count();
        if selected.is_none_or(|(largest, _, _)| extent > largest) {
            selected = Some((extent, output, child_output));
        }
    }
    selected.map(|(_, output, child)| (output, child))
}

/// Every destination is a frame array of its own cells. The frame gives a
/// region operation's captures and destinations disjoint storage, as both
/// stay live for its whole span.
fn fresh_destinations(body: &TypedProgram, destinations: &[Reg]) -> bool {
    let homes = body.storage_plan().aliases().registers();
    private_carries(body, destinations)
        && destinations
            .iter()
            .all(|register| homes[register.index()] == Home::Own)
}

fn private_carries(body: &TypedProgram, destinations: &[Reg]) -> bool {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let mut roots = BTreeSet::new();
    destinations.iter().all(|&register| {
        matches!(
            storage.registers()[register.index()],
            SolveRegisterPlacement::Frame { .. }
        ) && private_root(homes, register).is_some_and(|root| roots.insert(root))
    })
}

fn private_tail(
    body: &TypedProgram,
    last: usize,
    forwarded: Reg,
    admits: impl Fn(Reg) -> bool,
) -> bool {
    let placement = body.storage_plan().registers();
    body.operations()
        .iter()
        .enumerate()
        .all(|(i, issued)| match *issued.operation() {
            Op::Store { slot, source } if i > last => {
                matches!(
                    body.slots()[slot.index()].storage(),
                    Storage::Output | Storage::MethodLocal
                ) && (source == forwarded
                    || admits(source)
                        && matches!(
                            placement[source.index()],
                            SolveRegisterPlacement::Frame { .. }
                        ))
            }
            Op::Store { slot, .. } => body.slots()[slot.index()].storage() != Storage::Output,
            Op::Constant { .. } => true,
            _ => i <= last,
        })
}

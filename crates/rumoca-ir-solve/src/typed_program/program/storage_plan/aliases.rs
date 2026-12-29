//! Register aliasing facts of one program body.
//!
//! Instead of cells of its own, a register can take the location of:
//! - the input-buffer slot it loads read-only, an immutable external view;
//! - an output-buffer slot, when its final store is its last read and nothing
//!   loads or stores that slot between its definition and that store;
//! - the cells of the aggregate a functional update consumes, or of the
//!   entry value a fold consumes, when both live in the body's own cells.
//!   A fold result's planned output home can also yield to a private carry.
//! - the cells of a capture a conditional consumes, when one arm returns
//!   that capture unchanged as the result and no other arm loads it.
//!
//! The rules are applied in that order, each reading the locations the
//! earlier ones left, exactly as the in-process compiled target applied them
//! on its own; the plan now issues the resolved result. They are ported
//! unchanged from that target's `emit/typed_program/aliasing.rs` and the fold
//! rule of `emit/typed_program/storage.rs`. After resolving these aliases,
//! the constructor issues address-free scalar homes for complete lifetimes
//! with no reload or alias member. Physical-home consumers use this result.

use super::{SolveFusionPlan, SolveScalarLifetime};
use serde::Serialize;

use super::super::{
    SolveOperation, SolveProgramRegion, SolveRegisterId, SolveSlot, SolveSlotAccess, SolveSlotId,
    SolveSpannedOperation, SolveStorageClass, SolveValueType, TypedProgram,
};

/// Where one register's value lives once the alias rules are applied.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "home", rename_all = "snake_case")]
pub enum SolveRegisterHome {
    /// A scalar value whose complete lifetime needs no addressable cells.
    Scalar {
        /// Reissued from the source on replay, never accepted from wire data.
        #[serde(skip)]
        lifetime: SolveScalarLifetime,
    },
    /// Cells of its own.
    Own,
    /// The cells of input-buffer slot `slot`, read in place.
    InputSlot { slot: usize },
    /// The cells of output-buffer slot `slot`.
    OutputSlot { slot: usize },
    /// The cells of register `register`, whose home is `Own`.
    Register { register: usize },
}

/// The resolved home of every register of one body.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveAliasPlan {
    homes: Box<[SolveRegisterHome]>,
}

impl SolveAliasPlan {
    /// `fusion` includes deferred readers; `unaliased` are
    /// output slots whose cells are written outside the body's stores, which
    /// no register may take.
    pub(in crate::typed_program) fn of(
        slots: &[SolveSlot],
        register_types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        fusion: &SolveFusionPlan,
        unaliased: &[usize],
    ) -> Self {
        let last_reads = fusion.last_reads();
        let mut homes = vec![SolveRegisterHome::Own; register_types.len()];
        let same_type = |register: SolveRegisterId, slot: SolveSlotId| {
            register_types.get(register.index())
                == slots.get(slot.index()).map(SolveSlot::value_type)
        };
        alias_read_only_loads(slots, operations, &same_type, &mut homes);
        alias_final_output_stores(
            slots, operations, last_reads, unaliased, &same_type, &mut homes,
        );
        alias_consumed_functional_updates(register_types, operations, last_reads, &mut homes);
        alias_consumed_fold_carries(register_types, operations, last_reads, &mut homes);
        alias_carried_conditional_captures(register_types, operations, last_reads, &mut homes);
        resolve_private_roots(&mut homes);
        super::scalar::issue(register_types, operations, fusion, &mut homes);
        Self {
            homes: homes.into_boxed_slice(),
        }
    }

    /// The home of each register.
    #[must_use]
    pub fn registers(&self) -> &[SolveRegisterHome] {
        &self.homes
    }
}

/// A later rule can relocate an earlier rule's source, e.g. an update
/// consuming a fold result whose entry the fold then takes. Every edge
/// goes to a previously issued operand. Compress in definition order
/// before scalar lifetimes and frame cells rely on the private roots.
fn resolve_private_roots(homes: &mut [SolveRegisterHome]) {
    for id in 0..homes.len() {
        if let SolveRegisterHome::Register { register } = homes[id]
            && let SolveRegisterHome::Register { register: root } = homes[register]
        {
            homes[id] = SolveRegisterHome::Register { register: root };
        }
    }
}

fn last_read_at(last_reads: &[Option<usize>], register: SolveRegisterId, index: usize) -> bool {
    last_reads.get(register.index()) == Some(&Some(index))
}

/// The register `register`'s cells belong to, when they are the body's own.
fn own_root(homes: &[SolveRegisterHome], register: SolveRegisterId) -> Option<usize> {
    match homes.get(register.index())? {
        SolveRegisterHome::Own => Some(register.index()),
        SolveRegisterHome::Register { register } => Some(*register),
        SolveRegisterHome::InputSlot { .. }
        | SolveRegisterHome::OutputSlot { .. }
        | SolveRegisterHome::Scalar { .. } => None,
    }
}

/// The registers that read an input buffer in place: the first alias rule,
/// which no later rule undoes into cells an update may take.
pub(super) fn input_views(
    slots: &[SolveSlot],
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
) -> Vec<bool> {
    let mut homes = vec![SolveRegisterHome::Own; register_types.len()];
    let same_type = |register: SolveRegisterId, slot: SolveSlotId| {
        register_types.get(register.index()) == slots.get(slot.index()).map(SolveSlot::value_type)
    };
    alias_read_only_loads(slots, operations, &same_type, &mut homes);
    homes
        .iter()
        .map(|home| matches!(home, SolveRegisterHome::InputSlot { .. }))
        .collect()
}

/// Only the call or region input buffer is an immutable external view.
/// Constant slots are also read-only but live in the body's own cells, and
/// aliasing one into a consumed update could corrupt a later load of it.
fn alias_read_only_loads(
    slots: &[SolveSlot],
    operations: &[SolveSpannedOperation],
    same_type: &impl Fn(SolveRegisterId, SolveSlotId) -> bool,
    homes: &mut [SolveRegisterHome],
) {
    for issued in operations {
        let SolveOperation::Load { destination, slot } = &issued.operation else {
            continue;
        };
        let input_view = slots.get(slot.index()).is_some_and(|declared| {
            declared.access() == SolveSlotAccess::ReadOnly
                && declared.storage() == SolveStorageClass::Input
        });
        if input_view
            && same_type(*destination, *slot)
            && let Some(home) = homes.get_mut(destination.index())
        {
            *home = SolveRegisterHome::InputSlot { slot: slot.index() };
        }
    }
}

fn alias_final_output_stores(
    slots: &[SolveSlot],
    operations: &[SolveSpannedOperation],
    last_reads: &[Option<usize>],
    unaliased: &[usize],
    same_type: &impl Fn(SolveRegisterId, SolveSlotId) -> bool,
    homes: &mut [SolveRegisterHome],
) {
    let definitions = definitions(homes.len(), operations);
    for (index, issued) in operations.iter().enumerate() {
        let SolveOperation::Store { slot, source } = &issued.operation else {
            continue;
        };
        let output = slots
            .get(slot.index())
            .is_some_and(|declared| declared.storage() == SolveStorageClass::Output);
        if unaliased.contains(&slot.index())
            || !output
            || !last_read_at(last_reads, *source, index)
            || !same_type(*source, *slot)
        {
            continue;
        }
        let Some(definition) = definitions.get(source.index()).copied().flatten() else {
            continue;
        };
        if output_slot_is_observed(operations, *slot, definition, index) {
            continue;
        }
        if let Some(home) = homes.get_mut(source.index()) {
            *home = SolveRegisterHome::OutputSlot { slot: slot.index() };
        }
    }
}

/// The operation defining each register.
fn definitions(registers: usize, operations: &[SolveSpannedOperation]) -> Vec<Option<usize>> {
    let mut definitions = vec![None; registers];
    for (index, issued) in operations.iter().enumerate() {
        issued.operation.visit_output_registers(|register| {
            if let Some(definition) = definitions.get_mut(register.index()) {
                *definition = Some(index);
            }
        });
    }
    definitions
}

/// Whether `slot` is loaded or stored between `definition` and `store`.
fn output_slot_is_observed(
    operations: &[SolveSpannedOperation],
    slot: SolveSlotId,
    definition: usize,
    store: usize,
) -> bool {
    operations[definition..store].iter().any(|issued| {
        matches!(
            issued.operation,
            SolveOperation::Load { slot: candidate, .. }
                | SolveOperation::Store { slot: candidate, .. }
                if candidate == slot
        )
    })
}

fn alias_consumed_functional_updates(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    last_reads: &[Option<usize>],
    homes: &mut [SolveRegisterHome],
) {
    for (index, issued) in operations.iter().enumerate() {
        let (destination, aggregate) = match &issued.operation {
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                ..
            }
            | SolveOperation::UpdateSlice {
                destination,
                aggregate,
                ..
            }
            | SolveOperation::UpdateView {
                destination,
                aggregate,
                ..
            } => (*destination, *aggregate),
            _ => continue,
        };
        if last_read_at(last_reads, aggregate, index) {
            take_own_cells(register_types, homes, aggregate, destination, false);
        }
    }
}

/// A fold whose entry value of a carried target dies at the fold leaves its
/// result in that value's cells.
fn alias_consumed_fold_carries(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    last_reads: &[Option<usize>],
    homes: &mut [SolveRegisterHome],
) {
    for (index, issued) in operations.iter().enumerate() {
        let SolveOperation::Fold {
            initial,
            captures,
            destinations,
            ..
        } = &issued.operation
        else {
            continue;
        };
        for (entry, destination) in initial.iter().zip(destinations) {
            let reads = initial
                .iter()
                .chain(captures.iter())
                .filter(|register| *register == entry)
                .count();
            if reads == 1 && last_read_at(last_reads, *entry, index) {
                // A final output may also use a consumed private carry.
                // Its Store still publishes the result at the normal point.
                take_own_cells(register_types, homes, *entry, *destination, true);
            }
        }
    }
}

/// SOLVE-C149. A conditional result can live in the cells of a capture the
/// conditional consumes when an arm returns that capture unchanged as the
/// result and every other arm never loads it, and no guard rebinds it. The
/// returning arm then publishes the capture onto itself, and any other arm
/// writes the result without reading the capture; guards run before arms.
/// SOLVE-C78: the cells go to one result only. Two results returning the same
/// capture are two values afterwards; sharing cells, a later rule that takes
/// one of them in place (a fold carry) would rewrite the other.
fn alias_carried_conditional_captures(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
    last_reads: &[Option<usize>],
    homes: &mut [SolveRegisterHome],
) {
    for (index, issued) in operations.iter().enumerate() {
        let SolveOperation::Conditional {
            condition,
            captures,
            destinations,
            if_true,
            else_ifs,
            otherwise,
        } = &issued.operation
        else {
            continue;
        };
        let arms = std::iter::once(&**if_true)
            .chain(else_ifs.iter().map(|arm| &arm.body))
            .chain(std::iter::once(&**otherwise))
            .collect::<Vec<_>>();
        let mut lent = Vec::new();
        for (output, destination) in destinations.iter().enumerate() {
            // A guard that rebinds the position hands later arms another value.
            let Some(capture) = carried_input(&arms, captures.len(), output)
                .filter(|input| else_ifs.iter().all(|arm| !arm.rebinds().contains(input)))
                .and_then(|input| captures.get(input).copied())
                .filter(|capture| !lent.contains(capture))
            else {
                continue;
            };
            let reads = std::iter::once(condition)
                .chain(captures.iter())
                .filter(|&&register| register == capture)
                .count();
            if reads != 1 || !last_read_at(last_reads, capture, index) {
                continue;
            }
            let before = homes[destination.index()];
            take_own_cells(register_types, homes, capture, *destination, false);
            if homes[destination.index()] != before {
                lent.push(capture);
            }
        }
    }
}

/// The input that at least one arm returns unchanged as `output`, when every
/// arm either returns that same input or never loads it.
fn carried_input(arms: &[&SolveProgramRegion], inputs: usize, output: usize) -> Option<usize> {
    let returned = arms
        .iter()
        .map(|arm| returned_input(arm.body(), inputs, output))
        .collect::<Vec<_>>();
    let input = returned.iter().flatten().copied().next()?;
    arms.iter()
        .zip(&returned)
        .all(|(arm, &returned)| returned == Some(input) || !loads_slot(arm.body(), input))
        .then_some(input)
}

/// The read-only input slot whose loaded value is the one value `body`
/// stores into output `output`, the loaded register written nowhere else.
fn returned_input(body: &TypedProgram, inputs: usize, output: usize) -> Option<usize> {
    let slot = inputs.checked_add(output)?;
    let mut stores = body
        .operations()
        .iter()
        .filter_map(|issued| match issued.operation {
            SolveOperation::Store {
                slot: stored,
                source,
            } if stored.index() == slot => Some(source),
            _ => None,
        });
    let source = stores.next()?;
    if stores.next().is_some() {
        return None;
    }
    let mut writes = body.operations().iter().filter(|issued| {
        let mut writes = false;
        issued
            .operation
            .visit_output_registers(|register| writes |= register == source);
        writes
    });
    let SolveOperation::Load { slot: loaded, .. } = writes.next()?.operation else {
        return None;
    };
    let read_only = body.slots().get(loaded.index()).is_some_and(|declared| {
        declared.access() == SolveSlotAccess::ReadOnly
            && declared.storage() == SolveStorageClass::Input
    });
    (writes.next().is_none() && read_only && loaded.index() < inputs).then_some(loaded.index())
}

fn loads_slot(body: &TypedProgram, slot: usize) -> bool {
    body.operations().iter().any(|issued| {
        matches!(issued.operation, SolveOperation::Load { slot: loaded, .. } if loaded.index() == slot)
    })
}

/// `destination` takes `source`'s private cells when both have the same
/// type. A fold can retain those cells instead of its final output home.
fn take_own_cells(
    register_types: &[SolveValueType],
    homes: &mut [SolveRegisterHome],
    source: SolveRegisterId,
    destination: SolveRegisterId,
    fold_result: bool,
) {
    let Some(root) = own_root(homes, source) else {
        return;
    };
    if own_root(homes, destination).is_none()
        && !(fold_result
            && matches!(
                homes[destination.index()],
                SolveRegisterHome::OutputSlot { .. }
            ))
    {
        return;
    }
    let same_type = register_types.get(source.index()).is_some()
        && register_types.get(source.index()) == register_types.get(destination.index());
    if same_type && let Some(home) = homes.get_mut(destination.index()) {
        *home = SolveRegisterHome::Register { register: root };
    }
}

/// Checks an observation table against the ordinary one for the same body.
/// A register is freed when the ordinary table puts it in a predicate slot.
/// The only homes that may differ are those of freed registers: a freed
/// register's last read is its store, so no later rule consumes it, and
/// the cells it takes instead are the cascade. Returns the freed registers
/// that took another register's cells; any other difference, or any home
/// in a predicate slot, is refused.
#[cfg(test)]
pub(in crate::typed_program) fn observation_cascades(
    ordinary: &[SolveRegisterHome],
    observation: &[SolveRegisterHome],
    predicate_slots: &[usize],
) -> Result<Vec<usize>, String> {
    let in_predicate = |home: &SolveRegisterHome| matches!(home, SolveRegisterHome::OutputSlot { slot } if predicate_slots.contains(slot));
    if ordinary.len() != observation.len() {
        return Err("the tables cover different registers".into());
    }
    let mut cascades = Vec::new();
    for (register, (ordinary, observation)) in ordinary.iter().zip(observation).enumerate() {
        if in_predicate(observation) {
            return Err(format!("register {register} lives in a predicate slot"));
        }
        if ordinary == observation {
            continue;
        }
        if !in_predicate(ordinary) {
            return Err(format!(
                "register {register} changed from {ordinary:?} to {observation:?} without being freed"
            ));
        }
        if matches!(observation, SolveRegisterHome::Register { .. }) {
            cascades.push(register);
        }
    }
    Ok(cascades)
}

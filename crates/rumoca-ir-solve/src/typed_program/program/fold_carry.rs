//! A fold carry kept in its own storage, as Solve lowering issued it.
//!
//! Solve lowering (`rumoca-phase-solve`) finds, for a carried array output
//! of a fold, a chain of checked element updates of the carried input whose
//! links may all name the carry's own storage; it reads the transition's
//! [`SolvePrintFacts`](super::SolvePrintFacts) to decide. This module checks
//! the issued chain's shape against the just-built fold and keeps it on that
//! operation. The print plan keeps it only where it is also the Direct trace
//! of the output write to the carried input (the transition consumes the
//! carry's last read before it writes), and the print layout keeps it only
//! for a carry the layout writes in place.

use super::print_layout::{output_slot, single_store};
use super::{
    SolveOperation, SolveRegisterId, SolveSlotPlacement, TypedProgram, TypedProgramBuilder,
};

/// For one carried output of a fold: the load of the carried input that
/// roots the chain, and the chain's update results, first to last. Each
/// link updates one element of the previous one, and the output's one
/// store writes the last.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SolveFoldHome {
    root: SolveRegisterId,
    registers: Box<[SolveRegisterId]>,
}

impl SolveFoldHome {
    #[must_use]
    pub fn new(root: SolveRegisterId, registers: Vec<SolveRegisterId>) -> Self {
        Self {
            root,
            registers: registers.into_boxed_slice(),
        }
    }

    /// The load of the carried input that roots the chain.
    #[must_use]
    pub const fn root(&self) -> SolveRegisterId {
        self.root
    }

    /// The chain's update results, first to last.
    #[must_use]
    pub fn registers(&self) -> &[SolveRegisterId] {
        &self.registers
    }
}

impl TypedProgramBuilder<'_> {
    /// Keep, on the fold this builder issued last, the carry homes `plan`
    /// finds in its transition: one entry per carried output, `None` where
    /// the carry stays staged. A home whose shape does not check against
    /// the transition is dropped, which stages that carry as before.
    pub fn retain_fold_homes(
        &mut self,
        plan: impl FnOnce(&TypedProgram) -> Vec<Option<SolveFoldHome>>,
    ) {
        let Some(last) = self.operations.last_mut() else {
            return;
        };
        let SolveOperation::Fold { transition, .. } = &last.operation else {
            return;
        };
        let body = transition.body();
        let homes: Box<[_]> = plan(body)
            .into_iter()
            .enumerate()
            .map(|(output, home)| home.filter(|home| checked(body, output, home)))
            .collect();
        let kept = homes.len() == transition.outputs().len() && homes.iter().any(Option::is_some);
        last.fold_homes = kept.then_some(homes);
    }
}

/// Whether `home` is, in `transition`, a chain of element updates from a
/// load of carried input `output`, of the carry's type, to the one store of
/// that output.
fn checked(transition: &TypedProgram, output: usize, home: &SolveFoldHome) -> bool {
    let Some(slot) = output_slot(transition, output) else {
        return false;
    };
    let Some((_, stored)) = single_store(transition, slot.id().index()) else {
        return false;
    };
    let carried = slot.value_type();
    let typed = |register: SolveRegisterId| {
        transition.register_types().get(register.index()) == Some(carried)
    };
    let operations = transition.operations();
    let produced_by = |register: SolveRegisterId| {
        operations
            .iter()
            .map(super::SolveSpannedOperation::operation)
            .find(|operation| {
                let mut writes = false;
                operation.visit_output_registers(|output| writes |= output == register);
                writes
            })
    };
    let root_loads_carry = matches!(
        produced_by(home.root),
        Some(SolveOperation::Load { slot: read, destination })
            if *destination == home.root
                && transition.storage_plan().slots().get(read.index())
                    == Some(&SolveSlotPlacement::Argument { argument: output })
                && transition.slots().get(read.index()).is_some_and(|read| read.value_type() == carried)
    );
    let mut previous = home.root;
    let links_update = home.registers.iter().all(|&register| {
        let updates = matches!(
            produced_by(register),
            Some(SolveOperation::UpdateElement { destination, aggregate, .. })
                if *destination == register && *aggregate == previous
        );
        previous = register;
        updates && typed(register)
    });
    root_loads_carry && typed(home.root) && links_update && home.registers.last() == Some(&stored)
}

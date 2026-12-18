//! A fold carry kept in its own storage, as Solve lowering issued it.
//!
//! Solve lowering (`rumoca-phase-solve`) finds, for a carried array output
//! of a fold, a chain of checked element updates of the carried input whose
//! links may all name the carry's own storage; it reads the transition's
//! [`SolvePrintFacts`](super::SolvePrintFacts) to find it. This module checks
//! the issued chain against the just-built fold, from the same facts, and
//! keeps it on that operation only if it checks: its shape, and that every
//! read it would overwrite prints in time (rule: refuse at construction, not
//! print wrong C). The print plan keeps it only where it is also the Direct trace
//! of the output write to the carried input (the transition consumes the
//! carry's last read before it writes), and the print layout keeps it only
//! for a carry the layout writes in place.
//!
//! A link is a checked element update of the previous link, or an inner fold
//! seeded from it: that fold's carry `k` starts from the previous link and its
//! output `k` is the link. Kept in the carry's storage, the inner fold writes
//! the carry on every one of its passes, so it is kept only when the inner
//! fold itself keeps that carry in its own storage (its home was checked when
//! it was built, so no staging copy writes the outer storage), no capture or
//! other initial value of it is in the carry's storage (under any register),
//! and every other read of the chain prints strictly before it starts.

use super::print_layout::{output_slot, single_store};
use super::{
    SolveOperation, SolvePrintFacts, SolveRegisterId, SolveSlotId, SolveSlotPlacement,
    TypedProgram, TypedProgramBuilder,
};

/// For one carried output of a fold: the load of the carried input that
/// roots the chain, and the chain's update results, first to last. Each
/// link updates one element of the previous one, and the output's one
/// store writes the last.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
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
    /// the carry stays staged. A home that does not check against the
    /// transition (its shape, or a read it would overwrite printing late) is
    /// dropped, which stages that carry as before.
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
/// that output, whose reads all print in time.
fn checked(transition: &TypedProgram, output: usize, home: &SolveFoldHome) -> bool {
    let Some(slot) = output_slot(transition, output) else {
        return false;
    };
    let Some((store, stored)) = single_store(transition, slot.id().index()) else {
        return false;
    };
    let carried = slot.value_type();
    let typed = |register: SolveRegisterId| {
        transition.register_types().get(register.index()) == Some(carried)
    };
    let operations = transition.operations();
    let produced_by = |register: SolveRegisterId| {
        operations.iter().enumerate().find(|(_, issued)| {
            let mut writes = false;
            issued
                .operation()
                .visit_output_registers(|output| writes |= output == register);
            writes
        })
    };
    let root_loads_carry = matches!(
        produced_by(home.root).map(|(_, issued)| issued.operation()),
        Some(SolveOperation::Load { slot: read, destination })
            if *destination == home.root
                && transition.storage_plan().slots().get(read.index())
                    == Some(&SolveSlotPlacement::Argument { argument: output })
                && transition.slots().get(read.index()).is_some_and(|read| read.value_type() == carried)
    );
    let mut previous = home.root;
    let mut links = Vec::with_capacity(home.registers.len());
    let mut folds = Vec::new();
    for &register in &home.registers {
        match produced_by(register) {
            Some((update, issued))
                if typed(register)
                    && matches!(
                        issued.operation(),
                        SolveOperation::UpdateElement { destination, aggregate, .. }
                            if *destination == register && *aggregate == previous
                    ) =>
            {
                links.push((update, register));
            }
            Some((fold, issued)) if typed(register) => {
                let Some(carry) = seeded_carry(issued.operation(), register, previous) else {
                    return false;
                };
                links.push((fold, register));
                folds.push((fold, carry));
            }
            _ => return false,
        }
        previous = register;
    }
    if !(root_loads_carry && typed(home.root) && home.registers.last() == Some(&stored)) {
        return false;
    }
    transition.print_facts().is_some_and(|facts| {
        let order = ReadOrder {
            program: transition,
            facts: &facts,
            output,
            folds: &folds,
        };
        order.links_read_in_time(home.root, &links, store)
            && order.other_loads_read_in_time(home.root, &links)
            && order.folds_keep_their_carry(home.root, &links)
    })
}

/// For an inner fold link: the carry `k` whose output is `register` and
/// whose only initial value naming `previous` is its own seed.
fn seeded_carry(
    operation: &SolveOperation,
    register: SolveRegisterId,
    previous: SolveRegisterId,
) -> Option<usize> {
    let SolveOperation::Fold {
        destinations,
        initial,
        ..
    } = operation
    else {
        return None;
    };
    let carry = destinations.iter().position(|output| *output == register)?;
    let seeds = initial.iter().filter(|value| **value == previous).count();
    (initial.get(carry) == Some(&previous) && seeds == 1).then_some(carry)
}

/// Where the C prints the reads an issued chain would overwrite.
struct ReadOrder<'a> {
    program: &'a TypedProgram,
    facts: &'a SolvePrintFacts<'a>,
    output: usize,
    /// The inner fold links, as (operation, seeded carry).
    folds: &'a [(usize, usize)],
}

impl ReadOrder<'_> {
    /// Whether `read` is a slot holding the carried input.
    fn carries(&self, read: SolveSlotId) -> bool {
        self.program.storage_plan().slots().get(read.index())
            == Some(&SolveSlotPlacement::Argument {
                argument: self.output,
            })
    }

    /// A conditional may pass a captured register through under its name.
    fn conditional(&self, operation: usize) -> bool {
        matches!(
            self.program.operations()[operation].operation(),
            SolveOperation::Conditional { .. } | SolveOperation::AssignedConditional { .. }
        )
    }

    /// Every read of a chain register other than the next link's update
    /// prints no later than that update, and no conditional captures one.
    /// The last link is read last, by its output store.
    fn links_read_in_time(
        &self,
        root: SolveRegisterId,
        links: &[(usize, SolveRegisterId)],
        store: usize,
    ) -> bool {
        let facts = self.facts;
        let chain: Vec<SolveRegisterId> = std::iter::once(root)
            .chain(links.iter().map(|(_, register)| *register))
            .collect();
        chain.iter().enumerate().all(|(position, register)| {
            let overwrite = links.get(position).map(|(update, _)| *update);
            let is_last = position + 1 == chain.len();
            facts.printed_readers(*register).iter().all(|&reader| {
                Some(reader) == overwrite
                    || (reader == store && is_last)
                    || self.read_before(reader, overwrite)
            })
        })
    }

    /// Whether `operation` is an inner fold link, which overwrites the carry
    /// on every pass from where it starts.
    fn is_fold(&self, operation: usize) -> bool {
        self.folds.iter().any(|(fold, _)| *fold == operation)
    }

    /// Whether `reader`, not a conditional, prints no later than the update
    /// `overwrite` (if any) that overwrites what it reads: strictly before
    /// it when `overwrite` is an inner fold.
    fn read_before(&self, reader: usize, overwrite: Option<usize>) -> bool {
        !self.conditional(reader)
            && overwrite.is_none_or(|update| {
                let (read, write) = (self.facts.printed_at(reader), self.facts.printed_at(update));
                if self.is_fold(update) {
                    read < write
                } else {
                    read <= write
                }
            })
    }

    /// Every inner fold link keeps its seeded carry in its own storage, and
    /// none of its captures or other initial values is in the carry's
    /// storage: a chain register, a load of the carried input, or a register
    /// kept in either's storage.
    fn folds_keep_their_carry(
        &self,
        root: SolveRegisterId,
        links: &[(usize, SolveRegisterId)],
    ) -> bool {
        let mut carry: Vec<usize> = std::iter::once(root.index())
            .chain(links.iter().map(|(_, register)| register.index()))
            .collect();
        for issued in self.program.operations() {
            if let SolveOperation::Load {
                slot: read,
                destination,
            } = issued.operation()
                && self.carries(*read)
            {
                carry.push(destination.index());
            }
        }
        let in_carry = |register: &SolveRegisterId| {
            carry.contains(&register.index())
                || self
                    .facts
                    .same_as(*register)
                    .is_some_and(|shared| carry.contains(&shared))
        };
        self.folds.iter().all(|&(fold, seeded)| {
            let SolveOperation::Fold {
                initial, captures, ..
            } = self.program.operations()[fold].operation()
            else {
                return false;
            };
            self.facts.fold_keeps_home(fold, seeded)
                && !captures.iter().any(in_carry)
                && initial
                    .iter()
                    .enumerate()
                    .all(|(position, value)| position == seeded || !in_carry(value))
        })
    }

    /// Another load of the carried input reads the carry too: copied, at the
    /// load; named in place, at each of its printed reads. All of them must
    /// print by the first update, which now writes the carry.
    fn other_loads_read_in_time(
        &self,
        root: SolveRegisterId,
        links: &[(usize, SolveRegisterId)],
    ) -> bool {
        let facts = self.facts;
        let Some(&(first, _)) = links.first() else {
            return false;
        };
        let first_update = facts.printed_at(first);
        // An inner fold writes the carry from where it starts, so a read at
        // its own position is already late.
        let strict = self.is_fold(first);
        let late = |reader: usize| {
            let at = facts.printed_at(reader);
            (if strict {
                at >= first_update
            } else {
                at > first_update
            }) || self.conditional(reader)
        };
        self.program
            .operations()
            .iter()
            .enumerate()
            .all(|(index, issued)| match issued.operation() {
                SolveOperation::Load {
                    slot: read,
                    destination,
                } if *destination != root && self.carries(*read) => {
                    (if strict {
                        facts.printed_at(index) < first_update
                    } else {
                        facts.printed_at(index) <= first_update
                    }) && !(facts.named_in_place(*destination)
                        && facts.printed_readers(*destination).iter().any(|&r| late(r)))
                }
                _ => true,
            })
    }
}

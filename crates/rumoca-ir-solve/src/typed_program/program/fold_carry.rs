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
//!
//! A link may also be a two-way conditional whose destination `k` starts
//! from the previous link, captured by the conditional. Each arm then keeps
//! its output `k` in the storage of that capture: it stores the capture
//! unchanged, or its own chain starts from a load of the capture and ends at
//! its store of output `k` ([`SolveArmHome`]), checked the same way inside
//! the arm. The conditional overwrites the carry from where it starts, so
//! every other read of the previous link prints strictly before it, and no
//! other capture or condition of it is in the carry's storage.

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
    /// The arms of each conditional link.
    #[serde(skip_serializing_if = "<[_]>::is_empty")]
    arms: Box<[SolveArmHomes]>,
}

/// The arms of one conditional link of a chain: how each keeps the link's
/// destination in the storage of the capture it starts from.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
pub struct SolveArmHomes {
    link: SolveRegisterId,
    yes: SolveArmHome,
    no: SolveArmHome,
}

/// How one arm of a conditional link keeps the link's destination in the
/// storage of the capture the link starts from.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SolveArmHome {
    /// The arm stores the capture unchanged.
    Unchanged,
    /// The arm's own chain, from a load of the capture to its store of the
    /// destination.
    Chain(Box<SolveFoldHome>),
}

impl SolveArmHomes {
    #[must_use]
    pub const fn new(link: SolveRegisterId, yes: SolveArmHome, no: SolveArmHome) -> Self {
        Self { link, yes, no }
    }

    /// The conditional link's destination register.
    #[must_use]
    pub const fn link(&self) -> SolveRegisterId {
        self.link
    }

    /// The true arm's home, then the `otherwise` arm's.
    #[must_use]
    pub const fn arms(&self) -> [&SolveArmHome; 2] {
        [&self.yes, &self.no]
    }
}

impl SolveFoldHome {
    #[must_use]
    pub fn new(root: SolveRegisterId, registers: Vec<SolveRegisterId>) -> Self {
        Self::with_arms(root, registers, Vec::new())
    }

    /// A chain with conditional links, given each one's arms.
    #[must_use]
    pub fn with_arms(
        root: SolveRegisterId,
        registers: Vec<SolveRegisterId>,
        arms: Vec<SolveArmHomes>,
    ) -> Self {
        Self {
            root,
            registers: registers.into_boxed_slice(),
            arms: arms.into_boxed_slice(),
        }
    }

    /// The arms of each conditional link.
    #[must_use]
    pub fn arms(&self) -> &[SolveArmHomes] {
        &self.arms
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

/// The carry a chain keeps: an output of a region, and the region inputs
/// that hold the carry's storage on entry (a fold transition's carried
/// input; an arm's captures of the previous link).
#[derive(Clone, Copy)]
struct Carry<'a> {
    output: usize,
    arguments: &'a [usize],
}

/// Whether `home` is, in `transition`, a chain of element updates from a
/// load of carried input `output`, of the carry's type, to the one store of
/// that output, whose reads all print in time.
fn checked(transition: &TypedProgram, output: usize, home: &SolveFoldHome) -> bool {
    checked_in(
        transition,
        Carry {
            output,
            arguments: &[output],
        },
        home,
    )
}

/// Whether `home` is, in `program`, a chain from a load of one of `carry`'s
/// inputs, of the carry's type, to the one store of its output, whose reads
/// all print in time.
fn checked_in(program: &TypedProgram, carry: Carry<'_>, home: &SolveFoldHome) -> bool {
    let Some(slot) = output_slot(program, carry.output) else {
        return false;
    };
    let Some((store, stored)) = single_store(program, slot.id().index()) else {
        return false;
    };
    let carried = slot.value_type();
    let typed =
        |register: SolveRegisterId| program.register_types().get(register.index()) == Some(carried);
    let operations = program.operations();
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
            if *destination == home.root && loads(program, *read, carry, carried)
    );
    let mut previous = home.root;
    let mut links = Vec::with_capacity(home.registers.len());
    let mut overwrites = Vec::new();
    for &register in &home.registers {
        let Some((index, issued)) = produced_by(register).filter(|_| typed(register)) else {
            return false;
        };
        match issued.operation() {
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                ..
            } if *destination == register && *aggregate == previous => {}
            SolveOperation::Fold { .. } => {
                let Some(seeded) = seeded_carry(issued.operation(), register, previous) else {
                    return false;
                };
                overwrites.push(Overwrite::Fold {
                    operation: index,
                    seeded,
                });
            }
            SolveOperation::Conditional { .. } => {
                let Some(captures) = conditional_link(issued.operation(), register, previous, home)
                else {
                    return false;
                };
                overwrites.push(Overwrite::Conditional {
                    operation: index,
                    captures,
                });
            }
            _ => return false,
        }
        links.push((index, register));
        previous = register;
    }
    if !(root_loads_carry && typed(home.root) && home.registers.last() == Some(&stored)) {
        return false;
    }
    program.print_facts().is_some_and(|facts| {
        let order = ReadOrder {
            program,
            facts: &facts,
            carry,
            overwrites: &overwrites,
        };
        order.links_read_in_time(home.root, &links, store)
            && order.other_loads_read_in_time(home.root, &links)
            && order.overwrites_keep_their_carry(home.root, &links)
    })
}

/// Whether `read` is a slot holding one of `carry`'s inputs, of type
/// `carried`.
fn loads(
    program: &TypedProgram,
    read: SolveSlotId,
    carry: Carry<'_>,
    carried: &super::SolveValueType,
) -> bool {
    matches!(
        program.storage_plan().slots().get(read.index()),
        Some(SolveSlotPlacement::Argument { argument }) if carry.arguments.contains(argument)
    ) && program
        .slots()
        .get(read.index())
        .is_some_and(|read| read.value_type() == carried)
}

/// For a conditional link: the captures holding `previous`, when the
/// conditional is two-way, `register` is its destination `k`, and each arm
/// keeps its output `k` in those captures' storage as `home` issues it.
fn conditional_link(
    operation: &SolveOperation,
    register: SolveRegisterId,
    previous: SolveRegisterId,
    home: &SolveFoldHome,
) -> Option<Vec<usize>> {
    let SolveOperation::Conditional {
        destinations,
        captures,
        if_true,
        else_ifs,
        otherwise,
        ..
    } = operation
    else {
        return None;
    };
    if !else_ifs.is_empty() {
        return None;
    }
    let output = destinations.iter().position(|value| *value == register)?;
    let arms = home.arms.iter().find(|arms| arms.link == register)?;
    let held: Vec<usize> = captures
        .iter()
        .enumerate()
        .filter_map(|(position, capture)| (*capture == previous).then_some(position))
        .collect();
    let carry = Carry {
        output,
        arguments: &held,
    };
    let kept = [if_true.body(), otherwise.body()]
        .into_iter()
        .zip(arms.arms())
        .all(|(arm, home)| arm_keeps(arm, carry, home));
    (!held.is_empty() && kept).then_some(held)
}

/// Whether `arm` keeps `carry`'s output in its inputs' storage as `home`
/// says: storing a load of one of them unchanged, or along its own chain.
fn arm_keeps(arm: &TypedProgram, carry: Carry<'_>, home: &SolveArmHome) -> bool {
    match home {
        SolveArmHome::Chain(home) => checked_in(arm, carry, home),
        SolveArmHome::Unchanged => {
            let Some(slot) = output_slot(arm, carry.output) else {
                return false;
            };
            let Some((_, stored)) = single_store(arm, slot.id().index()) else {
                return false;
            };
            arm.operations().iter().any(|issued| {
                matches!(
                    issued.operation(),
                    SolveOperation::Load { slot: read, destination }
                        if *destination == stored
                            && loads(arm, *read, carry, slot.value_type())
                )
            })
        }
    }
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

/// A link that overwrites the carry from where it starts, not at one
/// element: an inner fold seeded from the previous link, or a conditional
/// capturing it.
enum Overwrite {
    Fold {
        operation: usize,
        seeded: usize,
    },
    Conditional {
        operation: usize,
        captures: Vec<usize>,
    },
}

impl Overwrite {
    const fn operation(&self) -> usize {
        match self {
            Self::Fold { operation, .. } | Self::Conditional { operation, .. } => *operation,
        }
    }
}

/// Where the C prints the reads an issued chain would overwrite.
struct ReadOrder<'a> {
    program: &'a TypedProgram,
    facts: &'a SolvePrintFacts<'a>,
    carry: Carry<'a>,
    /// The links that overwrite the carry from where they start.
    overwrites: &'a [Overwrite],
}

impl ReadOrder<'_> {
    /// Whether `read` is a slot holding one of the carry's inputs.
    fn carries(&self, read: SolveSlotId) -> bool {
        matches!(
            self.program.storage_plan().slots().get(read.index()),
            Some(SolveSlotPlacement::Argument { argument })
                if self.carry.arguments.contains(argument)
        )
    }

    /// A conditional may pass a captured register through under its name.
    fn conditional(&self, operation: usize) -> bool {
        matches!(
            self.program.operations()[operation].operation(),
            SolveOperation::Conditional { .. } | SolveOperation::AssignedConditional { .. }
        )
    }

    /// Every read of a chain register other than the next link's update
    /// prints no later than that update, and no conditional captures one
    /// other than a conditional link, which overwrites it. The last link is
    /// read last, by its output store.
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

    /// Whether `operation` is a link that overwrites the carry on every
    /// pass, or in every arm, from where it starts.
    fn overwrites_whole(&self, operation: usize) -> bool {
        self.overwrites
            .iter()
            .any(|overwrite| overwrite.operation() == operation)
    }

    /// Whether `reader`, not a conditional, prints no later than the update
    /// `overwrite` (if any) that overwrites what it reads: strictly before
    /// it when `overwrite` overwrites the carry from where it starts.
    fn read_before(&self, reader: usize, overwrite: Option<usize>) -> bool {
        !self.conditional(reader)
            && overwrite.is_none_or(|update| {
                let (read, write) = (self.facts.printed_at(reader), self.facts.printed_at(update));
                if self.overwrites_whole(update) {
                    read < write
                } else {
                    read <= write
                }
            })
    }

    /// Every inner fold link keeps its seeded carry in its own storage, and
    /// none of its captures or other initial values is in the carry's
    /// storage; no condition, and no capture of a conditional link other
    /// than those holding the previous link, is in the carry's storage
    /// either. The carry's storage is a chain register, a load of a carried
    /// input, or a register kept in either's storage.
    fn overwrites_keep_their_carry(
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
        self.overwrites.iter().all(|overwrite| {
            let operation = self.program.operations()[overwrite.operation()].operation();
            match (overwrite, operation) {
                (
                    Overwrite::Fold { operation, seeded },
                    SolveOperation::Fold {
                        initial, captures, ..
                    },
                ) => {
                    self.facts.fold_keeps_home(*operation, *seeded)
                        && !captures.iter().any(in_carry)
                        && initial
                            .iter()
                            .enumerate()
                            .all(|(position, value)| position == *seeded || !in_carry(value))
                }
                (
                    Overwrite::Conditional { captures: held, .. },
                    SolveOperation::Conditional {
                        condition,
                        captures,
                        ..
                    },
                ) => {
                    !in_carry(condition)
                        && captures
                            .iter()
                            .enumerate()
                            .all(|(position, value)| held.contains(&position) || !in_carry(value))
                }
                _ => false,
            }
        })
    }

    /// Another load of a carried input reads the carry too: copied, at the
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
        // A link that overwrites the carry from where it starts makes a read
        // at its own position already late.
        let strict = self.overwrites_whole(first);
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

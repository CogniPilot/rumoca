//! Where an array carry written in place keeps its updates.
//!
//! A fold carry written in place (see [`super::fold_in_place`]) has no staged
//! copy: its transition reads the carried value from the carry and writes its
//! result to the carry. Inside the transition the C would still compute each
//! element update into a fresh array, copying the whole aggregate first, and
//! then store that array back over the carry. When Solve lowering issued the
//! transition's result as a chain of checked element updates of the carried
//! load ([`SolveFoldHome`]), every link of the chain names the carry's own
//! storage instead. The C then writes each element straight into the carry,
//! after its bounds check, and the output store only writes the carry back to
//! itself, so it is not printed.
//!
//! Lowering admits a chain only when every other read of a link prints no
//! later than the update that overwrites it and every other load of the
//! carried input prints by the first update; the fold checked the chain's
//! shape when it kept it. An element update checks its coordinates before it
//! writes, so a fault leaves the earlier cells of the carry as they were; the
//! carry is private to the fold (it is neither a slot nor shared with an
//! initial value or capture), so no fault or publication observes the partly
//! written carry.
//!
//! A link may be an inner fold seeded from the previous link (checked with the
//! chain): its carry then is the outer carry's storage, so its seed copy would
//! copy the carry onto itself and is not printed ([`FoldHome::seeded`]).
//!
//! A link may be a two-way conditional capturing the previous link (checked
//! with the chain): its destination is the carry's storage, so each arm
//! writes the capture's storage, which is the carry's. An arm that stores
//! the capture unchanged only writes the carry back to itself, so that
//! store is not printed; an arm with its own chain keeps each link in the
//! capture's storage the same way ([`ArmHome`]).

use serde::Serialize;

use super::super::super::{SolveArmHome, SolveFoldHome, SolveOperation, TypedProgram};
use super::fold_scalar::{output_slot, single_store};

/// For one carried output written in place: the transition registers that
/// name the carry's storage, and the output store that becomes redundant.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(in crate::typed_program::program) struct FoldHome {
    /// The aliased load of the carried input that roots the chain.
    root: usize,
    /// The chain's update results, first to last: each names `root`.
    registers: Box<[usize]>,
    /// The output store of the last link, which writes the carry back to
    /// itself.
    store: usize,
    /// The inner fold links, as (operation, carry): each fold's seed of that
    /// carry is the carry itself.
    seeded: Box<[(usize, usize)]>,
    /// The conditional links, as (operation, the true arm's home, the
    /// `otherwise` arm's home).
    arms: Box<[(usize, [ArmHome; 2])]>,
}

/// How one arm of a conditional link keeps the carry in the capture's
/// storage.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(in crate::typed_program::program) enum ArmHome {
    /// The arm stores the capture unchanged with `store`, which only writes
    /// the carry back to itself.
    Unchanged { store: usize },
    /// The arm's own chain in the capture's storage.
    Chain(Box<FoldHome>),
}

impl FoldHome {
    /// The aliased load of the carried input that roots the chain.
    pub(super) fn root(&self) -> usize {
        self.root
    }

    /// The chain's update results, each in the carry's own storage.
    pub(in crate::typed_program::program) fn registers(&self) -> &[usize] {
        &self.registers
    }

    /// The chain's output store, which writes the carry back to itself.
    pub(super) fn store(&self) -> usize {
        self.store
    }

    /// The inner fold links whose seed copy is the carry onto itself, as
    /// (transition operation, carry).
    pub(super) fn seeded(&self) -> &[(usize, usize)] {
        &self.seeded
    }

    /// The conditional links, as (operation, [true arm, `otherwise` arm]).
    pub(super) fn arms(&self) -> &[(usize, [ArmHome; 2])] {
        &self.arms
    }
}

/// The home of carried output `output` of `transition` (or of an arm) that
/// lowering issued as `issued`.
pub(super) fn of(
    transition: &TypedProgram,
    output: usize,
    issued: &SolveFoldHome,
) -> Option<FoldHome> {
    let slot = output_slot(transition, output)?;
    let (store, _) = single_store(transition, slot.id().index())?;
    let producer = |register: super::super::super::SolveRegisterId| {
        transition
            .operations()
            .iter()
            .enumerate()
            .find_map(|(index, spanned)| {
                let mut writes = false;
                spanned
                    .operation()
                    .visit_output_registers(|output| writes |= output == register);
                writes.then_some((index, spanned.operation()))
            })
    };
    let seeded = issued
        .registers()
        .iter()
        .filter_map(|register| match producer(*register)? {
            (index, SolveOperation::Fold { destinations, .. }) => destinations
                .iter()
                .position(|destination| destination == register)
                .map(|carry| (index, carry)),
            _ => None,
        })
        .collect();
    let arms = issued
        .arms()
        .iter()
        .map(|arms| {
            let (
                index,
                SolveOperation::Conditional {
                    destinations,
                    if_true,
                    otherwise,
                    ..
                },
            ) = producer(arms.link())?
            else {
                return None;
            };
            let carry = destinations
                .iter()
                .position(|destination| *destination == arms.link())?;
            let [yes, no] = arms.arms();
            Some((
                index,
                [
                    arm_home(if_true.body(), carry, yes)?,
                    arm_home(otherwise.body(), carry, no)?,
                ],
            ))
        })
        .collect::<Option<_>>()?;
    Some(FoldHome {
        seeded,
        arms,
        root: issued.root().index(),
        registers: issued
            .registers()
            .iter()
            .map(|register| register.index())
            .collect(),
        store,
    })
}

/// The home of output `output` of conditional arm `arm`, as lowering issued
/// it.
fn arm_home(arm: &TypedProgram, output: usize, issued: &SolveArmHome) -> Option<ArmHome> {
    Some(match issued {
        SolveArmHome::Unchanged => {
            let slot = output_slot(arm, output)?;
            let (store, _) = single_store(arm, slot.id().index())?;
            ArmHome::Unchanged { store }
        }
        SolveArmHome::Chain(home) => ArmHome::Chain(Box::new(of(arm, output, home)?)),
    })
}

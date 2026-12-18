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

use serde::Serialize;

use super::super::super::{SolveFoldHome, SolveOperation, TypedProgram};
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
}

/// The home of carried output `output` of `transition` that lowering issued
/// as `issued`.
pub(super) fn of(
    transition: &TypedProgram,
    output: usize,
    issued: &SolveFoldHome,
) -> Option<FoldHome> {
    let slot = output_slot(transition, output)?;
    let (store, _) = single_store(transition, slot.id().index())?;
    let seeded =
        issued
            .registers()
            .iter()
            .filter_map(|register| {
                transition.operations().iter().enumerate().find_map(
                    |(index, spanned)| match spanned.operation() {
                        SolveOperation::Fold { destinations, .. } => destinations
                            .iter()
                            .position(|destination| destination == register)
                            .map(|carry| (index, carry)),
                        _ => None,
                    },
                )
            })
            .collect();
    Some(FoldHome {
        seeded,
        root: issued.root().index(),
        registers: issued
            .registers()
            .iter()
            .map(|register| register.index())
            .collect(),
        store,
    })
}

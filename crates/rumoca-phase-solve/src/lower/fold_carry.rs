//! Which fold carries keep their element updates in their own storage.
//!
//! A fold carry the print layout writes in place has no staged copy, but its
//! transition would still compute each element update into a fresh array,
//! copying the whole aggregate first, and then store that array back over
//! the carry. When the transition's result is a chain of checked element
//! updates of the carried value, every link can name the carry's own storage
//! instead, so the C writes each element straight into the carry after its
//! bounds check. This pass finds those chains in a just-built transition,
//! from the storage decisions of its own print layout
//! ([`solve::SolvePrintFacts`]), and issues them to the fold
//! ([`solve::TypedProgramBuilder::retain_fold_homes`]), which checks their
//! shape and keeps them.
//!
//! This pass proposes a chain when, in the transition's own layout:
//!
//! - its root is a load of the carried input that the C serves by naming the
//!   carry, of the carry's exact type;
//! - each link is an `update_element` of the previous one, or an inner fold
//!   seeded from the previous one (its carry `k` starts from it and its
//!   output `k` is the link), of the same type, whose result is ordinary
//!   storage of its own (not named in place, forwarded, printed at its use,
//!   or already in another register's storage other than the first link's),
//!   and the last link is the output's one store.
//!
//! The fold then keeps the chain only if its reads print in time (see
//! [`solve::TypedProgramBuilder::retain_fold_homes`]): no read of a link
//! after the update that overwrites it, and no other read of the carried
//! input after the first update.
//!
//! An element update checks its coordinates before it writes, so a fault
//! leaves the earlier cells of the carry as they were; an inner fold kept in
//! the carry writes it pass by pass the same way. The carry is private to the
//! fold, so no fault or publication observes the partly written carry.

use rumoca_ir_solve as solve;
use solve::{
    SolveFoldHome, SolveOperation, SolvePrintFacts, SolveRegisterId, SolveSlotId,
    SolveSlotPlacement, SolveStorageClass, SolveValueType, TypedProgram, TypedProgramBuilder,
};

/// Issue the carry homes of the fold `builder` issued last.
pub(crate) fn retain(builder: &mut TypedProgramBuilder<'_>) {
    builder.retain_fold_homes(homes);
}

/// Per carried output of `transition`: the update chain that may keep that
/// carry in its own storage.
fn homes(transition: &TypedProgram) -> Vec<Option<SolveFoldHome>> {
    let outputs: Vec<&SolveValueType> = transition
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .map(solve::SolveSlot::value_type)
        .collect();
    let updates = transition.operations().iter().any(|issued| {
        matches!(
            issued.operation(),
            SolveOperation::UpdateElement { .. } | SolveOperation::Fold { .. }
        )
    });
    let facts = updates.then(|| transition.print_facts()).flatten();
    outputs
        .iter()
        .enumerate()
        .map(|(output, carried)| {
            let facts = facts.as_ref()?;
            let view = Transition {
                program: transition,
                facts,
                output,
            };
            view.home(carried)
        })
        .collect()
}

/// What the chain search reads about one carried output of a transition.
struct Transition<'a> {
    program: &'a TypedProgram,
    facts: &'a SolvePrintFacts<'a>,
    output: usize,
}

impl Transition<'_> {
    fn home(&self, carried: &SolveValueType) -> Option<SolveFoldHome> {
        if carried.dimensions().is_empty() {
            return None;
        }
        let (store, last) = self.facts.output_store(self.output)?;
        let (root, links) = self.chain(carried, store, last)?;
        Some(SolveFoldHome::new(
            root,
            links.iter().map(|(_, register)| *register).collect(),
        ))
    }

    /// Whether `read` is a slot holding the carried input.
    fn carries(&self, read: SolveSlotId) -> bool {
        self.program.storage_plan().slots().get(read.index())
            == Some(&SolveSlotPlacement::Argument {
                argument: self.output,
            })
    }

    /// The chain from the carried load to the stored result `last`: the root
    /// load's register and each link as (update, result), first to last.
    fn chain(
        &self,
        carried: &SolveValueType,
        store: usize,
        last: SolveRegisterId,
    ) -> Option<(SolveRegisterId, Vec<(usize, SolveRegisterId)>)> {
        let facts = self.facts;
        let operations = self.program.operations();
        let types = self.program.register_types();
        // A later link may already be updated in an earlier link's storage
        // (`same_as` names the first link, the root of such a chain); checked
        // below once the first link is known.
        let ordinary = |register: SolveRegisterId| {
            !facts.named_in_place(register)
                && !facts.forwarded(register)
                && !facts.inlined(register)
        };
        let mut links = Vec::new();
        let (mut result, mut consumer) = (last, store);
        let root = loop {
            if types.get(result.index()) != Some(carried) {
                return None;
            }
            let producer = facts.producer(result, consumer)?;
            match operations[producer].operation() {
                SolveOperation::UpdateElement {
                    destination,
                    aggregate,
                    ..
                } if *destination == result && ordinary(result) => {
                    links.push((producer, result));
                    result = *aggregate;
                    consumer = producer;
                }
                SolveOperation::Fold {
                    destinations,
                    initial,
                    ..
                } if ordinary(result) => {
                    let carry = destinations.iter().position(|output| *output == result)?;
                    links.push((producer, result));
                    result = *initial.get(carry)?;
                    consumer = producer;
                }
                SolveOperation::Load {
                    slot: read,
                    destination,
                } if *destination == result
                    && !links.is_empty()
                    && self.carries(*read)
                    && self
                        .program
                        .slots()
                        .get(read.index())
                        .is_some_and(|read| read.value_type() == carried)
                    && facts.named_in_place(result) =>
                {
                    break result;
                }
                _ => return None,
            }
        };
        links.reverse();
        let first = links.first()?.1;
        let shared_elsewhere = facts.same_as(first).is_some()
            || links.iter().any(|(_, register)| {
                facts
                    .same_as(*register)
                    .is_some_and(|shared| shared != first.index())
            });
        (!shared_elsewhere).then_some((root, links))
    }
}

#[cfg(test)]
mod nested_tests;
#[cfg(test)]
mod tests;

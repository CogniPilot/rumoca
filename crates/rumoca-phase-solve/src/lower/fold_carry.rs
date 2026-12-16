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
//! A chain qualifies when, in the transition's own layout:
//!
//! - its root is a load of the carried input that the C serves by naming the
//!   carry, of the carry's exact type;
//! - each link is an `update_element` of the previous one, of the same type,
//!   whose result is ordinary storage of its own (not named in place,
//!   forwarded, printed at its use, or already in another register's storage
//!   other than the first link's), and the last link is the output's one
//!   store;
//! - every other read of a link, wherever the C prints it, comes no later
//!   than the update that overwrites that link's storage; a conditional that
//!   captures a link may pass it through under the carry's name, so it is not
//!   admitted;
//! - every other load of the carried input prints by the first update, and so
//!   does every read of such a load the C serves by naming the carry: the
//!   first update now writes the carry those reads would see.
//!
//! An element update checks its coordinates before it writes, so a fault
//! leaves the earlier cells of the carry as they were; the carry is private
//! to the fold, so no fault or publication observes the partly written carry.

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
    let updates = transition
        .operations()
        .iter()
        .any(|issued| matches!(issued.operation(), SolveOperation::UpdateElement { .. }));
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

/// What the admission checks read about one carried output of a transition.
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
        (self.links_read_in_time(root, &links, store)
            && self.other_loads_read_in_time(root, &links))
        .then(|| SolveFoldHome::new(root, links.iter().map(|(_, register)| *register).collect()))
    }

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

    /// Whether `reader`, not a conditional, prints no later than the update
    /// `overwrite` (if any) that overwrites what it reads.
    fn read_before(&self, reader: usize, overwrite: Option<usize>) -> bool {
        !self.conditional(reader)
            && overwrite
                .is_none_or(|update| self.facts.printed_at(reader) <= self.facts.printed_at(update))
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
        let late =
            |reader: usize| facts.printed_at(reader) > first_update || self.conditional(reader);
        self.program
            .operations()
            .iter()
            .enumerate()
            .all(|(index, issued)| match issued.operation() {
                SolveOperation::Load {
                    slot: read,
                    destination,
                } if *destination != root && self.carries(*read) => {
                    facts.printed_at(index) <= first_update
                        && !(facts.named_in_place(*destination)
                            && facts.printed_readers(*destination).iter().any(|&r| late(r)))
                }
                _ => true,
            })
    }
}

#[cfg(test)]
mod tests;

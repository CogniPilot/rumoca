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
//! - a link may also be a two-way conditional whose destination is the
//!   link: each arm then stores the capture of the previous link unchanged,
//!   or keeps its own chain from a load of that capture to its store of the
//!   link ([`solve::SolveArmHome`]), found the same way in the arm's own
//!   layout.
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
    SolveArmHome, SolveArmHomes, SolveFoldHome, SolveOperation, SolvePrintFacts, SolveRegisterId,
    SolveSlotId, SolveSlotPlacement, SolveStorageClass, SolveValueType, TypedProgram,
    TypedProgramBuilder,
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
    let facts = updates(transition)
        .then(|| transition.print_facts())
        .flatten();
    outputs
        .iter()
        .enumerate()
        .map(|(output, carried)| {
            let facts = facts.as_ref()?;
            let view = Transition {
                program: transition,
                facts,
                output,
                argument: Some(output),
            };
            view.home(carried).map(|(_, home)| home)
        })
        .collect()
}

/// Whether `program` has an operation a chain link can be.
fn updates(program: &TypedProgram) -> bool {
    program.operations().iter().any(|issued| {
        matches!(
            issued.operation(),
            SolveOperation::UpdateElement { .. }
                | SolveOperation::Fold { .. }
                | SolveOperation::Conditional { .. }
        )
    })
}

/// How arm `arm` keeps its output `output` in the storage of one of its
/// inputs: that input's position, and the arm's home of the output.
fn arm_home(arm: &TypedProgram, output: usize) -> Option<(usize, SolveArmHome)> {
    let carried = arm
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .nth(output)?
        .value_type();
    let (store, stored) = output_store(arm, output)?;
    if let Some(argument) =
        arm.operations()[..store]
            .iter()
            .find_map(|issued| match issued.operation() {
                SolveOperation::Load { slot, destination } if *destination == stored => {
                    argument_of(arm, *slot, carried)
                }
                _ => None,
            })
    {
        return Some((argument, SolveArmHome::Unchanged));
    }
    if !updates(arm) {
        return None;
    }
    let facts = arm.print_facts()?;
    let view = Transition {
        program: arm,
        facts: &facts,
        output,
        argument: None,
    };
    let (argument, home) = view.home(carried)?;
    Some((argument, SolveArmHome::Chain(Box::new(home))))
}

/// The one store of output `output` of `program`, as (operation, source).
fn output_store(program: &TypedProgram, output: usize) -> Option<(usize, SolveRegisterId)> {
    let slot = program
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .nth(output)?
        .id();
    let mut stores = program
        .operations()
        .iter()
        .enumerate()
        .filter_map(|(index, issued)| match issued.operation() {
            SolveOperation::Store {
                slot: target,
                source,
            } if *target == slot => Some((index, *source)),
            _ => None,
        });
    let first = stores.next()?;
    stores.next().is_none().then_some(first)
}

/// The input position of `read` when it holds an input of type `carried`.
fn argument_of(
    program: &TypedProgram,
    read: SolveSlotId,
    carried: &SolveValueType,
) -> Option<usize> {
    let SolveSlotPlacement::Argument { argument } =
        *program.storage_plan().slots().get(read.index())?
    else {
        return None;
    };
    program
        .slots()
        .get(read.index())
        .is_some_and(|slot| slot.value_type() == carried)
        .then_some(argument)
}

/// A chain from a load of the carry to the store of its output.
struct CarryChain {
    /// The input position the root loads.
    argument: usize,
    /// The root load's register.
    root: SolveRegisterId,
    /// Each link as (operation, result), first to last.
    links: Vec<(usize, SolveRegisterId)>,
    /// The arms of each conditional link.
    arms: Vec<SolveArmHomes>,
}

/// What the chain search reads about one carried output of a transition or
/// an arm.
struct Transition<'a> {
    program: &'a TypedProgram,
    facts: &'a SolvePrintFacts<'a>,
    output: usize,
    /// The input holding the carry: a transition's carried input; `None`
    /// for an arm, whose chain may start from any input.
    argument: Option<usize>,
}

impl Transition<'_> {
    /// The input the chain starts from, and the chain.
    fn home(&self, carried: &SolveValueType) -> Option<(usize, SolveFoldHome)> {
        if carried.dimensions().is_empty() {
            return None;
        }
        let (store, last) = self.facts.output_store(self.output)?;
        let CarryChain {
            argument,
            root,
            links,
            arms,
        } = self.chain(carried, store, last)?;
        Some((
            argument,
            SolveFoldHome::with_arms(
                root,
                links.iter().map(|(_, register)| *register).collect(),
                arms,
            ),
        ))
    }

    /// The input position `read` holds, when it may start the chain.
    fn carries(&self, read: SolveSlotId) -> Option<usize> {
        match self.program.storage_plan().slots().get(read.index()) {
            Some(SolveSlotPlacement::Argument { argument })
                if self.argument.is_none_or(|carried| carried == *argument) =>
            {
                Some(*argument)
            }
            _ => None,
        }
    }

    /// The chain from the carried load to the stored result `last`.
    fn chain(
        &self,
        carried: &SolveValueType,
        store: usize,
        last: SolveRegisterId,
    ) -> Option<CarryChain> {
        let facts = self.facts;
        let operations = self.program.operations();
        let types = self.program.register_types();
        // A later link may already be updated in an earlier link's storage
        // (`same_as` names that link); checked below once every link is known.
        let ordinary = |register: SolveRegisterId| {
            !facts.named_in_place(register)
                && !facts.forwarded(register)
                && !facts.inlined(register)
        };
        let mut links = Vec::new();
        let mut arms = Vec::new();
        let (mut result, mut consumer) = (last, store);
        let (argument, root) = loop {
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
                SolveOperation::Conditional {
                    destinations,
                    captures,
                    if_true,
                    else_ifs,
                    otherwise,
                    ..
                } if else_ifs.is_empty() && ordinary(result) => {
                    let output = destinations.iter().position(|value| *value == result)?;
                    let (yes_input, yes) = arm_home(if_true.body(), output)?;
                    let (no_input, no) = arm_home(otherwise.body(), output)?;
                    let source = *captures.get(yes_input)?;
                    captures.get(no_input).filter(|no| **no == source)?;
                    arms.push(SolveArmHomes::new(result, yes, no));
                    links.push((producer, result));
                    result = source;
                    consumer = producer;
                }
                SolveOperation::Load {
                    slot: read,
                    destination,
                } if *destination == result
                    && !links.is_empty()
                    && self
                        .program
                        .slots()
                        .get(read.index())
                        .is_some_and(|read| read.value_type() == carried)
                    && facts.named_in_place(result) =>
                {
                    break (self.carries(*read)?, result);
                }
                _ => return None,
            }
        };
        links.reverse();
        let first = links.first()?.1;
        // A link updated in another register's storage must be updated in
        // another link's: the chain is then one storage, the carry's.
        let shared_elsewhere = facts.same_as(first).is_some()
            || links.iter().any(|(_, register)| {
                facts.same_as(*register).is_some_and(|shared| {
                    !links
                        .iter()
                        .any(|(_, link)| link.index() == shared && link != register)
                })
            });
        (!shared_elsewhere).then_some(CarryChain {
            argument,
            root,
            links,
            arms,
        })
    }
}

#[cfg(test)]
mod nested_tests;
#[cfg(test)]
mod tests;

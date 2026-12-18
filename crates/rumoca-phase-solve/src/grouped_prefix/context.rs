//! Carry checked call-site Integer bounds into one callee's prefix uses.

use super::*;
use rumoca_ir_solve::{SolveIntegerInterval, SolvePureCallOwnerId};
use std::collections::{HashMap, hash_map::Entry};

type BodyKey = usize;
type InputBounds = Vec<Option<SolveIntegerInterval>>;

#[derive(Default)]
pub(super) struct Contexts {
    entered: BTreeMap<(BodyKey, usize), usize>,
    proven: Vec<Context>,
}

struct Context {
    owner: u32,
    body: BodyKey,
    operations: BTreeSet<usize>,
}

impl Contexts {
    pub(super) fn entered(&self, body: &TypedProgram, operation: usize) -> Option<(usize, u32)> {
        let &index = self.entered.get(&(body_key(body), operation))?;
        Some((index, self.proven[index].owner))
    }

    pub(super) fn contains(&self, context: usize, body: &TypedProgram, operation: usize) -> bool {
        self.proven.get(context).is_some_and(|proof| {
            proof.body == body_key(body) && proof.operations.contains(&operation)
        })
    }
}

struct Candidate {
    operation: usize,
    count: SolveRegisterId,
    limit: i64,
}

pub(super) struct Discovery<'a> {
    table: &'a SolvePureCallTable,
    candidates: BTreeMap<u32, Vec<Candidate>>,
    contexts: Contexts,
    analyzed: HashMap<(u32, InputBounds), Option<usize>>,
}

impl<'a> Discovery<'a> {
    pub(super) fn new(table: &'a SolvePureCallTable, limits: &BTreeMap<u32, i64>) -> Self {
        let candidates = table
            .owners()
            .iter()
            .filter_map(|owner| {
                let body = owner.body();
                let generic = body.integer_intervals();
                let sites: Vec<_> = body
                    .operations()
                    .iter()
                    .enumerate()
                    .filter_map(|(operation, issued)| {
                        let (count, limit) = prefix_count(issued.operation(), limits)?;
                        (!fits(generic, count, limit)).then_some(Candidate {
                            operation,
                            count,
                            limit,
                        })
                    })
                    .collect();
                (!sites.is_empty()).then_some((owner.id().index(), sites))
            })
            .collect();
        Self {
            table,
            candidates,
            contexts: Contexts::default(),
            analyzed: HashMap::new(),
        }
    }

    pub(super) fn entered_call(
        &mut self,
        caller: SolveIntegerIntervals<'_>,
        operation: usize,
        call: &SolveOperation,
    ) {
        let SolveOperation::Call {
            owner,
            arguments,
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } = call
        else {
            return;
        };
        let Some(candidates) = self.candidates.get(&owner.index()) else {
            return;
        };
        if !state_arguments.is_empty()
            || !state_destinations.is_empty()
            || !runtime_arguments.is_empty()
            || !runtime_destinations.is_empty()
        {
            return;
        }
        let inputs: Vec<_> = arguments.iter().map(|&reg| caller.register(reg)).collect();
        if inputs.iter().all(Option::is_none) {
            return;
        }
        let index = match self.analyzed.entry((owner.index(), inputs)) {
            Entry::Occupied(entry) => *entry.get(),
            Entry::Vacant(entry) => {
                let proof = certify(
                    self.table,
                    *owner,
                    &entry.key().1,
                    candidates,
                    &mut self.contexts,
                );
                *entry.insert(proof)
            }
        };
        if let Some(index) = index {
            self.contexts
                .entered
                .insert((body_key(caller.program()), operation), index);
        }
    }

    pub(super) fn finish(self) -> Contexts {
        self.contexts
    }
}

fn certify(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    inputs: &InputBounds,
    candidates: &[Candidate],
    contexts: &mut Contexts,
) -> Option<usize> {
    table.with_primal_intervals_for_inputs(owner, inputs, |facts| {
        let operations: BTreeSet<_> = candidates
            .iter()
            .filter(|site| fits(facts, site.count, site.limit))
            .map(|site| site.operation)
            .collect();
        if operations.is_empty() {
            return None;
        }
        if let Some(index) = contexts
            .proven
            .iter()
            .position(|proof| proof.owner == owner.index() && proof.operations == operations)
        {
            return Some(index);
        }
        let index = contexts.proven.len();
        contexts.proven.push(Context {
            owner: owner.index(),
            body: body_key(facts.program()),
            operations,
        });
        Some(index)
    })?
}

fn fits(intervals: SolveIntegerIntervals<'_>, count: SolveRegisterId, limit: i64) -> bool {
    intervals
        .register(count)
        .is_some_and(|range| range.within(0, limit))
}

fn body_key(body: &TypedProgram) -> BodyKey {
    std::ptr::from_ref(body).addr()
}

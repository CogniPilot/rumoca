//! Publish consumed carries through exact conditional destinations and checked updates.

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterHome as Home, SolveRegisterId, TypedProgram,
};
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet};

use super::{ResultSlot, argument, direct_result, result_slot};

#[derive(Debug, Default, Serialize)]
pub(super) struct Publication {
    registers: BTreeMap<usize, usize>,
    branches: BTreeMap<usize, Arms>,
    stores: BTreeSet<usize>,
    outputs: BTreeSet<usize>,
    updates: BTreeSet<usize>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    rank_calls: BTreeMap<usize, RankStorage>,
}

#[derive(Debug, Serialize)]
struct RankStorage {
    private_work: Option<usize>,
}

#[derive(Debug, Serialize)]
struct Arms {
    yes: Publication,
    chain: Vec<Publication>,
    no: Publication,
}

impl Publication {
    pub(super) fn bind(&mut self, result: ResultSlot) {
        self.registers.insert(result.source, result.output);
        self.already_published(result);
    }

    pub(super) fn already_published(&mut self, result: ResultSlot) {
        self.outputs.insert(result.output);
        self.stores.insert(result.store);
    }

    pub(super) fn rank_call(
        &mut self,
        result: ResultSlot,
        register: usize,
        operation: usize,
        private_work: Option<usize>,
    ) {
        self.rank_calls
            .insert(operation, RankStorage { private_work });
        self.registers.insert(register, result.output);
    }

    pub(super) fn select(&mut self, result: ResultSlot, writer: usize, yes: Self, no: Self) {
        if yes.outputs.is_empty() && no.outputs.is_empty() {
            return;
        }
        self.bind(result);
        self.branches.insert(
            writer,
            Arms {
                yes,
                chain: Vec::new(),
                no,
            },
        );
    }

    fn merge(&mut self, other: Self) {
        self.registers.extend(other.registers);
        self.stores.extend(other.stores);
        self.outputs.extend(other.outputs);
        self.updates.extend(other.updates);
        self.rank_calls.extend(other.rank_calls);
        for (operation, incoming) in other.branches {
            match self.branches.entry(operation) {
                std::collections::btree_map::Entry::Vacant(entry) => {
                    entry.insert(incoming);
                }
                std::collections::btree_map::Entry::Occupied(mut entry) => {
                    entry.get_mut().merge(incoming);
                }
            }
        }
    }
}

impl Arms {
    fn merge(&mut self, other: Self) {
        self.yes.merge(other.yes);
        self.no.merge(other.no);
        for (arm, other) in self.chain.iter_mut().zip(other.chain) {
            arm.merge(other);
        }
    }
}

#[derive(Clone, Copy)]
enum Input {
    Result(usize),
    Argument(usize),
}

impl Input {
    fn matches(self, body: &TypedProgram, register: SolveRegisterId) -> bool {
        match self {
            Self::Result(result) => register.index() == result,
            Self::Argument(input) => {
                let home = body.storage_plan().aliases().registers()[register.index()];
                matches!(home, Home::InputSlot { slot } if argument(body, slot) == Some(input))
            }
        }
    }
}

pub(super) fn prepare(
    body: &TypedProgram,
    consumed: &BTreeMap<usize, usize>,
    direct: impl IntoIterator<Item = Publication>,
) -> Option<Publication> {
    let mut plan = Publication::default();
    for (&register, &output) in consumed {
        if let Some(publication) = prove(body, output, Input::Result(register)) {
            plan.merge(publication);
        }
    }
    for publication in direct {
        plan.merge(publication);
    }
    (!plan.outputs.is_empty()).then_some(plan)
}

fn prove(body: &TypedProgram, output: usize, source: Input) -> Option<Publication> {
    if !body.assigned_state_inputs().is_empty()
        || !body.assigned_state_outputs().is_empty()
        || body.runtime_tensor_count() != 0
    {
        return None;
    }
    let (result, writer) = result_slot(body, output)?;
    let mut plan = Publication::default();
    let operation = body.operations()[writer].operation();
    match operation {
        Op::Load { slot, .. } if matches!(source, Input::Argument(input) if argument(body, slot.index()) == Some(input)) =>
            {}
        Op::Conditional { .. } => {
            let branches = conditional(body, writer, result.source, source)?;
            plan.branches.insert(writer, branches);
            plan.registers.insert(result.source, output);
        }
        Op::AssignedConditional { program } if matches!(source, Input::Result(_)) => {
            if !exclusive_use(body, writer, source) {
                return None;
            }
            let argument = program
                .captures()
                .iter()
                .position(|&reg| source.matches(body, reg))?;
            return direct_result::forward_consumed(body, result, writer, argument);
        }
        Op::UpdateElement { aggregate, .. }
        | Op::UpdateSlice { aggregate, .. }
        | Op::UpdateView { aggregate, .. } => {
            if !source.matches(body, *aggregate) || !exclusive_use(body, writer, source) {
                return None;
            }
            plan.updates.insert(writer);
            plan.registers.insert(result.source, output);
        }
        _ => return None,
    }
    plan.outputs.insert(output);
    plan.stores.insert(result.store);
    Some(plan)
}

fn conditional(body: &TypedProgram, writer: usize, result: usize, source: Input) -> Option<Arms> {
    let Op::Conditional {
        captures,
        destinations,
        if_true,
        else_ifs,
        otherwise,
        ..
    } = body.operations()[writer].operation()
    else {
        return None;
    };
    if !exclusive_use(body, writer, source) {
        return None;
    }
    let argument = captures.iter().position(|&reg| source.matches(body, reg))?;
    let output = destinations.iter().position(|reg| reg.index() == result)?;
    let child = |body| prove(body, output, Input::Argument(argument));
    Some(Arms {
        yes: child(if_true.body())?,
        chain: else_ifs
            .iter()
            .map(|arm| {
                arm.guard_is_transparent().then_some(())?;
                child(arm.body().body())
            })
            .collect::<Option<_>>()?,
        no: child(otherwise.body())?,
    })
}

fn exclusive_use(body: &TypedProgram, writer: usize, source: Input) -> bool {
    body.operations()
        .iter()
        .enumerate()
        .all(|(ordinal, entry)| {
            let mut reads = 0;
            entry
                .operation()
                .visit_input_registers(|reg| reads += usize::from(source.matches(body, reg)));
            reads == usize::from(ordinal == writer)
        })
}

//! Independent pointwise stages and their checked composition.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{
    SolveDeviceArithmetic, SolveOperation as Op, SolvePureCallOutputKind, SolvePureCallOwner,
    SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId, SolveSlotPlacement, SolveValueType,
    TypedProgram,
};
use serde::Serialize;

use super::{SolveMapCompletion, SolveMapWorkers, prove_workers_for_arithmetic};

/// An independent map over the original output domain. Captures retain the
/// checked function's input order.
#[derive(Debug, Serialize)]
pub struct SolveMapStage<'table> {
    owner: SolvePureCallOwnerId,
    operation: usize,
    resources: crate::resource_profile::ResourceProfile,
    first: i64,
    points: u32,
    inputs: Vec<(usize, &'table SolveValueType)>,
    result: &'table SolveValueType,
    #[serde(skip)]
    completion: SolveMapCompletion,
    #[serde(skip)]
    point: &'table rumoca_ir_solve::TypedProgram,
}

impl SolveMapStage<'_> {
    pub fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    pub fn operation(&self) -> usize {
        self.operation
    }

    pub fn point(&self) -> &rumoca_ir_solve::TypedProgram {
        self.point
    }

    pub fn resources(&self) -> crate::resource_profile::ResourceProfile {
        self.resources
    }

    pub fn points(&self) -> u32 {
        self.points
    }

    pub fn first(&self) -> i64 {
        self.first
    }

    pub fn inputs(&self) -> &[(usize, &SolveValueType)] {
        &self.inputs
    }

    pub fn point_result(&self) -> &SolveValueType {
        self.result
    }

    pub fn completion(&self) -> SolveMapCompletion {
        self.completion
    }
}

/// A standalone stage may bypass an entry only when its entire body is
/// argument loads, the proved Map, and publication of that Map's result.
fn standalone_maps(table: &SolvePureCallTable) -> Vec<SolveMapStage<'_>> {
    prove_workers_for_arithmetic(table, SolveDeviceArithmetic::Portable)
        .maps
        .into_iter()
        .filter_map(standalone)
        .collect()
}

/// Source of an operand in a sequence of checked stage invocations.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveMapInput {
    Argument(usize),
    Stage(usize),
}

/// A checked invocation and the exact sources of its ordered arguments.
#[derive(Debug)]
pub struct SolveMapInvocation {
    owner: SolvePureCallOwnerId,
    inputs: Vec<SolveMapInput>,
}

impl SolveMapInvocation {
    pub fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    pub fn inputs(&self) -> &[SolveMapInput] {
        &self.inputs
    }
}

/// A whole pure call decomposed into ordered pointwise stage invocations.
#[derive(Debug)]
pub struct SolveMapComposition {
    owner: SolvePureCallOwnerId,
    stages: Vec<SolveMapInvocation>,
    results: Vec<usize>,
}

impl SolveMapComposition {
    pub fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    pub fn stages(&self) -> &[SolveMapInvocation] {
        &self.stages
    }

    pub fn results(&self) -> &[usize] {
        &self.results
    }
}

/// Prove a complete composition of calls, immutable argument loads and
/// complete output stores.
/// Each stage must already have its own independent, total Map proof.
pub fn prepare_map_stages(
    table: &SolvePureCallTable,
) -> (Vec<SolveMapStage<'_>>, Vec<SolveMapComposition>) {
    let maps = standalone_maps(table);
    let compositions = map_compositions(table, &maps);
    (maps, compositions)
}

fn map_compositions(
    table: &SolvePureCallTable,
    maps: &[SolveMapStage<'_>],
) -> Vec<SolveMapComposition> {
    let admitted: BTreeSet<_> = maps
        .iter()
        .filter(|map| map.completion() == SolveMapCompletion::Infallible)
        .map(|map| map.owner().index())
        .collect();
    if admitted.is_empty() {
        return Vec::new();
    }
    table
        .owners()
        .iter()
        .filter_map(|owner| compose(owner, &admitted))
        .collect()
}

fn compose(owner: &SolvePureCallOwner, admitted: &BTreeSet<u32>) -> Option<SolveMapComposition> {
    let body = owner.body();
    if body
        .operations()
        .iter()
        .filter(|operation| map_call(operation.operation(), admitted).is_some())
        .take(2)
        .count()
        < 2
    {
        return None;
    }
    let facts = body.print_facts()?;
    let stores = owner
        .outputs()
        .iter()
        .enumerate()
        .map(|(output, definition)| {
            let (operation, source) = facts.output_store(output)?;
            (definition.kind() == SolvePureCallOutputKind::Result)
                .then_some((operation, (output, source)))
        })
        .collect::<Option<BTreeMap<_, _>>>()?;
    let mut results = vec![None; owner.outputs().len()];
    let mut values = BTreeMap::new();
    let mut stages = Vec::new();
    for (index, operation) in body.operations().iter().enumerate() {
        if let Some(&(output, source)) = stores.get(&index) {
            let SolveMapInput::Stage(stage) = *values.get(&source.index())? else {
                return None;
            };
            results[output] = Some(stage);
            continue;
        }
        if let Some((destination, argument)) = argument_load(body, operation.operation()) {
            values.insert(destination.index(), SolveMapInput::Argument(argument));
            continue;
        }
        let (callee, arguments, result) = map_call(operation.operation(), admitted)?;
        let inputs = arguments
            .iter()
            .map(|id| values.get(&id.index()).copied())
            .collect::<Option<_>>()?;
        values.insert(result.index(), SolveMapInput::Stage(stages.len()));
        stages.push(SolveMapInvocation {
            owner: callee,
            inputs,
        });
    }
    let results = results.into_iter().collect::<Option<Vec<_>>>()?;
    (!results.is_empty()).then_some(SolveMapComposition {
        owner: owner.id(),
        stages,
        results,
    })
}

fn argument_load(program: &TypedProgram, operation: &Op) -> Option<(SolveRegisterId, usize)> {
    let Op::Load { destination, slot } = operation else {
        return None;
    };
    let SolveSlotPlacement::Argument { argument } = program.storage_plan().slots()[slot.index()]
    else {
        return None;
    };
    Some((*destination, argument))
}

fn map_call<'a>(
    call: &'a Op,
    admitted: &BTreeSet<u32>,
) -> Option<(SolvePureCallOwnerId, &'a [SolveRegisterId], SolveRegisterId)> {
    let Op::Call {
        owner,
        arguments,
        destinations,
        assertion_forwarding,
        state_arguments,
        state_destinations,
        runtime_arguments,
        runtime_destinations,
    } = call
    else {
        return None;
    };
    let [result] = destinations.as_ref() else {
        return None;
    };
    (admitted.contains(&owner.index())
        && assertion_forwarding.is_empty()
        && state_arguments.is_empty()
        && state_destinations.is_empty()
        && runtime_arguments.is_empty()
        && runtime_destinations.is_empty())
    .then_some((*owner, arguments, *result))
}

fn standalone(proof: SolveMapWorkers<'_>) -> Option<SolveMapStage<'_>> {
    let (owner, program, operation) = proof.site();
    let source = proof.table.owner(owner)?;
    let [axis] = proof.domain().binders.as_slice() else {
        return None;
    };
    let [output] = source.outputs() else {
        return None;
    };
    let points = u32::try_from(proof.domain().scalar_count().ok()?).ok()?;
    if points == 0
        || axis.step != 1
        || !std::ptr::eq(source.body(), program)
        || output.kind() != SolvePureCallOutputKind::Result
    {
        return None;
    }
    let (loads, tail) = program.operations().split_at(operation);
    let [map, store] = tail else {
        return None;
    };
    let Op::Map {
        destination,
        captures,
        body,
        ..
    } = map.operation()
    else {
        return None;
    };
    let Op::Store { source: stored, .. } = store.operation() else {
        return None;
    };
    if destination != stored || program.print_facts()?.output_store(0)? != (operation + 1, *stored)
    {
        return None;
    }
    let inputs = loads
        .iter()
        .map(|load| {
            let (destination, argument) = argument_load(program, load.operation())?;
            Some((
                destination.index(),
                (argument, source.inputs().get(argument)?),
            ))
        })
        .collect::<Option<BTreeMap<_, _>>>()?;
    let inputs = captures
        .iter()
        .map(|capture| inputs.get(&capture.index()).copied())
        .collect::<Option<Vec<_>>>()?;
    let [result] = body.outputs() else {
        return None;
    };
    (result.scalar_count() > 0 && inputs.iter().all(|(_, ty)| ty.scalar_count() > 0)).then_some(
        SolveMapStage {
            owner,
            operation,
            resources: crate::resource_profile::describe(body.body()),
            first: axis.lower,
            points,
            inputs,
            result,
            completion: proof.completion(),
            point: body.body(),
        },
    )
}

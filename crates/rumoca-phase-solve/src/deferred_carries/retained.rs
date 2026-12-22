//! Preserve private carry storage along a checked sequence of selected arms.

use super::DeferredFoldCarries;
use crate::packed_substitution::PackedCallPaths;
use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterHome as Home, SolveRegisterId, SolveScalarType,
    SolveStorageClass, TypedProgram,
};
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet};

mod consuming;
mod direct_result;
mod publication;

#[derive(Debug, Serialize)]
pub struct RetainedFold {
    carries: Vec<usize>,
    borrowed: BTreeMap<usize, usize>,
    transition: Region,
    #[serde(skip)]
    direct_outputs: BTreeSet<usize>,
}

impl RetainedFold {
    pub fn carries(&self) -> &[usize] {
        &self.carries
    }
}

#[derive(Debug, Serialize)]
struct Region {
    results: Vec<ResultSlot>,
    branch: Option<Branch>,
    sources: Vec<CarrySource>,
    stores: BTreeMap<usize, usize>,
    outputs: BTreeMap<usize, usize>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    consumed_deferred: BTreeMap<usize, usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    publication: Option<publication::Publication>,
}

impl Region {
    fn new(results: Vec<ResultSlot>, sources: Vec<CarrySource>, branch: Option<Branch>) -> Self {
        let stores = results
            .iter()
            .enumerate()
            .map(|(i, slot)| (slot.store, i))
            .collect();
        let outputs = results
            .iter()
            .enumerate()
            .map(|(i, slot)| (slot.output, i))
            .collect();
        Self {
            results,
            branch,
            sources,
            stores,
            outputs,
            consumed_deferred: BTreeMap::new(),
            publication: None,
        }
    }

    fn merge(&mut self, other: Self) {
        let (Some(current), Some(other_branch)) = (&mut self.branch, other.branch) else {
            return;
        };
        if self.results != other.results || current.operation != other_branch.operation {
            return;
        }
        merge_arm(&mut current.if_true, other_branch.if_true);
        merge_arm(&mut current.if_false, other_branch.if_false);
    }
}

#[derive(Debug, Serialize)]
struct Branch {
    operation: usize,
    if_true: Option<Box<Region>>,
    if_false: Option<Box<Region>>,
}

fn merge_arm(current: &mut Option<Box<Region>>, other: Option<Box<Region>>) {
    let Some(other) = other else {
        return;
    };
    if let Some(current) = current {
        current.merge(*other);
    } else {
        *current = Some(other);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
struct ResultSlot {
    #[serde(skip)]
    output: usize,
    #[serde(skip)]
    store: usize,
    source: usize,
    extent: u32,
}

struct Route {
    steps: Vec<((usize, bool), ResultSlot)>,
    leaf: (ResultSlot, CarrySource),
}

#[derive(Debug, Clone, Copy, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum CarrySource {
    Same,
    Deferred { argument: usize },
}

#[derive(Clone, Copy)]
struct Origin {
    carry: usize,
    may_materialize: bool,
}

struct Trace<'a> {
    body: &'a TypedProgram,
    origins: &'a [Option<Origin>],
    deferred: Option<&'a BTreeSet<usize>>,
}

pub(super) fn prove_folds(
    body: &TypedProgram,
    borrowed: &BTreeMap<usize, Vec<usize>>,
    children: &BTreeMap<usize, DeferredFoldCarries>,
    packed: Option<&PackedCallPaths>,
) -> BTreeMap<usize, RetainedFold> {
    let print = body.print_plan();
    body.operations()
        .iter()
        .enumerate()
        .filter_map(|(ordinal, operation)| {
            let Op::Fold { transition, .. } = operation.operation() else {
                return None;
            };
            // A limit on the binder only replaces the per-pass continuation
            // test with the loop's bound; each pass the loop runs is the same
            // transition call. A cursor limit checks a span of the carries
            // before the loop, so it keeps the staged carries.
            if print.has_fold_edit(ordinal) || print.has_cursor_limit(ordinal) {
                return None;
            }
            let transition = transition.body();
            let deferred = children.get(&std::ptr::from_ref(transition).addr());
            let borrowed = borrowed.get(&ordinal).map_or(&[][..], Vec::as_slice);
            prove_fold(body, operation.operation(), borrowed, deferred, packed)
                .map(|proof| (ordinal, proof))
        })
        .collect()
}

fn prove_fold(
    enclosing: &TypedProgram,
    operation: &Op,
    borrowed: &[usize],
    deferred: Option<&DeferredFoldCarries>,
    packed: Option<&PackedCallPaths>,
) -> Option<RetainedFold> {
    let Op::Fold {
        destinations,
        transition,
        ..
    } = operation
    else {
        return None;
    };
    let body = transition.body();
    let homes = enclosing.storage_plan().aliases().registers();
    let roots: Vec<_> = destinations
        .iter()
        .map(|&reg| private_root(homes, reg.index()))
        .collect();
    let origins: Vec<_> = (0..destinations.len())
        .map(|carry| {
            Some(Origin {
                carry,
                may_materialize: false,
            })
        })
        .collect();
    let trace = Trace {
        body,
        origins: &origins,
        deferred: deferred.map(DeferredFoldCarries::registers),
    };
    let mut groups = BTreeMap::<Vec<_>, Vec<_>>::new();
    for (carry, (&destination, &root)) in destinations.iter().zip(&roots).enumerate() {
        let ty = &enclosing.register_types()[destination.index()];
        if ty.scalar_count() <= 1
            || !matches!(ty.element_type(), SolveScalarType::Real { .. })
            || root.is_none()
            || roots.iter().filter(|&&other| other == root).count() != 1
        {
            continue;
        }
        for route in trace.routes(carry, carry) {
            let path = route.steps.iter().map(|(step, _)| *step).collect();
            groups.entry(path).or_default().push((carry, route));
        }
    }
    // Choose the path retaining the most cells.
    let (path, group) = groups.iter().max_by_key(|(_, group)| {
        group
            .iter()
            .map(|(_, route)| u64::from(route.leaf.0.extent))
            .sum::<u64>()
    })?;
    let carries: Vec<_> = group.iter().map(|(carry, _)| *carry).collect();
    let consumable: BTreeSet<_> = carries
        .iter()
        .copied()
        .filter(|carry| !borrowed.contains(carry))
        .collect();
    let borrowed = carries
        .iter()
        .enumerate()
        .filter(|(_, carry)| borrowed.contains(carry))
        .map(|(retention_index, &carry)| (carry, retention_index))
        .collect();
    let mut transition = region_path(path, group);
    for (other_path, other_group) in &groups {
        if other_path != path
            && other_group
                .iter()
                .map(|(carry, _)| carry)
                .eq(carries.iter())
        {
            transition.merge(region_path(other_path, other_group));
        }
    }
    transition.consumed_deferred = consuming::prepare(enclosing, operation, deferred, &consumable);
    let (direct_outputs, publications): (BTreeSet<_>, Vec<_>) = carries
        .iter()
        .filter_map(|&output| {
            let publication =
                direct_result::prepare(enclosing, operation, &transition, output, packed)?;
            Some((output, publication))
        })
        .unzip();
    transition.publication =
        publication::prepare(body, &transition.consumed_deferred, publications);
    Some(RetainedFold {
        carries,
        borrowed,
        transition,
        direct_outputs,
    })
}

fn region_path(path: &[(usize, bool)], group: &[(usize, Route)]) -> Region {
    let (results, sources) = group.iter().map(|(_, route)| route.leaf).unzip();
    let mut region = Region::new(results, sources, None);
    for (depth, &(operation, when_true)) in path.iter().enumerate().rev() {
        let (if_true, if_false) = if when_true {
            (Some(Box::new(region)), None)
        } else {
            (None, Some(Box::new(region)))
        };
        region = Region::new(
            group
                .iter()
                .map(|(_, route)| route.steps[depth].1)
                .collect(),
            Vec::new(),
            Some(Branch {
                operation,
                if_true,
                if_false,
            }),
        );
    }
    region
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CarryHome {
    Register(usize),
    OutputSlot(usize),
}

fn private_root(homes: &[Home], register: usize) -> Option<CarryHome> {
    match homes.get(register)? {
        Home::Own => Some(CarryHome::Register(register)),
        Home::Register { register: root } if homes.get(*root) == Some(&Home::Own) => {
            Some(CarryHome::Register(*root))
        }
        // The host renderer enables retention only in the render mode where
        // these registers have private backing until the output epilogue.
        Home::OutputSlot { slot } => Some(CarryHome::OutputSlot(*slot)),
        _ => None,
    }
}

impl Trace<'_> {
    fn routes(&self, carry: usize, output: usize) -> Vec<Route> {
        let Some((result, producer)) = result_slot(self.body, output) else {
            return Vec::new();
        };
        let op = self.body.operations()[producer].operation();
        if let Op::Load { slot, .. } = op
            && let Some(argument) = argument(self.body, slot.index())
            && let Some(Some(origin)) = self.origins.get(argument)
            && origin.carry == carry
        {
            let source = if origin.may_materialize {
                CarrySource::Deferred { argument }
            } else {
                CarrySource::Same
            };
            return vec![Route {
                steps: Vec::new(),
                leaf: (result, source),
            }];
        }
        self.arm_routes(carry, result, producer, op)
    }

    fn arm_routes(&self, carry: usize, result: ResultSlot, producer: usize, op: &Op) -> Vec<Route> {
        let Some(branches) = branches(op) else {
            return Vec::new();
        };
        let Some(output) = branches
            .destinations
            .iter()
            .position(|reg| reg.index() == result.source)
        else {
            return Vec::new();
        };
        let origins: Vec<_> = branches
            .captures
            .iter()
            .map(|reg| self.origin(reg.index(), producer))
            .collect();
        let mut routes = Vec::new();
        for (when_true, body) in [(true, branches.yes), (false, branches.no)] {
            let trace = Trace {
                body,
                origins: &origins,
                deferred: None,
            };
            for mut route in trace.routes(carry, output) {
                route.steps.insert(0, ((producer, when_true), result));
                routes.push(route);
            }
        }
        routes
    }

    fn origin(&self, register: usize, before: usize) -> Option<Origin> {
        let producer = writer(self.body, register)?;
        if producer >= before {
            return None;
        }
        match self.body.operations()[producer].operation() {
            Op::Load { slot, .. } => *self.origins.get(argument(self.body, slot.index())?)?,
            Op::Fold {
                destinations,
                initial,
                ..
            } if self
                .deferred
                .is_some_and(|deferred| deferred.contains(&register)) =>
            {
                let position = destinations.iter().position(|id| id.index() == register)?;
                let mut origin = self.origin(initial.get(position)?.index(), producer)?;
                origin.may_materialize = true;
                Some(origin)
            }
            _ => None,
        }
    }
}

fn result_slot(body: &TypedProgram, output: usize) -> Option<(ResultSlot, usize)> {
    let slot = body
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .nth(output)?;
    let mut store = None;
    for (index, operation) in body.operations().iter().enumerate() {
        match operation.operation() {
            Op::Store {
                slot: target,
                source,
            } if *target == slot.id() => {
                store.is_none().then_some(())?;
                store = Some((index, source.index()));
            }
            Op::Load { slot: target, .. } if *target == slot.id() => return None,
            _ => {}
        }
    }
    let (store, source) = store?;
    let producer = writer(body, source)?;
    if producer >= store || !stable_readers(body, source, store, slot.id().index()) {
        return None;
    }
    Some((
        ResultSlot {
            output,
            store,
            source,
            extent: slot.value_type().scalar_count(),
        },
        producer,
    ))
}

fn stable_readers(body: &TypedProgram, source: usize, store: usize, slot: usize) -> bool {
    let homes = body.storage_plan().aliases().registers();
    let home = homes[source];
    if !matches!(home, Home::Own | Home::InputSlot { .. }) && home != (Home::OutputSlot { slot }) {
        return false;
    }
    for (register, &other) in homes.iter().enumerate() {
        if register != source
            && (other == (Home::Register { register: source })
                || (other == home && matches!(home, Home::OutputSlot { .. })))
        {
            return false;
        }
    }
    body.operations()
        .iter()
        .enumerate()
        .all(|(index, operation)| {
            index == store
                || branches(operation.operation()).is_some()
                || !reads(operation.operation(), source)
        })
}

fn reads(operation: &Op, register: usize) -> bool {
    let mut reads = false;
    operation.visit_input_registers(|id| reads |= id.index() == register);
    reads
}

fn writer(body: &TypedProgram, register: usize) -> Option<usize> {
    let mut found = None;
    for (index, issued) in body.operations().iter().enumerate() {
        let mut writes = false;
        issued
            .operation()
            .visit_output_registers(|id| writes |= id.index() == register);
        if writes && found.replace(index).is_some() {
            return None;
        }
    }
    found
}

fn argument(body: &TypedProgram, slot: usize) -> Option<usize> {
    match body.storage_plan().slots().get(slot)? {
        rumoca_ir_solve::SolveSlotPlacement::Argument { argument } => Some(*argument),
        _ => None,
    }
}

struct Branches<'a> {
    destinations: &'a [SolveRegisterId],
    captures: &'a [SolveRegisterId],
    yes: &'a TypedProgram,
    no: &'a TypedProgram,
}

fn branches(op: &Op) -> Option<Branches<'_>> {
    match op {
        Op::AssignedConditional { program } => Some(Branches {
            destinations: program.destinations(),
            captures: program.captures(),
            yes: program.if_true().body(),
            no: program.if_false().body(),
        }),
        Op::Conditional {
            destinations,
            captures,
            if_true,
            else_ifs,
            otherwise,
            ..
        } if else_ifs.is_empty() => Some(Branches {
            destinations,
            captures,
            yes: if_true.body(),
            no: otherwise.body(),
        }),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sibling_route_requires_the_same_store_and_output() {
        let result = ResultSlot {
            output: 0,
            store: 2,
            source: 1,
            extent: 400,
        };
        let leaf = || {
            Some(Box::new(Region::new(
                vec![result],
                vec![CarrySource::Same],
                None,
            )))
        };
        let mut accepted = Region::new(
            vec![result],
            vec![],
            Some(Branch {
                operation: 0,
                if_true: leaf(),
                if_false: None,
            }),
        );
        for rejected in [
            ResultSlot { store: 3, ..result },
            ResultSlot {
                output: 1,
                ..result
            },
        ] {
            accepted.merge(Region::new(
                vec![rejected],
                vec![],
                Some(Branch {
                    operation: 0,
                    if_true: None,
                    if_false: leaf(),
                }),
            ));
            let branch = accepted.branch.as_ref().unwrap();
            assert!(branch.if_true.is_some());
            assert!(branch.if_false.is_none());
        }
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A device entry has a distinct local register even for an output-homed
//! tensor. Its last update may consume an earlier private aggregate in place.
//! Publishing that register to a caller is a separate decision.

use super::{
    BoundUpdates, Home, Op, Reg, TypedProgram, final_output, output_ordinal, private_root,
};
use rumoca_ir_solve::{SolveOutputDemand, SolveRegisterPlacement};

impl BoundUpdates {
    /// Reuse complete frame arrays at an ordinary typed device entry. The
    /// output itself may be staged, nullable or privately bound by the caller.
    #[must_use]
    pub fn for_device_entry(body: &TypedProgram, demand: &SolveOutputDemand) -> Self {
        let mut plan = Self::default();
        let homes = body.storage_plan().aliases().registers();
        let lifetime = group_lifetimes(body);
        for (index, issued) in body.operations().iter().enumerate() {
            let Some((destination, aggregate)) = update(issued.operation()) else {
                continue;
            };
            let Home::OutputSlot { slot } = homes[destination.index()] else {
                continue;
            };
            let Some(root) = private_root(homes, aggregate) else {
                continue;
            };
            if lifetime[root] != (true, index)
                || !body.register_moves_at(aggregate, index)
                || !whole_frame(body, root, aggregate, destination)
                || !sole_group_read(issued.operation(), homes, root)
            {
                continue;
            }
            let Some(output) = output_ordinal(body, slot) else {
                continue;
            };
            if demand.wants(output)
                && let Some((store, source)) = final_output(body, output)
                && store > index
                && source == destination
            {
                plan.homes.insert(root, destination.index());
                plan.consumed.insert(index);
            }
        }
        plan
    }
}

fn update(operation: &Op) -> Option<(Reg, Reg)> {
    match *operation {
        Op::UpdateElement {
            destination,
            aggregate,
            ..
        }
        | Op::UpdateSlice {
            destination,
            aggregate,
            ..
        }
        | Op::UpdateView {
            destination,
            aggregate,
            ..
        } => Some((destination, aggregate)),
        _ => None,
    }
}

// Only mutable, materialized producers. In particular, no constant table,
// borrowed input, projection or assigned payload can be the seed.
fn group_lifetimes(body: &TypedProgram) -> Vec<(bool, usize)> {
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    let reads = storage.fusion().last_reads();
    let mut groups = vec![(false, 0); homes.len()];
    for (index, issued) in body.operations().iter().enumerate() {
        let op = issued.operation();
        op.visit_output_registers(|reg| {
            let Some(root) = private_root(homes, reg) else {
                return;
            };
            if reg.index() == root {
                groups[root].0 = matches!(op, Op::Fill { .. } | Op::Fold { .. });
            }
            let last = index.max(reads[reg.index()].unwrap_or(index));
            groups[root].1 = groups[root].1.max(last);
        });
    }
    groups
}

fn whole_frame(body: &TypedProgram, root: usize, source: Reg, destination: Reg) -> bool {
    let ty = &body.register_types()[root];
    [root, source.index(), destination.index()]
        .into_iter()
        .all(|r| {
            body.register_types()[r] == *ty
                && matches!(
                    body.storage_plan().registers()[r],
                    SolveRegisterPlacement::Frame { .. }
                )
        })
}

fn sole_group_read(operation: &Op, homes: &[Home], root: usize) -> bool {
    let mut reads = 0;
    operation.visit_input_registers(|r| {
        if private_root(homes, r) == Some(root) {
            reads += 1;
        }
    });
    reads == 1
}

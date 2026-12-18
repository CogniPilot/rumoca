//! A single branch for an ordered group of scalar selections.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{
    SolveLiveness, SolveOperation, SolveOutputDemand, SolveRegisterId, SolveScalarType,
    TypedProgram,
};
use serde::Serialize;

/// Native branch placement for one exact, demand-projected Solve body.
#[derive(Default, Serialize)]
pub struct SharedScalarSelections {
    starts: BTreeMap<usize, SelectionGroup>,
    followers: BTreeSet<usize>,
}

#[derive(Serialize)]
struct SelectionGroup {
    condition: usize,
    copies: Vec<SelectionCopy>,
}

#[derive(Serialize)]
struct SelectionCopy {
    destination: usize,
    if_true: usize,
    if_false: usize,
}

impl SharedScalarSelections {
    /// A group retains the original order of all writes in both branches.
    /// The checked Boolean predicate is immutable across the group because
    /// every live operation it contains writes only a scalar Real result.
    pub fn prepare(body: &TypedProgram, demand: &SolveOutputDemand) -> (SolveLiveness, Self) {
        let live = SolveLiveness::of(body, demand);
        let mut plan = Self::default();
        let operations = body
            .operations()
            .iter()
            .enumerate()
            .filter(|(index, _)| !live.is_dead(*index));
        let mut candidates = operations
            .map(|(index, issued)| (index, scalar_selection(body, issued.operation())))
            .peekable();

        while let Some((index, selection)) = candidates.next() {
            let Some((condition, first)) = selection else {
                continue;
            };
            let mut copies = vec![first];
            while let Some((index, Some((_, copy)))) = candidates
                .next_if(|(_, next)| next.as_ref().is_some_and(|(reg, _)| *reg == condition))
            {
                plan.followers.insert(index);
                copies.push(copy);
            }
            if copies.len() > 1 {
                plan.starts.insert(
                    index,
                    SelectionGroup {
                        condition: condition.index(),
                        copies,
                    },
                );
            }
        }
        (live, plan)
    }

    pub fn is_empty(&self) -> bool {
        self.starts.is_empty()
    }
}

fn scalar_selection(
    body: &TypedProgram,
    operation: &SolveOperation,
) -> Option<(SolveRegisterId, SelectionCopy)> {
    let SolveOperation::Select {
        destination,
        condition,
        if_true,
        if_false,
    } = operation
    else {
        return None;
    };
    let ty = &body.register_types()[destination.index()];
    if !ty.dimensions().is_empty() || !matches!(ty.element_type(), SolveScalarType::Real { .. }) {
        return None;
    }
    Some((
        *condition,
        SelectionCopy {
            destination: destination.index(),
            if_true: if_true.index(),
            if_false: if_false.index(),
        },
    ))
}

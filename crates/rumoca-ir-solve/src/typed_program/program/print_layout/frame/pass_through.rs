//! Scalar conditional results that keep the same value on both paths.
//! Issued alongside the owner's pooled registers, outside the serialized
//! program and its identity.

#[cfg(test)]
mod tests;

use super::super::super::{SolveOperation, SolveProgramRegion, TypedProgram};
use super::super::storage::Homed;
use super::SolvePooledProgram;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct PassThrough {
    roots: Box<[Option<usize>]>,
    arms: Box<[(usize, usize, usize)]>,
    redundant: Box<[usize]>,
}

impl SolvePooledProgram {
    /// Per register, the original scalar capture both branches return unchanged.
    #[must_use]
    pub const fn pass_of(&self) -> &[Option<usize>] {
        &self.pass.roots
    }

    /// Operation indices of each pass-through (conditional, true store, false store).
    /// The two stores are indexed within their respective arm bodies.
    #[must_use]
    pub const fn pass_through_stores(&self) -> &[(usize, usize, usize)] {
        &self.pass.arms
    }

    /// Operation indices of stores that repeat the scalar already in the slot.
    #[must_use]
    pub const fn redundant_stores(&self) -> &[usize] {
        &self.pass.redundant
    }
}

pub(super) fn analyze(program: &TypedProgram, homed: &Homed) -> Result<PassThrough, String> {
    let layout = program.print_layout()?;
    let storage = &layout.storage_layout;
    let types = program.register_types();
    let scalar = |r: usize| types[r].dimensions().is_empty();
    let unserved = |r: usize| {
        layout.alias_of[r].is_none()
            && storage.forward_to()[r].is_none()
            && storage.same_as()[r].is_none()
            && storage.inline_of()[r].is_none()
            && !homed.registers().contains(&r)
    };
    let mut roots = vec![None; types.len()];
    let mut held = vec![None; program.slots().len()];
    let mut arms = Vec::new();
    let mut redundant = Vec::new();
    for (index, issued) in program.operations().iter().enumerate() {
        // Only this program's stores write its slots. Calls write
        // destination registers and nested regions have their own slots.
        if let SolveOperation::Store { slot, source } = issued.operation() {
            let r = source.index();
            let root = scalar(r).then(|| roots[r].unwrap_or(r));
            if root.is_some() && held[slot.index()] == root {
                redundant.push(index);
            }
            held[slot.index()] = root;
            continue;
        }
        // Only a two-way conditional reads the same captures in both
        // regions. In a chain later regions read the guard's tuple.
        let SolveOperation::Conditional {
            captures,
            destinations,
            if_true,
            otherwise,
            else_ifs,
            ..
        } = issued.operation()
        else {
            continue;
        };
        if !else_ifs.is_empty() {
            continue;
        }
        let yes = arm(if_true)?;
        let no = arm(otherwise)?;
        for (k, destination) in destinations.iter().enumerate() {
            let (Some((j, t)), Some((other, f))) = (yes[k], no[k]) else {
                continue;
            };
            let d = destination.index();
            let c = captures[j].index();
            if j == other && scalar(d) && types[c] == types[d] && unserved(d) {
                // Registers have one definition, earlier than their uses.
                // Resolve the whole chain in one step.
                roots[d] = Some(roots[c].unwrap_or(c));
                arms.push((index, t, f));
            }
        }
    }
    Ok(PassThrough {
        roots: roots.into(),
        arms: arms.into(),
        redundant: redundant.into(),
    })
}

/// In output order, the input ordinal and store for each unchanged capture.
/// Region construction checks that inputs precede outputs, that each output
/// is stored exactly once and never read, and that only locals follow them.
/// An aliased load has the exact slot type and no later store to that slot.
fn arm(region: &SolveProgramRegion) -> Result<Vec<Option<(usize, usize)>>, String> {
    let body = region.body();
    let aliases = &body.print_layout()?.alias_of;
    let inputs = region.inputs().len();
    let mut found = vec![None; region.outputs().len()];
    for (index, issued) in body.operations().iter().enumerate() {
        let SolveOperation::Store { slot, source } = issued.operation() else {
            continue;
        };
        if let Some(output) = slot
            .index()
            .checked_sub(inputs)
            .and_then(|k| found.get_mut(k))
        {
            *output = aliases[source.index()]
                .filter(|&s| s < inputs)
                .map(|j| (j, index));
        }
    }
    Ok(found)
}

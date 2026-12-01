//! Closed native links can share a binding across all calls to a private owner.

use super::*;
use crate::SolveBooleanInput;
use std::collections::{BTreeMap, btree_map::Entry};

impl SolvePureCallTable {
    /// Specialized bodies for a closed, acyclic link with dynamic public roots.
    ///
    /// Each private body is bound only where every reachable call occurrence
    /// supplies the same literal. Call IDs, operation coordinates and input
    /// layouts are unchanged. Use the original body for IDs absent from the
    /// result. The link must expose only the supplied roots as external entries.
    /// Recursive groups and missing bodies decline this form of linking.
    pub fn linked_boolean_bodies(
        &self,
        roots: &[SolvePureCallOwnerId],
        directional: bool,
    ) -> Option<BTreeMap<u32, TypedProgram>> {
        let mut pending: BTreeMap<_, Vec<_>> = roots
            .iter()
            .map(|root| (root.index(), Vec::new()))
            .collect();
        let mut bodies = BTreeMap::new();
        // An acyclic owner only calls earlier owners. A binding is complete
        // when its owner is popped, before we inspect that owner's own calls.
        while let Some((index, inputs)) = pending.pop_last() {
            let id = SolvePureCallOwnerId(index);
            if self.recursive_group(id).is_some() {
                return None;
            }
            let owner = self.owner(id)?;
            let original = if directional {
                owner.directional()?.body()
            } else {
                owner.body()
            };
            if !inputs.is_empty() {
                bodies.insert(index, original.bind_boolean_inputs(&inputs)?);
            }
            let body = bodies.get(&index).unwrap_or(original);
            if !record_child_bindings(body, index, &mut pending) {
                return None;
            }
        }
        Some(bodies)
    }
}

fn record_child_bindings(
    body: &TypedProgram,
    caller: u32,
    pending: &mut BTreeMap<u32, Vec<SolveBooleanInput>>,
) -> bool {
    let mut acyclic = true;
    super::recursion::visit_programs(body, &mut |region| {
        region.visit_boolean_call_inputs(|_, owner, incoming| {
            let callee = owner.index();
            if callee >= caller {
                acyclic = false;
                return;
            }
            match pending.entry(callee) {
                Entry::Vacant(entry) => {
                    entry.insert(incoming);
                }
                Entry::Occupied(mut entry) => {
                    entry
                        .get_mut()
                        .retain(|fact| incoming.binary_search(fact).is_ok());
                }
            }
        });
    });
    acyclic
}

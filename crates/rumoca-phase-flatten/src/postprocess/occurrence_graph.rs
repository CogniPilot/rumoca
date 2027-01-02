//! Navigate the Flat occurrence graph by exact declaration identity.
//!
//! Instantiation records one occurrence per concrete component, connector,
//! record field and class body (`flat::Model::instance_relations`). Each
//! occurrence carries the `DefId` it was declared by and, for an array
//! element, that element's indices. A source-written reference such as
//! `plug.pin[k].v` is exactly a walk over that graph: start at the class
//! occurrence the equation belongs to, then select one member per path part.
//!
//! Resolving a reference this way is what lets the collapse pass name the flat
//! variable an occurrence materialized without synthesizing or parsing a
//! rendered path (SPEC_0036).

#[cfg(test)]
mod tests;

use rumoca_core::{CheckedExtents, DefId, InstanceId};
use rumoca_ir_flat as flat;
use rustc_hash::FxHashMap;

/// Bound on how many nested base-class occurrences a member lookup searches.
///
/// Inherited members live under the base-class occurrence rather than the
/// deriving class occurrence, so a member lookup descends through `extends`
/// levels. The bound keeps a cyclic graph from looping.
const MAX_INHERITED_SCOPE_DEPTH: u8 = 32;

/// One scalar or array element under its owning scope and declaration.
struct Member {
    instance: InstanceId,
    indices: Box<[i64]>,
}

/// Position of a partially walked reference path.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PathCursor {
    /// The path so far names exactly this occurrence.
    At(InstanceId),
    /// The path so far selected an array component whose element subscripts
    /// have not been supplied yet.
    ///
    /// Flatten spells `plug.pin[k]` as an `Index` node over a `plug.pin` base,
    /// so the array declaration is selected one step before its indices are
    /// known.
    PendingIndices {
        scope: InstanceId,
        declaration: DefId,
    },
}

/// Exact occurrence lookup for one flat model.
pub(crate) struct OccurrenceGraph {
    kinds: FxHashMap<InstanceId, flat::InstanceKind>,
    /// Keep base classes in the order instantiation issued them.
    bodies: FxHashMap<InstanceId, Vec<InstanceId>>,
    /// Each nonempty group is in subscript order, including duplicates.
    members: FxHashMap<(InstanceId, DefId), Vec<Member>>,
}

impl OccurrenceGraph {
    pub(crate) fn build(flat: &flat::Model) -> Self {
        let mut graph = Self {
            kinds: FxHashMap::with_capacity_and_hasher(
                flat.instance_relations.len(),
                Default::default(),
            ),
            bodies: FxHashMap::default(),
            members: FxHashMap::default(),
        };
        for (&instance, relation) in &flat.instance_relations {
            graph.kinds.insert(instance, relation.kind);
            let Some(owner) = relation.owner else {
                continue;
            };
            if relation.kind == flat::InstanceKind::Class {
                graph.bodies.entry(owner).or_default().push(instance);
            }
            if let Some(declaration) = relation.declaration {
                graph
                    .members
                    .entry((owner, declaration))
                    .or_insert_with(|| Vec::with_capacity(1))
                    .push(Member {
                        instance,
                        indices: relation.indices.clone(),
                    });
            }
        }
        for members in graph.members.values_mut() {
            members.sort_unstable_by(|a, b| a.indices.cmp(&b.indices));
        }
        graph
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.kinds.is_empty()
    }

    pub(crate) fn kind(&self, instance_id: InstanceId) -> Option<flat::InstanceKind> {
        self.kinds.get(&instance_id).copied()
    }

    /// The class occurrence whose members a path may select next.
    ///
    /// A component occurrence (`Aggregate`) owns exactly one class-body
    /// occurrence; a class-body occurrence is already the scope. A
    /// materialized leaf has no members.
    fn member_scope(&self, instance_id: InstanceId) -> Option<InstanceId> {
        match self.kind(instance_id)? {
            flat::InstanceKind::Class => Some(instance_id),
            flat::InstanceKind::Aggregate => match self.bodies.get(&instance_id)?.as_slice() {
                [body] => Some(*body),
                _ => None,
            },
            flat::InstanceKind::Materialized => None,
        }
    }

    /// Select the member declared by `declaration` under `cursor`.
    ///
    /// `indices` is the element selection already supplied by the path; an
    /// empty slice means none was, which resolves to the scalar occurrence
    /// when the declaration has one and to a pending array selection when it
    /// does not.
    pub(crate) fn select_member(
        &self,
        cursor: PathCursor,
        declaration: DefId,
        indices: &[i64],
    ) -> Option<PathCursor> {
        // An array component still awaiting its indices has no members: the
        // element has to be chosen before anything inside it can be.
        let PathCursor::At(instance_id) = cursor else {
            return None;
        };
        let scope = self.member_scope(instance_id)?;
        self.select_in_scope(scope, declaration, indices, 0)
    }

    /// Every element occurrence of a pending array selection, in element order.
    ///
    /// Each element of a component array is its own occurrence, so an array
    /// declaration selected without subscripts denotes exactly this ordered
    /// list. That is what makes `arr.member` (MLS §10.5: an array of components
    /// projected on one of their members) expandable without inventing a name:
    /// the elements are already in the model.
    ///
    /// Require a complete rectangular set of occurrences before selecting
    /// any members. A missing cell, duplicate or invalid index leaves the
    /// source projection intact for the normal diagnostic.
    pub(super) fn pending_elements(
        &self,
        cursor: PathCursor,
    ) -> Option<(CheckedExtents, Vec<PathCursor>)> {
        let PathCursor::PendingIndices { scope, declaration } = cursor else {
            return None;
        };
        let elements = self.members.get(&(scope, declaration))?;
        let shape = CheckedExtents::from_dense_indices(
            elements.iter().map(|element| element.indices.as_ref()),
        )?;
        Some((
            shape,
            elements
                .iter()
                .map(|element| PathCursor::At(element.instance))
                .collect(),
        ))
    }

    /// Supply element indices to a pending array selection.
    ///
    /// An empty `indices` leaves the cursor untouched so a path part without
    /// subscripts stays where it is.
    pub(crate) fn apply_indices(&self, cursor: PathCursor, indices: &[i64]) -> Option<PathCursor> {
        if indices.is_empty() {
            return Some(cursor);
        }
        let PathCursor::PendingIndices { scope, declaration } = cursor else {
            // Indexing an already-selected occurrence would mean subscripting
            // a materialized array variable, which names no separate
            // occurrence.
            return None;
        };
        self.select_in_scope(scope, declaration, indices, 0)
    }

    fn select_in_scope(
        &self,
        scope: InstanceId,
        declaration: DefId,
        indices: &[i64],
        depth: u8,
    ) -> Option<PathCursor> {
        if depth > MAX_INHERITED_SCOPE_DEPTH {
            return None;
        }
        let Some(members) = self.members.get(&(scope, declaration)) else {
            // MLS §7.1: an inherited member occurs under the base-class body,
            // so a lookup that found nothing here continues into the classes
            // this scope extends.
            return self
                .bodies
                .get(&scope)?
                .iter()
                .copied()
                .find_map(|base| self.select_in_scope(base, declaration, indices, depth + 1));
        };

        // Equal tuples are adjacent. A second match makes this element
        // ambiguous even when the rest of the array is complete.
        let first = members.partition_point(|member| member.indices.as_ref() < indices);
        let mut exact = members[first..]
            .iter()
            .take_while(|member| member.indices.as_ref() == indices);
        if let Some(member) = exact.next() {
            return exact
                .next()
                .is_none()
                .then_some(PathCursor::At(member.instance));
        }

        // No occurrence carries these indices. With none supplied this is an
        // array declaration whose element the enclosing `Index` node selects;
        // with indices supplied the element is out of range for this model.
        indices
            .is_empty()
            .then_some(PathCursor::PendingIndices { scope, declaration })
    }
}

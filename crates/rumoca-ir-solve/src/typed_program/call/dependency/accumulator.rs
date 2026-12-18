//! Exact dependency union without scanning prior coordinate relations.

use std::collections::BTreeMap;

use indexmap::IndexSet;
use rustc_hash::FxBuildHasher;

use super::{CoordinateRelation, Coordinates, SolveCallDependency};

/// Construction-only state. Whole-input coverage is held as maximal disjoint
/// runs of consecutive input leaves, so a dependency on a block of leaves is
/// one run from the moment it is inserted. A whole-input run absorbs every
/// exact coordinate relation on a leaf it covers. Exact relations keep their
/// first source occurrence order per leaf; consecutive leaves that carry the
/// same ordered relations are emitted as one run per relation, so the
/// relation is stored once per run. The final summary lists runs and
/// relations by ascending first input.
/// Free axes plus guards the exact relations of one input leaf may carry in
/// total before the leaf is stated as a whole-input dependency, which absorbs
/// them and only adds dependencies. Plain point relations carry no terms, so
/// a wide union of them stays exact.
const LEAF_TERM_BUDGET: usize = 2048;

#[derive(Default)]
enum Relations {
    #[default]
    Empty,
    One(CoordinateRelation),
    Many(IndexSet<CoordinateRelation, FxBuildHasher>),
}

impl Relations {
    fn insert(&mut self, relation: &CoordinateRelation) -> bool {
        match self {
            Self::Empty => {
                *self = Self::One(relation.clone());
                true
            }
            Self::One(only) if only == relation => false,
            Self::One(only) => {
                let mut entries = IndexSet::with_capacity_and_hasher(2, FxBuildHasher);
                entries.insert(only.clone());
                entries.insert(relation.clone());
                *self = Self::Many(entries);
                true
            }
            Self::Many(entries) => entries.insert(relation.clone()),
        }
    }

    fn iter(&self) -> impl Iterator<Item = &CoordinateRelation> {
        let (only, entries) = match self {
            Self::Empty => (None, None),
            Self::One(only) => (Some(only), None),
            Self::Many(entries) => (None, Some(entries)),
        };
        only.into_iter().chain(entries.into_iter().flatten())
    }

    fn into_entries(self) -> impl Iterator<Item = CoordinateRelation> {
        let (only, entries) = match self {
            Self::Empty => (None, None),
            Self::One(only) => (Some(only), None),
            Self::Many(entries) => (None, Some(entries)),
        };
        only.into_iter().chain(entries.into_iter().flatten())
    }
}

#[derive(Default)]
struct ExactLeaf {
    coordinates: Relations,
    terms: usize,
}

#[derive(Default)]
pub(super) struct Dependencies {
    /// Run start to exclusive run end; never overlapping, never adjacent.
    whole: BTreeMap<usize, usize>,
    /// Exact relations on leaves that no whole-input run covers.
    exact: BTreeMap<usize, ExactLeaf>,
}

/// Consecutive leaves `start..start + count` carrying the same ordered relations.
struct ExactGroup {
    start: usize,
    count: usize,
    coordinates: Relations,
}

impl ExactGroup {
    fn into_dependencies(self) -> impl Iterator<Item = SolveCallDependency> {
        let (start, end) = (self.start, self.start + self.count);
        self.coordinates
            .into_entries()
            .map(move |coordinates| SolveCallDependency::exact_run(start, end, coordinates))
    }
}

impl Dependencies {
    pub(super) fn insert(&mut self, dependency: SolveCallDependency) {
        if dependency
            .coordinates
            .as_deref()
            .is_some_and(Coordinates::is_empty)
        {
            return;
        }
        let inputs = dependency.inputs();
        match dependency.coordinates {
            None => self.insert_whole(inputs.start, inputs.end),
            Some(coordinates) => self.insert_exact(inputs, coordinates),
        }
    }

    fn insert_exact(&mut self, inputs: std::ops::Range<usize>, coordinates: CoordinateRelation) {
        if self.covers(inputs.clone()) {
            return;
        }
        let terms = coordinates.terms();
        for input in inputs {
            if Self::covered(&self.whole, input) {
                continue;
            }
            let leaf = self.exact.entry(input).or_default();
            if !leaf.coordinates.insert(&coordinates) {
                continue;
            }
            leaf.terms += terms;
            if leaf.terms > LEAF_TERM_BUDGET {
                self.insert_whole(input, input + 1);
            }
        }
    }

    /// Whether whole-input runs already cover every leaf of `inputs`.
    pub(super) fn covers(&self, inputs: std::ops::Range<usize>) -> bool {
        inputs.is_empty()
            || self
                .whole
                .range(..=inputs.start)
                .next_back()
                .is_some_and(|(_, end)| *end >= inputs.end)
    }

    fn covered(whole: &BTreeMap<usize, usize>, input: usize) -> bool {
        whole
            .range(..=input)
            .next_back()
            .is_some_and(|(_, end)| *end > input)
    }

    fn insert_whole(&mut self, mut start: usize, mut end: usize) {
        if let Some((&before, &before_end)) = self.whole.range(..=start).next_back()
            && before_end >= start
        {
            start = before;
            end = end.max(before_end);
        }
        let merged: Vec<usize> = self.whole.range(start..=end).map(|(&key, _)| key).collect();
        for key in merged {
            if let Some(merged_end) = self.whole.remove(&key) {
                end = end.max(merged_end);
            }
        }
        let absorbed: Vec<usize> = self.exact.range(start..end).map(|(&key, _)| key).collect();
        for key in absorbed {
            self.exact.remove(&key);
        }
        self.whole.insert(start, end);
    }

    fn exact_groups(exact: BTreeMap<usize, ExactLeaf>) -> Vec<ExactGroup> {
        let mut groups: Vec<ExactGroup> = Vec::new();
        for (input, ExactLeaf { coordinates, .. }) in exact {
            match groups.last_mut() {
                Some(group)
                    if group.start + group.count == input
                        && group.coordinates.iter().eq(coordinates.iter()) =>
                {
                    group.count += 1;
                }
                _ => groups.push(ExactGroup {
                    start: input,
                    count: 1,
                    coordinates,
                }),
            }
        }
        groups
    }

    pub(super) fn finish(self) -> Vec<SolveCallDependency> {
        let groups = Self::exact_groups(self.exact);
        let mut dependencies = Vec::with_capacity(self.whole.len() + groups.len());
        let mut runs = self.whole.into_iter().peekable();
        let mut exact = groups.into_iter().peekable();
        loop {
            let take_run = match (runs.peek(), exact.peek()) {
                (Some((start, _)), Some(group)) => *start < group.start,
                (Some(_), None) => true,
                (None, Some(_)) => false,
                (None, None) => break,
            };
            if take_run {
                dependencies.extend(
                    runs.next()
                        .map(|(start, end)| SolveCallDependency::whole_run(start, end)),
                );
            } else if let Some(group) = exact.next() {
                dependencies.extend(group.into_dependencies());
            }
        }
        dependencies
    }
}

#[cfg(test)]
mod tests;

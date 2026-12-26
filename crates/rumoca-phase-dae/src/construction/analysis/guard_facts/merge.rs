// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Intersections and unions of path facts. The path maps are sorted by
//! subject. Rejoining two nearby branches should take a single ordered
//! walk and avoid rebuilding all unchanged entries.

use super::{FactSubject, Facts, PathFacts, ValueFact};
use std::sync::Arc;

pub(super) fn conjoin(lhs: PathFacts, rhs: PathFacts) -> PathFacts {
    let (mut lhs, rhs) = (lhs?, rhs?);
    // Guard checks often add no information. Do not unshare the full
    // environment, or copy the assumptions, for those cases.
    for (subject, &fact) in &rhs {
        let existing = lhs.get(subject).copied();
        let merged = existing.map_or(fact, |old| old.meet(fact));
        if merged.is_empty() {
            return None;
        }
        if existing != Some(merged) {
            lhs.insert(subject.clone(), merged);
        }
    }
    Some(lhs)
}

/// Match keys in order. A tiny left side can skip large gaps by lookup.
fn lookup(right: &Facts, count: usize) -> impl FnMut(&FactSubject) -> Option<ValueFact> + '_ {
    let mut cursor = right.iter().peekable();
    let sparse = right.len() / 8 > count;
    move |subject| {
        if sparse {
            return right.get(subject).copied();
        }
        while cursor.peek().is_some_and(|(key, _)| *key < subject) {
            cursor.next();
        }
        cursor.next_if(|(key, _)| *key == subject).map(|(_, v)| *v)
    }
}

/// What holds on either path is a fact both prove, widened to cover both.
/// The left operand remains first, including for ties of floating endpoints.
pub(super) fn disjoin(left: PathFacts, right: PathFacts) -> PathFacts {
    let (mut left, right) = match (left, right) {
        (Some(a), Some(b)) => (a, b),
        (a, b) => return a.or(b),
    };
    if left.is_empty() {
        return Some(left);
    }
    if right.is_empty() {
        return Some(right);
    }
    if Arc::get_mut(&mut left.0).is_none() {
        let mut find = lookup(&right, left.len());
        if left
            .iter()
            .all(|(key, &old)| find(key).and_then(|rhs| old.hull(rhs)) == Some(old))
        {
            return Some(left);
        }
    }
    let mut find = lookup(&right, left.len());
    left.retain(|key, old| {
        let Some(joined) = find(key).and_then(|rhs| old.hull(rhs)) else {
            return false;
        };
        *old = joined;
        true
    });
    Some(left)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::construction::analysis::guard_facts::{IntegerInterval, VarName};

    fn facts(n: usize, offset: usize) -> Facts {
        (0..n)
            .filter(|i| (i + offset) % 3 != 1)
            .map(|i| {
                let key = FactSubject::scalar(VarName::new(format!("v{i:04}")));
                (
                    key,
                    ValueFact::Integer(IntegerInterval::finite(offset as i64, 10)),
                )
            })
            .collect()
    }

    #[test]
    fn sparse_and_dense_meets_and_joins_match_lookup_semantics() {
        for m in [0, 1, 8, 127] {
            for n in [0, 1, 8, 127] {
                let a = facts(m, 0);
                let b = facts(n, 1);
                let join: Facts = a
                    .iter()
                    .filter_map(|(s, v)| Some((s.clone(), v.hull(*b.get(s)?)?)))
                    .collect();
                let mut meet = a.clone();
                for (s, &v) in &b {
                    let x = meet.get(s).copied().map_or(v, |f| f.meet(v));
                    meet.insert(s.clone(), x);
                }
                assert_eq!(conjoin(Some(a.clone()), Some(b.clone())), Some(meet));
                assert_eq!(
                    disjoin(Some(a.clone()), Some(b.clone())),
                    Some(join.clone())
                );
                assert_eq!(disjoin(Some(a), Some(b)), Some(join));
            }
        }
    }

    #[test]
    fn stronger_superset_keeps_the_shared_join_and_meet() {
        let few = facts(7, 0);
        let many = facts(24, 0);
        let union = disjoin(Some(few.clone()), Some(many.clone())).unwrap();
        let intersection = conjoin(Some(many.clone()), Some(few.clone())).unwrap();
        assert!(Arc::ptr_eq(&few.0, &union.0));
        assert!(Arc::ptr_eq(&many.0, &intersection.0));
    }
}

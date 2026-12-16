//! Range check for a whole run of unit-stride vector accesses.
//! The transition only reads inputs, computes pure values, and publishes
//! private carries. All possible failures are subscript failures with the
//! same status or increments guarded by those very accesses.
use std::collections::{BTreeMap, BTreeSet};

use super::{
    Binary, Op, Predicate, Register, Serialize, SolveIntegerDomain, SolveScalarType,
    SolveStorageClass, SolveValueKind,
};

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct CursorSpan {
    cursor: usize,
    checks: Vec<Check>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct Check {
    carry: usize,
    extent: u32,
}

impl Predicate<'_> {
    pub(super) fn span(&self, cursor: usize) -> Option<CursorSpan> {
        let mut extents = BTreeMap::<usize, u32>::new();
        let mut increments = BTreeSet::new();
        for (i, issued) in self.body.operations().iter().enumerate() {
            match issued.operation() {
                Op::Load { slot, .. } if self.input(*slot).is_some() => {}
                Op::Store { slot, .. }
                    if self.body.slots()[slot.index()].storage() == SolveStorageClass::Output => {}
                Op::AssignedState {
                    operation: crate::SolveAssignedStateOperation::Input { .. },
                } => {}
                Op::ProjectElementDynamic {
                    aggregate, indices, ..
                }
                | Op::UpdateElement {
                    aggregate, indices, ..
                } => {
                    let (carry, extent) = self.vector_access(*aggregate, indices)?;
                    extents
                        .entry(carry)
                        .and_modify(|n| *n = (*n).min(extent))
                        .or_insert(extent);
                }
                Op::Binary { destination, .. } if self.integer(*destination) => {
                    increments.insert(self.increment(*destination)?);
                }
                Op::Constant { .. } => {}
                Op::Binary { destination, .. }
                    if matches!(
                        self.body.register_types()[destination.index()].element_type(),
                        SolveScalarType::Real { .. }
                    ) && self.body.is_prunable(i) => {}
                _ => return None,
            }
        }
        if !extents.contains_key(&cursor) || !increments.iter().eq(extents.keys()) {
            return None;
        }
        let checks = extents
            .into_iter()
            .map(|(carry, extent)| Check { carry, extent })
            .collect();
        Some(CursorSpan { cursor, checks })
    }

    fn vector_access(&self, aggregate: Register, indices: &[Register]) -> Option<(usize, u32)> {
        let [index] = indices else { return None };
        let [extent] = self.body.register_types()[aggregate.index()].dimensions() else {
            return None;
        };
        Some((self.loaded_input(*index)?, *extent))
    }

    fn integer(&self, r: Register) -> bool {
        self.body.register_types()[r.index()].element_type()
            == SolveScalarType::Integer(SolveIntegerDomain::FULL)
    }

    // Every subscript must be the unmodified incoming carry, with exactly
    // one write of that same carry plus one to its corresponding output.
    fn increment(&self, result: Register) -> Option<usize> {
        let Op::Binary {
            operator: Binary::Add,
            lhs,
            rhs,
            ..
        } = self.definition(result)?
        else {
            return None;
        };
        if self.literal(*rhs)? != SolveValueKind::Integer(1) {
            return None;
        }
        let carry = self.loaded_input(*lhs)?;
        if carry >= self.first {
            return None;
        }
        let slot = self
            .body
            .slots()
            .iter()
            .filter(|s| s.storage() == SolveStorageClass::Output)
            .nth(carry)?
            .id();
        let mut writes = self
            .body
            .operations()
            .iter()
            .filter_map(|op| match op.operation() {
                Op::Store {
                    slot: target,
                    source,
                } if *target == slot => Some(*source),
                _ => None,
            });
        (writes.next()? == result && writes.next().is_none()).then_some(carry)
    }
}

//! Skip already covered spans of an immutable, ordered parameter inventory.
use super::{Arc, Dependency, HashMap, MAX_PARAMETERS, MAX_WORDS, OrderedDependencies};
use std::collections::hash_map::Entry;
use std::mem::{size_of, size_of_val};

const BLOCK: usize = 128;
const MAX_BYTES: usize = 64 * 1024 * 1024;

#[derive(Debug, Default)]
pub(in crate::projection) struct ReplayPlans {
    plans: HashMap<*const Dependency, Plan>,
    bytes: usize,
}

#[derive(Debug)]
struct Plan {
    // Ownership prevents reuse of the address while the plan is indexed.
    source: Arc<[Dependency]>,
    masks: Box<[Mask]>,
    ends: Box<[usize]>,
}

#[derive(Debug)]
struct Mask {
    parameter: u8,
    mode: u8,
    word: u16,
    bits: u64,
}

impl Mask {
    fn covered(&self, seen: &OrderedDependencies) -> bool {
        seen.scalars
            .get(usize::from(self.parameter))
            .is_some_and(|slots| {
                slots[usize::from(self.mode)].covers(usize::from(self.word), self.bits)
            })
    }
}

impl Plan {
    fn new(source: &Arc<[Dependency]>) -> Self {
        let mut masks = Vec::new();
        let mut ends = Vec::new();
        for block in source.chunks(BLOCK) {
            let first = masks.len();
            if !summarize(block, &mut masks) {
                // Unindexable, sparse or fragmented blocks always walk as written.
                masks.truncate(first);
            }
            ends.push(masks.len());
        }
        Self {
            source: Arc::clone(source),
            masks: masks.into(),
            ends: ends.into(),
        }
    }

    fn replay(&self, seen: &mut OrderedDependencies) {
        let mut begin = 0;
        for (block, &end) in self.source.chunks(BLOCK).zip(&self.ends) {
            let masks = &self.masks[begin..end];
            begin = end;
            if !masks.is_empty() && masks.iter().all(|mask| mask.covered(seen)) {
                continue;
            }
            for value in block {
                seen.insert(value);
            }
        }
    }
}

fn summarize(block: &[Dependency], masks: &mut Vec<Mask>) -> bool {
    let start = masks.len();
    for value in block {
        let Dependency::Scalar {
            activation,
            parameter,
            scalar,
        } = *value
        else {
            return false;
        };
        if parameter as usize >= MAX_PARAMETERS || scalar / 64 >= MAX_WORDS {
            return false;
        }
        let key = (
            parameter as u8,
            activation.index() as u8,
            (scalar / 64) as u16,
        );
        let bit = 1_u64 << (scalar % 64);
        if let Some(mask) = masks[start..]
            .iter_mut()
            .find(|m| (m.parameter, m.mode, m.word) == key)
        {
            mask.bits |= bit;
        } else if masks.len() - start >= BLOCK / 8 {
            return false;
        } else {
            masks.push(Mask {
                parameter: key.0,
                mode: key.1,
                word: key.2,
                bits: bit,
            });
        }
    }
    true
}

impl ReplayPlans {
    /// Only index immutable dependencies retained by the projection cache
    /// itself. All other fragments can be discarded when their walk ends.
    /// Count the auxiliary masks and offsets, not the original DAE reads.
    pub(in crate::projection) fn index_published(&mut self, source: &Arc<[Dependency]>) {
        const ENTRY_BYTES: usize = 2 * (size_of::<Plan>() + size_of::<*const Dependency>() + 1);
        let available = MAX_BYTES - self.bytes;
        if source.len() < BLOCK
            || source.len().div_ceil(BLOCK) * size_of::<usize>() + ENTRY_BYTES > available
        {
            return;
        }
        let Entry::Vacant(slot) = self.plans.entry(source.as_ptr()) else {
            return;
        };
        let plan = Plan::new(source);
        let charge =
            ENTRY_BYTES + size_of_val(plan.masks.as_ref()) + size_of_val(plan.ends.as_ref());
        if !plan.masks.is_empty() && charge <= available {
            self.bytes += charge;
            slot.insert(plan);
        }
    }

    pub(super) fn replay(
        &self,
        source: &Arc<[Dependency]>,
        seen: &mut OrderedDependencies,
    ) -> bool {
        if source.len() < BLOCK {
            return false;
        }
        let Some(plan) = self.plans.get(&source.as_ptr()) else {
            return false;
        };
        plan.replay(seen);
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::projection::{
        Activation::{Conditional, Guaranteed},
        FieldPath,
    };

    fn scalar(i: usize) -> Dependency {
        Dependency::Scalar {
            activation: if i.is_multiple_of(2) {
                Guaranteed
            } else {
                Conditional
            },
            parameter: ((i / 2) % 3) as u32,
            scalar: i / 6,
        }
    }

    fn reference(order: impl Iterator<Item = Dependency>) -> Vec<Dependency> {
        let mut expected = Vec::new();
        for value in order {
            if !expected.contains(&value) {
                expected.push(value);
            }
        }
        expected
    }

    #[test]
    fn replay_skips_only_complete_blocks_in_this_capture() {
        let mut source = (0..BLOCK * 7 + 9).map(scalar).collect::<Vec<_>>();
        source[4 * BLOCK] = Dependency::RecordField {
            activation: Guaranteed,
            parameter: 0,
            scalar: 1,
            field: FieldPath::Field(3),
        };
        source[5 * BLOCK] = Dependency::Scalar {
            activation: Conditional,
            parameter: 0,
            scalar: usize::MAX,
        };
        for i in 0..BLOCK {
            source[6 * BLOCK + i] = scalar(384 * i);
        }
        let source: Arc<[_]> = source.into();
        let mut plans = ReplayPlans::default();
        plans.index_published(&source);
        for skip in [0, 1, 2, 65, 127, 128, 129, 383, 768] {
            let mut actual = OrderedDependencies::default();
            let initial = source
                .iter()
                .enumerate()
                .rev()
                .take(750)
                .filter(|(i, _)| *i != skip)
                .map(|(_, value)| value);
            let expected = reference(initial.clone().chain(source.iter()).cloned());
            for value in initial {
                actual.insert(value);
            }
            let plan = Plan::new(&source);
            let full = &plan.masks[plan.ends[1]..plan.ends[2]];
            assert!(!full.is_empty());
            assert_eq!(full.iter().all(|mask| mask.covered(&actual)), skip != 383);
            actual.insert_completed(&source, &plans);
            assert_eq!(actual.into_values(), expected);
        }
        assert_eq!(plans.plans.len(), 1);
    }

    #[test]
    fn only_published_inventories_pay_for_the_index_once() {
        let values: Arc<[_]> = (0..BLOCK * 64).map(scalar).collect();
        let mut plans = ReplayPlans::default();
        let mut first = OrderedDependencies::default();
        first.insert_completed(&values, &plans);
        assert_eq!(first.into_values(), &*values);
        assert_eq!(plans.bytes, 0);
        plans.index_published(&values);
        let charge = plans.bytes;
        assert!(charge > 0 && charge < size_of_val(&*values) / 8);
        plans.index_published(&Arc::clone(&values));
        assert_eq!(plans.bytes, charge);
        let mut next = OrderedDependencies::default();
        next.insert_completed(&values, &plans);
        assert_eq!(next.into_values(), &*values);
    }

    #[test]
    fn exhausted_cache_still_visits_every_dependency() {
        let source: Arc<[_]> = (0..BLOCK).map(scalar).collect();
        let mut plans = ReplayPlans {
            bytes: MAX_BYTES,
            ..Default::default()
        };
        plans.index_published(&source);
        let mut capture = OrderedDependencies::default();
        capture.insert_completed(&source, &plans);
        assert!(plans.plans.is_empty());
        assert_eq!(capture.into_values(), &*source);
    }
}

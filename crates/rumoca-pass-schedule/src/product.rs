// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Best compatible implementation of two successive stages within one
//! exchange layout. The caller certifies compatibility of the whole product
//! and excludes previously evaluated pairs. No execution is reordered.

use std::{cmp::Reverse, collections::BinaryHeap};

/// Return indices and summed cost of the cheapest remaining pair. Cost ties
/// break in input order. The two independent minima give the first pair
/// in linear time. Only when it is excluded do we merge sorted rows of
/// the implicit cost matrix. Each row has at most one live entry. We visit
/// at most one more pair than the number excluded. Both costs must use
/// a common unit. A wider sum preserves ordering.
pub fn minimum_pair(
    left: &[u64],
    right: &[u64],
    mut excluded: impl FnMut(usize, usize) -> bool,
) -> Option<(usize, usize, u128)> {
    let (first_i, &a) = left.iter().enumerate().min_by_key(|&(_, x)| x)?;
    let (first_j, &b) = right.iter().enumerate().min_by_key(|&(_, x)| x)?;
    if !excluded(first_i, first_j) {
        return Some((first_i, first_j, u128::from(a) + u128::from(b)));
    }
    let mut order = (0..right.len()).collect::<Vec<_>>();
    order.sort_unstable_by_key(|&j| (right[j], j));
    let entry = |i: usize, k: usize| {
        let j = order[k];
        Reverse((u128::from(left[i]) + u128::from(right[j]), i, j, k))
    };
    let mut heap = (0..left.len())
        .filter_map(|i| {
            let k = usize::from(i == first_i);
            (k < order.len()).then(|| entry(i, k))
        })
        .collect::<BinaryHeap<_>>();
    while let Some(Reverse((cost, i, j, k))) = heap.pop() {
        if !excluded(i, j) {
            return Some((i, j, cost));
        }
        if k + 1 < order.len() {
            heap.push(entry(i, k + 1));
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::minimum_pair;

    #[test]
    fn matches_full_enumeration_for_every_exclusion_set() {
        let left = [u64::MAX, 3, 3];
        let right = [7, u64::MAX, 0, 0];
        for mask in 0..1_u32 << (left.len() * right.len()) {
            let skip = |i: usize, j: usize| mask & (1 << (i * right.len() + j)) != 0;
            let expected = (0..left.len() * right.len())
                .map(|index| (index / right.len(), index % right.len()))
                .filter(|&(i, j)| !skip(i, j))
                .map(|(i, j)| (u128::from(left[i]) + u128::from(right[j]), i, j))
                .min();
            let mut visits = 0;
            let mut visited = 0;
            let best = minimum_pair(&left, &right, |i, j| {
                visits += 1;
                let bit = 1 << (i * right.len() + j);
                assert_eq!(visited & bit, 0);
                visited |= bit;
                skip(i, j)
            });
            assert_eq!(best, expected.map(|(cost, i, j)| (i, j, cost)));
            assert!(visits <= 1 + mask.count_ones());
        }
        assert_eq!(minimum_pair(&[1], &[2], |_, _| true), None);
        assert_eq!(minimum_pair(&[1, 2], &[3], |i, _| i == 0), Some((1, 0, 5)));
        assert_eq!(minimum_pair(&[], &right, |_, _| false), None);
        assert_eq!(minimum_pair(&left, &[], |_, _| false), None);
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Integer summaries shared by the cost curves. Half units round upward.

pub(crate) fn median(values: &mut [u64]) -> u64 {
    values.sort_unstable();
    let lower = values[(values.len() - 1) / 2];
    lower + (values[values.len() / 2] - lower).div_ceil(2)
}

pub(crate) fn interpolate(a: (usize, u64), b: (usize, u64), x: usize) -> u64 {
    debug_assert!(a.0 <= x && x <= b.0 && a.0 < b.0);
    let width = (b.0 - a.0) as u128;
    let left = u128::from(a.1) * (b.0 - x) as u128;
    let right = u128::from(b.1) * (x - a.0) as u128;
    ((left + right + width / 2) / width) as u64
}

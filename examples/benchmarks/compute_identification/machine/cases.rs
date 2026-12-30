// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Hold out entire footprint sizes, including every layout and repetition.

#[path = "sizes.rs"]
mod sizes;
use sizes::sizes;
pub(crate) use sizes::{Split, mix, split};

pub(crate) fn walks(workers: usize) -> Vec<usize> {
    let mut cells = sizes(10, 27);
    cells.retain(|n| n * workers <= (384 << 20));
    mix(&mut cells, 117);
    cells
}

pub(crate) fn transfers() -> Vec<usize> {
    let mut bytes = sizes(3, 26);
    mix(&mut bytes, 317);
    bytes
}

pub(crate) fn maps() -> Vec<(usize, usize)> {
    let mut cells = Vec::new();
    for points in sizes(0, 19) {
        for depth in [1, 4, 8, 16, 32, 64, 128] {
            cells.push((points, depth));
        }
    }
    mix(&mut cells, 0x13d7);
    cells
}

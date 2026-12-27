// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Shared design for collection and replay. Every launch belongs to exactly one cell.

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct Work {
    pub(crate) groups: u32,
    pub(crate) points: u32,
    pub(crate) depth: u32,
}

impl Work {
    pub(crate) fn items(self) -> usize {
        (self.groups * self.points) as usize
    }
    pub(crate) fn copies(self) -> usize {
        if self.items() < 4096 { 32 } else { 8 }
    }
}

pub(crate) fn suite() -> Vec<Work> {
    let mut cases = Vec::new();
    for groups in [1, 7, 64, 257, 1024, 4096, 8192] {
        for points in [1, 8, 24, 31, 32, 35, 64, 96, 129, 256] {
            for depth in [1, 8, 32, 128] {
                cases.push(Work {
                    groups,
                    points,
                    depth,
                });
            }
        }
    }
    // Deterministically mix small and large grids to spread any clock drift.
    let mut state = 51_u64;
    for i in (1..cases.len()).rev() {
        state = state.wrapping_mul(6364136223846793005).wrapping_add(1);
        cases.swap(i, (state >> 32) as usize % (i + 1));
    }
    cases
}

pub(crate) const SHAPES: &[(u32, u32)] = &[
    (1, 128),
    (4, 128),
    (8, 128),
    (16, 128),
    (32, 32),
    (32, 64),
    (32, 128),
    (32, 256),
    (64, 128),
    (128, 128),
    (256, 256),
];

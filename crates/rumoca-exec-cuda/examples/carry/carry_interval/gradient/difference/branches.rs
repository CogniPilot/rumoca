// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Interpret the accepted constraints saved by the checkpoint kernel. A
//! nonzero residual mask selects load-bearing rows. These predicates alone
//! cannot determine the tangential velocity of a material point.
use super::{N, TAGS, Trial};

const PAIR: u32 = 0xffff;
const PYRAMID: u32 = 1 << 19;
const SELECTED: u32 = (PYRAMID << 1) - 1;

/// If several things change over the interval, report the most structural
/// difference. Edges preserves the witnesses and which contacts carry load.
/// Iterations describes the solve, not a physical transition.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Change {
    #[default]
    Same,
    Iterations,
    Edges,
    Load,
    Limit,
    Drive,
    Witness,
    PairOrOrder,
    ContactCount,
}

fn contact(a: u32, b: u32) -> Change {
    if a == b {
        Change::Same
    } else if a & PAIR != b & PAIR {
        Change::PairOrOrder
    } else if a & SELECTED != b & SELECTED {
        Change::Witness
    } else if a & !SELECTED == 0 || b & !SELECTED == 0 {
        Change::Load
    } else {
        Change::Edges
    }
}

#[derive(Clone, Copy)]
pub(super) struct Predicates {
    pub(super) tags: [u32; TAGS],
    pub(super) drive: [u32; 3],
    pub(super) iterations: usize,
    pub(super) contacts: usize,
}

fn tick(a: &Predicates, b: &Predicates) -> Change {
    if a.contacts != b.contacts {
        return Change::ContactCount;
    }
    let mode = if a.drive[2] != b.drive[2] {
        Change::Drive
    } else if a.tags[..2] != b.tags[..2] || a.drive[..2] != b.drive[..2] {
        Change::Limit
    } else if a.iterations != b.iterations {
        Change::Iterations
    } else {
        Change::Same
    };
    a.tags[2..]
        .iter()
        .zip(&b.tags[2..])
        .fold(mode, |change, (&x, &y)| change.max(contact(x, y)))
}

impl Trial {
    pub(super) fn change(&self, other: &Self, row: usize) -> Change {
        self.active[row..]
            .iter()
            .step_by(N)
            .zip(other.active[row..].iter().step_by(N))
            .map(|(a, b)| tick(a, b))
            .max()
            .expect("at least one physics tick")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_different_pyramid_edge_does_not_imply_a_lost_contact() {
        let id = PYRAMID | (7 << 16) | 0x1203;
        let loaded = id | (5 << 20);
        assert_eq!(contact(loaded, loaded), Change::Same);
        assert_eq!(contact(loaded, id | (1 << 20)), Change::Edges);
        assert_eq!(contact(loaded, id), Change::Load);
        assert_eq!(contact(loaded, loaded ^ (1 << 16)), Change::Witness);
        assert_eq!(contact(loaded, 0), Change::PairOrOrder);
    }

    #[test]
    fn a_limit_or_another_witness_excludes_an_edge_only_comparison() {
        let mut a = Predicates {
            tags: [0; TAGS],
            drive: [0; 3],
            iterations: 2,
            contacts: 1,
        };
        a.tags[0] = 1;
        a.tags[2] = PYRAMID | 4 | (3 << 20);
        let mut b = a;
        b.iterations += 1;
        assert_eq!(tick(&a, &b), Change::Iterations);
        b.tags[2] ^= 1 << 20;
        assert_eq!(tick(&a, &b), Change::Edges);
        b.drive[0] = 1;
        assert_eq!(tick(&a, &b), Change::Limit);
        b.drive[2] = 1;
        assert_eq!(tick(&a, &b), Change::Drive);
        b.tags[2] += 1;
        assert_eq!(tick(&a, &b), Change::PairOrOrder);
        b.contacts += 1;
        assert_eq!(tick(&a, &b), Change::ContactCount);
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Size the deterministic record arrays independently of the physics row limits.

use crate::{Result, WORLDS};
use std::{fmt, fs, path::Path};

#[derive(Debug)]
pub(crate) struct Overflow(pub(crate) &'static str);

impl fmt::Display for Overflow {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} exceeded its scatter capacity", self.0)
    }
}

impl std::error::Error for Overflow {}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct Capacities(Option<[u32; 3]>);

impl Capacities {
    pub(crate) fn read(trace: &Path) -> Result<Self> {
        let path = trace.join("scatter_capacity.bin");
        if !path.try_exists()? {
            return Ok(Self::default());
        }
        if !trace.join("standalone_rollout").is_file() {
            return Err("compact scatter requires standalone rollout".into());
        }
        let bytes: [u8; 12] = fs::read(path)?
            .try_into()
            .map_err(|_| "expected three scatter capacities")?;
        let counts = bytes.as_chunks::<4>().0;
        let counts = [counts[0], counts[1], counts[2]].map(u32::from_le_bytes);
        if counts.contains(&0) {
            return Err("scatter capacity must be positive".into());
        }
        Ok(Self(Some(counts)))
    }

    fn records(self, index: usize, full: usize) -> usize {
        self.0.map_or(full, |limits| {
            (limits[index] as usize)
                .saturating_mul(WORLDS as usize)
                .min(full)
        })
    }

    pub(crate) fn hessian(self, full: usize) -> usize {
        self.records(0, full)
    }
    pub(crate) fn delta(self, full: usize) -> usize {
        self.records(1, full)
    }
    pub(crate) fn transpose(self, full: usize) -> usize {
        self.records(2, full)
    }

    pub(crate) fn run(self, mut replay: impl FnMut(Self) -> Result<()>) -> Result<()> {
        if let Some(counts) = self.0 {
            println!("Requested per-world scatter records [Hessian, delta, transpose] {counts:?}");
        }
        match replay(self) {
            // A fresh context restores every state, policy, counter and graph.
            // The rejected attempt never supplies timings to the comparison.
            Err(err) if self.0.is_some() && err.is::<Overflow>() => {
                eprintln!("{err}, replaying at full scatter capacity");
                replay(Self::default())
            }
            result => result,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn budgets_pool_across_worlds_and_never_expand_storage() {
        let limits = Capacities(Some([1, 2, u32::MAX]));
        assert_eq!(limits.hessian(500), (WORLDS as usize).min(500));
        assert_eq!(limits.delta(500), (2 * WORLDS as usize).min(500));
        assert_eq!(limits.transpose(500), 500);
        assert_eq!(Capacities::default().delta(500), 500);
    }

    #[test]
    fn only_retry_capacity_faults_once() {
        let limits = Capacities(Some([1; 3]));
        let mut attempts = vec![];
        let result = limits.run(|capacity| {
            attempts.push(capacity);
            Err(Overflow("test").into())
        });
        assert!(result.unwrap_err().is::<Overflow>());
        assert_eq!(attempts, [limits, Capacities::default()]);
        limits
            .run(|capacity| {
                assert_eq!(capacity, limits);
                Err("unrelated failure".into())
            })
            .unwrap_err();
    }
}

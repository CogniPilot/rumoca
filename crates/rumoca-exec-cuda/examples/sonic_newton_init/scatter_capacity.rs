// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Size the deterministic record arrays independently of the physics row limits.

use crate::{
    Arg, Result, Source, hessian::scatter::Scatter, iteration::Kernel, world_count, worlds,
};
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

impl Source<'_> {
    pub(crate) fn peak_probe(
        &self,
        hessian: &Scatter,
        transpose: &Scatter,
        phase: u32,
    ) -> Result<Option<Kernel>> {
        let Some(peaks) = self.peaks else {
            return Ok(None);
        };
        let module = self
            .device
            .load_cubin(&self.root.join("gradient_scatter.cubin"))?;
        Kernel::bind(
            self,
            module,
            "sonic_newton_scatter_peaks",
            ([1; 3], [1; 3], 0),
            vec![
                Arg::Address(peaks),
                Arg::Address(hessian.producer()[2]),
                Arg::Address(transpose.producer()[2]),
                Arg::Unsigned(phase),
            ],
            &[],
        )
        .map(Some)
    }

    pub(crate) fn save_peaks(&self) -> Result<()> {
        let Some(address) = self.peaks else {
            return Ok(());
        };
        let mut bytes = [[0; 4]; 3];
        self.device
            .copy_bytes_d2h(bytes.as_flattened_mut(), address)?;
        let peaks = bytes.map(u32::from_le_bytes);
        println!("Measured peak scatter records [Hessian, delta, transpose] {peaks:?}");
        self.capacities.fitted(peaks)?;
        fs::write(self.root.join("scatter_peaks.bin"), bytes.as_flattened())?;
        Ok(())
    }
}

fn read_counts(path: &Path) -> Result<[u32; 3]> {
    let bytes: [u8; 12] = fs::read(path)?
        .try_into()
        .map_err(|_| "expected three scatter counts")?;
    let words = bytes.as_chunks::<4>().0;
    Ok([words[0], words[1], words[2]].map(u32::from_le_bytes))
}

impl Capacities {
    pub(crate) fn read(trace: &Path) -> Result<Self> {
        let path = trace.join("scatter_capacity.bin");
        if !path.try_exists()? {
            return Ok(Self::default());
        }
        if !trace.join("standalone_rollout").is_file() {
            return Err("compact scatter requires standalone rollout".into());
        }
        let counts = read_counts(&path)?;
        if counts.contains(&0) {
            return Err("scatter capacity must be positive".into());
        }
        Ok(Self(Some(counts)))
    }

    fn records(self, index: usize, full: usize) -> usize {
        self.0.map_or(full, |limits| {
            (limits[index] as usize)
                .saturating_mul(world_count())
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

    fn fitted(self, peaks: [u32; 3]) -> Result<Self> {
        let budgets = self
            .0
            .ok_or("calibration requires explicit scatter budgets")?;
        let counts = peaks.map(|count| count.div_ceil(worlds()).max(1));
        if counts.iter().zip(budgets).any(|(&n, limit)| n > limit) {
            return Err(Overflow("scatter calibration").into());
        }
        Ok(Self(Some(counts)))
    }

    pub(crate) fn run_fitted(
        self,
        trace: &Path,
        replay: impl FnMut(Self) -> Result<()>,
    ) -> Result<()> {
        self.run_with_peaks(read_counts(&trace.join("scatter_peaks.bin"))?, replay)
    }

    fn run_with_peaks(
        self,
        peaks: [u32; 3],
        mut replay: impl FnMut(Self) -> Result<()>,
    ) -> Result<()> {
        let fitted = self.fitted(peaks)?;
        let counts = fitted.0.ok_or("calibration produced no scatter limits")?;
        println!("Fitted per-world scatter records {counts:?}");
        // Only retry with the allocation verified by this calibration. Full
        // solver capacities can exceed device memory at larger batch sizes.
        match replay(fitted) {
            Err(err) if fitted != self && err.is::<Overflow>() => {
                eprintln!("{err}, retrying with calibration budgets");
                replay(self)
            }
            result => result,
        }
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
        assert_eq!(limits.hessian(500), world_count().min(500));
        assert_eq!(limits.delta(500), (2 * world_count()).min(500));
        assert_eq!(limits.transpose(500), 500);
        assert_eq!(Capacities::default().delta(500), 500);
    }

    #[test]
    fn fit_uses_pooled_peaks_and_keeps_empty_scatters_live() {
        let limits = Capacities(Some([4, 4, 4]));
        assert_eq!(
            limits.fitted([0, worlds(), worlds() + 1]).unwrap(),
            Capacities(Some([1, 1, 2]))
        );
        assert!(limits.fitted([4 * worlds() + 1, 0, 0]).is_err());
    }

    #[test]
    fn fitting_retries_with_verified_budgets_only() {
        let limits = Capacities(Some([4; 3]));
        let fitted = Capacities(Some([2; 3]));
        let mut attempts = Vec::new();
        limits
            .run_with_peaks([2 * worlds(); 3], |capacity| {
                attempts.push(capacity);
                if capacity == fitted {
                    return Err(Overflow("test").into());
                }
                Ok(())
            })
            .unwrap();
        assert_eq!(attempts, [fitted, limits]);
        let mut attempts = 0;
        limits
            .run_with_peaks([4 * worlds(); 3], |_| {
                attempts += 1;
                Err(Overflow("test").into())
            })
            .unwrap_err();
        assert_eq!(attempts, 1);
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

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Deterministic inputs and timing checks for the two hosted policy comparisons.

use anyhow::{Result, ensure};
use std::{fs, path::Path};

const SAMPLES: usize = 24;
const ACTIONS: usize = 29;
const FEATURES: usize = 32;
const DECISIONS: usize = SAMPLES / 4;

fn policy_draws(live: usize) -> (Vec<[u8; 8]>, Vec<[u8; 8]>) {
    let mut state = 1234567_u32;
    let mut uniform = || {
        state = state.wrapping_mul(1664525).wrapping_add(1013904223);
        (f64::from(state) + 0.5) / 4294967296.0
    };
    let mut weights: Vec<_> = (0..ACTIONS * FEATURES)
        .map(|_| ((2.0 * uniform() - 1.0) * 0.01).to_le_bytes())
        .collect();
    // Pre-sample the same Gaussian perturbations for both engines, outside timing.
    let mut noise: Vec<_> = (0..DECISIONS * SAMPLES * ACTIONS)
        .map(|_| {
            let radius = (-2.0 * uniform().ln()).sqrt();
            (0.05 * radius * (std::f64::consts::TAU * uniform()).cos()).to_le_bytes()
        })
        .collect();
    // The generated learner has a fixed action stride. Inactive rows have
    // zero mean and noise, so their likelihood ratio is one and gradient zero.
    weights[live * FEATURES..].fill([0; 8]);
    for row in noise.chunks_exact_mut(ACTIONS) {
        row[live..].fill([0; 8]);
    }
    (weights, noise)
}

pub(crate) fn stage_policy_draws(output: &Path, live: usize) -> Result<()> {
    ensure!((1..=ACTIONS).contains(&live), "invalid policy action width");
    let (weights, noise) = policy_draws(live);
    fs::write(output.join("policy_weights.bin"), weights.as_flattened())?;
    fs::write(output.join("policy_noise.bin"), noise.as_flattened())?;
    Ok(())
}

pub(crate) fn median_ns(bytes: &[u8], samples: u32) -> Result<f64> {
    let (words, rest) = bytes.as_chunks::<8>();
    ensure!(
        samples > 0 && words.len() == samples as usize && rest.is_empty(),
        "wrong timing count"
    );
    let mut values: Vec<_> = words.iter().copied().map(u64::from_le_bytes).collect();
    values.sort_unstable();
    ensure!(values[0] > 0, "empty timing interval");
    Ok((values[(values.len() - 1) / 2] as f64 + values[values.len() / 2] as f64) / 2.0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inactive_policy_rows_are_inert() {
        let (weights, noise) = policy_draws(15);
        let (all_weights, all_noise) = policy_draws(29);
        assert_eq!(&weights[..15 * FEATURES], &all_weights[..15 * FEATURES]);
        assert!(weights[15 * FEATURES..].iter().all(|x| *x == [0; 8]));
        for (row, full) in noise
            .chunks_exact(ACTIONS)
            .zip(all_noise.chunks_exact(ACTIONS))
        {
            assert_eq!(&row[..15], &full[..15]);
            assert!(row[15..].iter().all(|x| *x == [0; 8]));
        }
    }

    #[test]
    fn median_checks_count_and_rejects_partial_or_zero_samples() {
        let ns = [90_u64, 5, 12, 2].map(u64::to_le_bytes);
        let bytes = ns.as_flattened();
        assert_eq!(median_ns(bytes, 4).unwrap(), 8.5);
        assert_eq!(median_ns(&bytes[..24], 3).unwrap(), 12.0);
        assert!(median_ns(&bytes[..25], 3).is_err());
        assert!(median_ns(bytes, 3).is_err());
        assert!(median_ns(&[0; 8], 1).is_err());
        assert!(median_ns(&[], 0).is_err());
    }
}

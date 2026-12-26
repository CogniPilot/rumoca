// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Deterministic inputs and timing checks for the two hosted policy comparisons.

use anyhow::{Result, ensure};
use std::{fs, path::Path};

pub(super) const DEFAULT_WORLDS: usize = 24;
const ACTIONS: usize = 29;
const FEATURES: usize = 32;
const DECISIONS: usize = 6;

fn policy_draws(
    live: usize,
    worlds: usize,
    decisions: usize,
) -> (Vec<[u8; 8]>, impl FnMut() -> Vec<[u8; 8]>) {
    let mut state = 1234567_u32;
    let mut uniform = move || {
        state = state.wrapping_mul(1664525).wrapping_add(1013904223);
        (f64::from(state) + 0.5) / 4294967296.0
    };
    let mut weights: Vec<_> = (0..ACTIONS * FEATURES)
        .map(|_| ((2.0 * uniform() - 1.0) * 0.01).to_le_bytes())
        .collect();
    // The generated learner has a fixed action stride. Inactive rows have
    // zero mean and noise, so their likelihood ratio is one and gradient zero.
    weights[live * FEATURES..].fill([0; 8]);
    // Draw successive Gaussian noise samples from the same stream after the
    // initial weights, independently of the total number of updates.
    let noise = move || {
        let mut values: Vec<_> = (0..decisions * worlds * ACTIONS)
            .map(|_| {
                let radius = (-2.0 * uniform().ln()).sqrt();
                (0.05 * radius * (std::f64::consts::TAU * uniform()).cos()).to_le_bytes()
            })
            .collect();
        for row in values.as_chunks_mut::<ACTIONS>().0 {
            row[live..].fill([0; 8]);
        }
        values
    };
    (weights, noise)
}

pub(crate) fn stage_policy_draws(output: &Path, live: usize, worlds: usize) -> Result<()> {
    stage_policy_updates(output, live, worlds, 1, DECISIONS)
}

pub(super) fn stage_policy_updates(
    output: &Path,
    live: usize,
    worlds: usize,
    updates: u32,
    decisions: usize,
) -> Result<()> {
    ensure!((1..=ACTIONS).contains(&live), "invalid policy action width");
    ensure!(worlds > 0, "expected at least one policy world");
    ensure!(updates > 0, "expected at least one policy update");
    ensure!(
        matches!(decisions, 6 | 24),
        "expected 6 or 24 decisions per rollout"
    );
    let (weights, mut draw_noise) = policy_draws(live, worlds, decisions);
    fs::write(output.join("policy_weights.bin"), weights.as_flattened())?;
    fs::write(output.join("policy_noise.bin"), draw_noise().as_flattened())?;
    for index in 1..updates {
        let directory = output.join(format!("update_{index}"));
        fs::create_dir(&directory)?;
        fs::write(
            directory.join("policy_noise.bin"),
            draw_noise().as_flattened(),
        )?;
    }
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
    fn longer_rollout_keeps_the_same_initial_weights_and_noise_stream() {
        let (weights, mut short) = policy_draws(ACTIONS, 4, 6);
        let (long_weights, mut long) = policy_draws(ACTIONS, 4, 24);
        assert_eq!(weights, long_weights);
        assert_eq!(long(), (0..4).flat_map(|_| short()).collect::<Vec<_>>());
    }

    #[test]
    fn inactive_policy_rows_are_inert() {
        let (weights, mut draw_noise) = policy_draws(15, DEFAULT_WORLDS, DECISIONS);
        let (all_weights, mut draw_all_noise) = policy_draws(29, DEFAULT_WORLDS, DECISIONS);
        let noise = draw_noise();
        let all_noise = draw_all_noise();
        assert_eq!(&weights[..15 * FEATURES], &all_weights[..15 * FEATURES]);
        assert!(weights[15 * FEATURES..].iter().all(|x| *x == [0; 8]));
        for (row, full) in noise
            .as_chunks::<ACTIONS>()
            .0
            .iter()
            .zip(all_noise.as_chunks::<ACTIONS>().0)
        {
            assert_eq!(&row[..15], &full[..15]);
            assert!(row[15..].iter().all(|x| *x == [0; 8]));
        }
    }

    #[test]
    fn successive_rollouts_preserve_the_first_draw_and_use_distinct_noise() -> Result<()> {
        let single = tempfile::tempdir()?;
        let multi = tempfile::tempdir()?;
        let replay = tempfile::tempdir()?;
        stage_policy_draws(single.path(), ACTIONS, DEFAULT_WORLDS)?;
        stage_policy_updates(multi.path(), ACTIONS, DEFAULT_WORLDS, 3, DECISIONS)?;
        stage_policy_updates(replay.path(), ACTIONS, DEFAULT_WORLDS, 2, DECISIONS)?;
        for name in ["policy_weights.bin", "policy_noise.bin"] {
            assert_eq!(
                fs::read(single.path().join(name))?,
                fs::read(multi.path().join(name))?
            );
        }
        let initial = fs::read(multi.path().join("policy_noise.bin"))?;
        let second = fs::read(multi.path().join("update_1/policy_noise.bin"))?;
        let third = fs::read(multi.path().join("update_2/policy_noise.bin"))?;
        assert_eq!(initial.len(), DECISIONS * DEFAULT_WORLDS * ACTIONS * 8);
        assert_ne!(initial, second);
        assert_ne!(second, third);
        assert_eq!(
            second,
            fs::read(replay.path().join("update_1/policy_noise.bin"))?
        );
        assert!(!multi.path().join("update_1/policy_weights.bin").exists());
        assert!(!replay.path().join("update_2").exists());
        Ok(())
    }

    #[test]
    fn noise_uses_the_requested_worlds_across_six_decisions() -> Result<()> {
        let reduced = tempfile::tempdir()?;
        let baseline = tempfile::tempdir()?;
        stage_policy_updates(reduced.path(), ACTIONS, 5, 2, DECISIONS)?;
        stage_policy_draws(baseline.path(), ACTIONS, DEFAULT_WORLDS)?;
        let noise = fs::read(reduced.path().join("policy_noise.bin"))?;
        let next = fs::read(reduced.path().join("update_1/policy_noise.bin"))?;
        let original = fs::read(baseline.path().join("policy_noise.bin"))?;
        assert_eq!(noise.len(), 6 * 5 * ACTIONS * 8);
        assert_eq!(noise, &original[..noise.len()]);
        assert_eq!(next, &original[noise.len()..2 * noise.len()]);
        assert_eq!(
            fs::read(reduced.path().join("policy_weights.bin"))?,
            fs::read(baseline.path().join("policy_weights.bin"))?
        );
        Ok(())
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

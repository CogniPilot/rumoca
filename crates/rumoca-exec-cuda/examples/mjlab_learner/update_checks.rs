// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bitwise comparison of each synchronized PPO minibatch against RSL-RL.

use super::{Buffer, EPOCHS, INPUTS, Layout, MINIBATCHES, Result, STEPS};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

const UPDATES: usize = EPOCHS * MINIBATCHES;

/// Expected buffer lengths in 32-bit words for one optimizer step.
fn fields(rows: usize, features: u32, outputs: usize) -> Vec<(String, usize)> {
    let mut sizes = vec![("lr".to_owned(), 2)];
    let mut parameters = Vec::new();
    let mut widths = INPUTS;
    widths[0] = features;
    for (i, &input) in widths.iter().enumerate() {
        let width = INPUTS.get(i + 1).map_or(outputs, |&n| n as usize);
        sizes.push((format!("grad_affine{i}"), rows * width));
        if i + 1 < INPUTS.len() {
            sizes.push((format!("grad_elu{i}"), rows * width));
        }
        parameters.push((format!("w{i}"), input as usize * width));
        parameters.push((format!("b{i}"), width));
    }
    if outputs > 1 {
        parameters.push(("std_param".to_owned(), outputs));
    }
    for (name, size) in parameters {
        for stage in ["grad", "clipped", "first", "second", "updated"] {
            sizes.push((format!("{stage}_{name}"), size));
        }
    }
    sizes
}

pub(super) fn check_tensor(path: &Path, actual: &[f32], reference: &[f32]) -> Result<()> {
    if actual.is_empty() || actual.len() != reference.len() {
        return Err(format!("{}: invalid tensor length", path.display()).into());
    }
    let mut different = 0;
    let mut samples = Vec::new();
    for (i, (&x, &y)) in actual.iter().zip(reference).enumerate() {
        if x.is_finite() && x.to_bits() == y.to_bits() {
            continue;
        }
        different += 1;
        if samples.len() < 4 {
            samples.push(format!(
                "[{i}] expected {y:?} ({:#010x}), got {x:?} ({:#010x})",
                y.to_bits(),
                x.to_bits()
            ));
        }
    }
    if different != 0 {
        return Err(format!(
            "{}: {different}/{} different FP32 words, {}",
            path.display(),
            actual.len(),
            samples.join(", ")
        )
        .into());
    }
    Ok(())
}

#[derive(Default)]
pub(super) struct UpdateChecks {
    root: Option<PathBuf>,
    exact: BTreeMap<PathBuf, usize>,
}

impl UpdateChecks {
    fn record(&mut self, dir: &Path, name: &str, words: usize) -> Result<()> {
        let root = dir
            .parent()
            .and_then(Path::parent)
            .ok_or("missing network/call path")?;
        let base = self.root.get_or_insert_with(|| root.to_owned());
        let key = dir.strip_prefix(base.as_path())?.join(name);
        if self.exact.insert(key, words).is_some() {
            return Err(format!("{}: duplicate {name} check", dir.display()).into());
        }
        Ok(())
    }

    pub(super) fn compare(&mut self, dir: &Path, name: &str, data: &Buffer<'_>) -> Result<()> {
        if name == "lr" {
            return Err("learning rate requires the binary64 check".into());
        }
        data.verify(dir, name)?;
        self.record(dir, name, data.count)
    }

    pub(super) fn rate(&mut self, dir: &Path, value: &Buffer<'_>) -> Result<()> {
        if value.count != 2 {
            return Err("expected one binary64 learning rate".into());
        }
        let mut actual = [0.0f64];
        value.driver.copy_d2h(&mut actual, value.data)?;
        let path = dir.join("lr.bin");
        let bytes = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
        let expected = f64::from_le_bytes(bytes.as_slice().try_into()?);
        let [actual] = actual;
        if !expected.is_finite() || expected <= 0.0 || actual.to_bits() != expected.to_bits() {
            return Err(format!(
                "{}: expected {expected:?} ({:#018x}), got {actual:?} ({:#018x})",
                path.display(),
                expected.to_bits(),
                actual.to_bits()
            )
            .into());
        }
        self.record(dir, "lr", 2)
    }

    fn require_batch(&mut self, dir: &Path, expected: &[(String, usize)]) -> Result<usize> {
        let mut words = 0;
        for (name, size) in expected {
            let key = dir.join(name);
            let got = self.exact.remove(&key);
            if got != Some(*size) {
                return Err(
                    format!("{}: expected {size} words, found {got:?}", key.display()).into(),
                );
            }
            words += size;
        }
        Ok(words)
    }

    pub(super) fn finish(mut self, worlds: usize, layout: Layout) -> Result<()> {
        if !(4..=32).contains(&worlds) {
            return Err("expected 4 to 32 captured worlds".into());
        }
        let mut words = 0usize;
        for (network, features, outputs, start) in [
            ("actor", layout.actor, layout.actions, STEPS),
            ("critic", layout.critic, 1, STEPS + 1),
        ] {
            let expected = fields(worlds * STEPS / MINIBATCHES, features, outputs as usize);
            for call in start..start + UPDATES {
                let dir = Path::new(network).join(format!("{call:03}"));
                words += self.require_batch(&dir, &expected)?;
            }
        }
        if let Some(extra) = self.exact.keys().next() {
            return Err(format!("unexpected comparison {}", extra.display()).into());
        }
        let rates = 2 * UPDATES;
        let scalars = words - 2 * rates;
        println!(
            "PPO minibatches={UPDATES} FP32={scalars} FP64={rates} bitwise_words={words}/{words}"
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reports_bit_patterns_including_signed_zero() {
        let path = Path::new("critic/025/grad_b3.bin");
        let err = check_tensor(path, &[1.0, -0.0], &[1.0, 0.0])
            .unwrap_err()
            .to_string();
        assert!(err.contains("1/2") && err.contains("[1]") && err.contains("0x80000000"));
        assert!(check_tensor(path, &[f32::NAN], &[f32::NAN]).is_err());
    }

    fn complete() -> Result<UpdateChecks> {
        let mut checks = UpdateChecks::default();
        for (network, start, outputs, count) in [("actor", 24, 29, 53), ("critic", 25, 1, 48)] {
            let tensors = fields(24, 32, outputs);
            assert_eq!(tensors.len(), count);
            for call in start..start + 20 {
                let dir = Path::new(network).join(format!("{call:03}"));
                for (name, size) in &tensors {
                    checks.record(&dir, name, *size)?;
                }
            }
        }
        Ok(checks)
    }

    #[test]
    fn rejects_incomplete_or_duplicate_checks_and_wrong_shapes() -> Result<()> {
        complete()?.finish(4, Layout::SHARED)?;
        let mut missing = complete()?;
        missing
            .exact
            .remove(Path::new("actor/043/updated_std_param"));
        assert!(missing.finish(4, Layout::SHARED).is_err());
        let mut duplicate = complete()?;
        assert!(duplicate.record(Path::new("critic/025"), "lr", 2).is_err());
        assert!(complete()?.finish(5, Layout::SHARED).is_err());
        assert!(complete()?.finish(4, Layout::split("65 80 15")?).is_err());
        Ok(())
    }

    #[test]
    fn split_inputs_and_motor_scale_are_counted_in_all_adam_states() -> Result<()> {
        let tensors = fields(96, 65, 15);
        for prefix in ["grad", "clipped", "first", "second", "updated"] {
            assert!(tensors.contains(&(format!("{prefix}_w0"), 65 * 512)));
            assert!(tensors.contains(&(format!("{prefix}_std_param"), 15)));
        }
        let critic = fields(96, 80, 1);
        assert!(critic.contains(&("updated_w0".to_owned(), 80 * 512)));
        assert!(!critic.iter().any(|(name, _)| name.contains("std_param")));
        Ok(())
    }
}

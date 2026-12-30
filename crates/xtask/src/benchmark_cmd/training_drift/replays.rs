// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind cross-engine and same-engine checks to the timed seed and inputs.

use super::{Args, HEADER, agibot, collect, microduck, word};
use anyhow::{Context, Result, ensure};
use std::{collections::BTreeMap, fmt::Write, path::Path};

pub(in crate::benchmark_cmd) enum Receipt<'a> {
    Agibot([String; 2]),
    Microduck(&'a BTreeMap<String, String>),
}

impl Receipt<'_> {
    fn check(&self, dir: &Path, seed: u32, worlds: u32, warp: bool) -> Result<()> {
        ensure!(
            word(dir, "worlds")? == worlds as usize,
            "wrong replay width"
        );
        match self {
            Self::Agibot(networks) => {
                ensure!(word(dir, "updates")? == 2, "wrong number of PPO updates");
                ensure!(
                    agibot::mode(dir)? == "nondeterministic",
                    "wrong replay mode"
                );
                if warp {
                    ensure!(word(dir, "seed")? == seed as usize, "wrong replay seed");
                }
                for (name, hash) in ["actor", "critic"].into_iter().zip(networks) {
                    ensure!(
                        agibot::initial_digest(dir, name)? == *hash,
                        "initial {name} differs from timing"
                    );
                }
            }
            Self::Microduck(manifest) => {
                let expected = if warp {
                    "warp-default"
                } else {
                    "rumoca-nondeterministic"
                };
                ensure!(
                    microduck::mode(dir)? == expected,
                    "wrong walking replay engine"
                );
                check_walking_inputs(&microduck::inputs(dir)?, manifest)?;
            }
        }
        Ok(())
    }
}

fn check_walking_inputs(inputs: &str, manifest: &BTreeMap<String, String>) -> Result<()> {
    for (name, hash) in manifest.iter().filter(|(k, _)| k.ends_with(".bin")) {
        ensure!(
            inputs
                .lines()
                .any(|line| line.split_once("  ") == Some((hash, name))),
            "walking input {name} differs from timing"
        );
    }
    Ok(())
}

pub(in crate::benchmark_cmd) fn header() -> String {
    format!("task\tseed\tcomparison\t{HEADER}")
}

pub(in crate::benchmark_cmd) fn append(
    output: &mut String,
    dir: &Path,
    seed: u32,
    worlds: u32,
    receipt: Receipt<'_>,
) -> Result<()> {
    let duck = matches!(receipt, Receipt::Microduck(_));
    let task = if duck { "microduck" } else { "agibot" };
    let paths = ["warp", "rumoca", "warp-repeat", "rumoca-repeat"].map(|name| dir.join(name));
    for (i, path) in paths.iter().enumerate() {
        receipt
            .check(path, seed, worlds, i % 2 == 0)
            .with_context(|| format!("validating {}", path.display()))?;
    }
    for (pair, a, b) in [
        ("warp-first", 0, 1),
        ("rumoca-first", 2, 3),
        ("warp-repeat", 0, 2),
        ("rumoca-repeat", 1, 3),
    ] {
        let args = Args {
            first: paths[a].clone(),
            second: paths[b].clone(),
            by_step: false,
            by_tick: false,
            microduck: duck,
        };
        let rows = collect(&args).with_context(|| format!("{task} {pair}"))?;
        for line in rows.lines() {
            writeln!(output, "{task}\t{seed}\t{pair}\t{line}")?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn matching_engines_with_wrong_replay_weights_are_rejected() {
        let manifest = BTreeMap::from([
            ("policy_weights.bin".to_string(), "abcd".to_string()),
            ("policy_actor.cubin".to_string(), "0123".to_string()),
        ]);
        assert!(check_walking_inputs("abcd  policy_weights.bin\n", &manifest).is_ok());
        assert!(check_walking_inputs("abcd  policy_noise.bin\n", &manifest).is_err());
        assert!(check_walking_inputs("abce  policy_weights.bin\n", &manifest).is_err());
    }

    #[test]
    fn partial_warp_order_is_a_diagnostic_only() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let root = dir.path();
        let receipt = Receipt::Agibot([String::new(), String::new()]);
        fs::write(root.join("worlds.bin"), 1_u32.to_le_bytes())?;
        fs::write(root.join("updates.bin"), 2_u32.to_le_bytes())?;
        fs::write(root.join("deterministic.bin"), [0])?;
        for (mask, mode) in [
            (3, "warp-contacts-and-rows"),
            (4, "warp-atomics"),
            (5, "warp-atomics-and-contacts"),
            (6, "warp-atomics-and-rows"),
        ] {
            fs::write(root.join("warp_control.bin"), [mask])?;
            assert_eq!(agibot::mode(root)?, mode);
            let error = receipt.check(root, 99, 1, true).unwrap_err();
            assert!(error.to_string().contains("wrong replay mode"));
        }
        fs::write(root.join("warp_control.bin"), [7])?;
        assert!(agibot::mode(root).is_err());
        fs::write(root.join("warp_control.bin"), [4])?;
        fs::write(root.join("deterministic.bin"), [1])?;
        assert!(agibot::mode(root).is_err());
        Ok(())
    }

    #[test]
    fn agibot_replay_needs_two_updates_from_the_timed_seed() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let root = dir.path();
        let receipt = Receipt::Agibot([String::new(), String::new()]);
        fs::write(root.join("worlds.bin"), 1_u32.to_le_bytes())?;
        fs::write(root.join("updates.bin"), 1_u32.to_le_bytes())?;
        assert!(
            receipt
                .check(root, 99, 1, true)
                .unwrap_err()
                .to_string()
                .contains("updates")
        );
        fs::write(root.join("updates.bin"), 2_u32.to_le_bytes())?;
        fs::write(root.join("deterministic.bin"), [0])?;
        fs::write(root.join("seed.bin"), 77_u32.to_le_bytes())?;
        assert!(
            receipt
                .check(root, 99, 1, true)
                .unwrap_err()
                .to_string()
                .contains("seed")
        );
        Ok(())
    }
}

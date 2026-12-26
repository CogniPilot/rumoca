// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the inputs to the six-decision hosted update and compare live outputs.
//! The shared actor ABI has 29 heads. Only 15 drive motors on this robot.

use super::{Pair, Report, word};
use anyhow::{Result, ensure};
use std::{fs, path::Path};

pub(crate) const INPUT_FIELDS: [&str; 10] = [
    "qpos",
    "qvel",
    "qacc_warmstart",
    "reset",
    "bam_motor",
    "bam_supply",
    "bam_history_start",
    "policy_weights",
    "policy_noise",
    "ppo_epochs",
];

const DECISIONS: usize = 6;
const FEATURES: usize = 32;
const HEADS: usize = 29;
const MOTORS: usize = 15;
type Sample = (f64, f64);

pub(super) fn inputs(dir: &Path) -> Result<String> {
    let receipt = fs::read_to_string(dir.join("inputs.sha256"))?;
    let mut lines = receipt.lines();
    for field in INPUT_FIELDS {
        let Some((hash, file)) = lines.next().and_then(|row| row.split_once("  ")) else {
            anyhow::bail!("missing receipt for {field}");
        };
        ensure!(
            hash.len() == 64
                && hash.bytes().all(|b| b.is_ascii_hexdigit())
                && file == format!("{field}.bin"),
            "invalid receipt for {field}"
        );
    }
    ensure!(lines.next().is_none(), "unexpected extra input");
    Ok(receipt)
}

pub(super) fn mode(dir: &Path) -> Result<&'static str> {
    match fs::read_to_string(dir.join("engine"))?.as_str() {
        "warp" => Ok("warp-default"),
        "rumoca" => Ok("rumoca-nondeterministic"),
        _ => anyhow::bail!("invalid walking engine"),
    }
}

fn require_zero(field: &str, values: &[Sample]) -> Result<()> {
    ensure!(
        values.iter().all(|&(a, b)| a == 0. && b == 0.),
        "nonzero {field}"
    );
    Ok(())
}

fn require_identical(field: &str, values: &[Sample]) -> Result<()> {
    ensure!(
        values.iter().all(|&(a, b)| a.to_bits() == b.to_bits()),
        "different initial {field}"
    );
    Ok(())
}

fn readouts(pair: Pair<'_>, worlds: usize, report: &mut Report) -> Result<()> {
    let steps = DECISIONS * worlds;
    let observations = pair.floats("policy_observation", steps * FEATURES, true)?;
    require_identical("observations", &observations[..worlds * FEATURES])?;
    report.sequence(1, "observations", DECISIONS, &observations)?;
    let actions = pair.floats("policy_action", steps * HEADS, true)?;
    require_identical("actions", &actions[..worlds * HEADS])?;
    let mut active = Vec::with_capacity(steps * MOTORS);
    for row in actions.as_chunks::<HEADS>().0 {
        require_zero("action padding", &row[MOTORS..])?;
        active.extend_from_slice(&row[..MOTORS]);
    }
    report.sequence(1, "actions", DECISIONS, &active)?;
    let rewards = pair.floats("policy_reward", steps, true)?;
    report.sequence(1, "rewards", DECISIONS, &rewards)?;
    let dones = pair.floats("policy_terminal", steps, true)?;
    require_zero("termination", &dones)?;
    report.sequence(1, "dones", DECISIONS, &dones)?;
    Ok(())
}

pub(super) fn collect(pair: Pair<'_>, report: &mut Report) -> Result<()> {
    let worlds = word(pair.first, "worlds")?;
    ensure!((1..=8192).contains(&worlds), "invalid walking width");
    pair.identical("worlds", 4)?;
    ensure!(
        inputs(pair.first)? == inputs(pair.second)?,
        "different walking inputs"
    );
    report.header = format!("{worlds}\t{}\t{}", mode(pair.first)?, mode(pair.second)?);
    readouts(pair, worlds, report)?;
    for (name, width) in [("qpos", 22), ("qvel", 21), ("qacc_warmstart", 21)] {
        let values = pair.floats(name, worlds * width, false)?;
        report.row(1, name, "all", &values)?;
    }
    for name in ["ppo_weights", "ppo_first", "ppo_second"] {
        let parameters = pair.floats(name, (HEADS + 1) * FEATURES, true)?;
        if name == "ppo_second" {
            ensure!(
                parameters.iter().all(|&(a, b)| a >= 0. && b >= 0.),
                "negative Adam second moment"
            );
        }
        let (actor, critic) = parameters.split_at(HEADS * FEATURES);
        require_zero("unused policy heads", &actor[MOTORS * FEATURES..])?;
        report.row(
            1,
            &format!("actor_{name}"),
            "all",
            &actor[..MOTORS * FEATURES],
        )?;
        report.row(1, &format!("critic_{name}"), "all", critic)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture(dir: &Path, engine: &str) -> Result<()> {
        fs::write(dir.join("engine"), engine)?;
        fs::write(dir.join("worlds.bin"), 1_u32.to_le_bytes())?;
        let inputs: String = INPUT_FIELDS
            .iter()
            .map(|name| format!("{}  {name}.bin\n", "a".repeat(64)))
            .collect();
        fs::write(dir.join("inputs.sha256"), inputs)?;
        for (name, size) in [
            ("policy_observation", 6 * 32 * 8),
            ("policy_action", 6 * 29 * 8),
            ("policy_reward", 6 * 8),
            ("policy_terminal", 6 * 8),
            ("qpos", 22 * 4),
            ("qvel", 21 * 4),
            ("qacc_warmstart", 21 * 4),
            ("ppo_weights", 30 * 32 * 8),
            ("ppo_first", 30 * 32 * 8),
            ("ppo_second", 30 * 32 * 8),
        ] {
            fs::write(dir.join(format!("{name}.bin")), vec![0; size])?;
        }
        Ok(())
    }

    #[test]
    fn compare_active_heads_and_reject_wrong_inputs_or_padding() -> Result<()> {
        let first = tempfile::tempdir()?;
        let second = tempfile::tempdir()?;
        fixture(first.path(), "warp")?;
        fixture(second.path(), "rumoca")?;
        let pair = Pair {
            first: first.path(),
            second: second.path(),
        };
        let compare = || -> Result<String> {
            let mut report = Report {
                header: String::new(),
                output: String::new(),
                by_step: true,
            };
            collect(pair, &mut report)?;
            Ok(report.output)
        };
        let output = compare()?;
        assert!(output.contains("\tactions\tall\t90\t0\t"));
        assert!(output.contains("\tactor_ppo_weights\tall\t480\t0\t"));
        assert!(output.contains("\tcritic_ppo_weights\tall\t32\t0\t"));
        for (index, allowed) in [(0, false), (29, true), (29 + 15, false)] {
            let mut actions = vec![0; 6 * 29 * 8];
            actions[index * 8..][..8].copy_from_slice(&1_f64.to_le_bytes());
            fs::write(pair.second.join("policy_action.bin"), actions)?;
            assert_eq!(compare().is_ok(), allowed);
        }
        fixture(pair.second, "rumoca")?;
        let receipt = inputs(pair.second)?;
        fs::write(
            pair.second.join("inputs.sha256"),
            receipt.replacen('a', "b", 1),
        )?;
        assert!(
            compare()
                .unwrap_err()
                .to_string()
                .contains("different walking inputs")
        );
        Ok(())
    }
}

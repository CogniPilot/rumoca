// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind a seeded native measurement to the same initial networks at every reference reset.

use super::{Fields, number, record};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context, Result, ensure};
use serde_json::Value;
use std::{
    collections::BTreeMap,
    path::Path,
    time::{SystemTime, UNIX_EPOCH},
};

pub(in crate::benchmark_cmd) fn record_task(signals: &Path) -> Result<()> {
    let layout = signals
        .parent()
        .context("missing signals directory")?
        .join("generated/policy_signals_layout.toml");
    println!(
        "training_task_v1 signals={} layout={}",
        hash(signals)?,
        hash(&layout)?
    );
    Ok(())
}

fn hashes(log: &str, label: &str, keys: &[&str]) -> Result<BTreeMap<String, String>> {
    let mut lines = log.lines().filter(|line| line.starts_with(label));
    let fields = record(lines.next().with_context(|| format!("missing {label}"))?)?;
    ensure!(lines.next().is_none(), "duplicate {label}");
    let mut hashes = BTreeMap::new();
    for &key in keys {
        let value = *fields
            .get(key)
            .with_context(|| format!("missing hash for {key}"))?;
        ensure!(
            value.len() == 64 && value.bytes().all(|b| b.is_ascii_hexdigit()),
            "invalid {key} digest"
        );
        hashes.insert(key.into(), value.into());
    }
    Ok(hashes)
}

pub(super) fn deployment(native: &str, reference: &str) -> Result<BTreeMap<String, String>> {
    let task = |log| hashes(log, "training_task_v1 ", &["signals", "layout"]);
    let mut deployment = task(native)?;
    ensure!(
        deployment == task(reference)?,
        "different task binary or signal layout"
    );
    deployment.extend(hashes(native, "training_build_v1 ", &["native"])?);
    Ok(deployment)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Order {
    Rumoca,
    Warp,
}

pub(in crate::benchmark_cmd) fn time_arm(
    engine: &str,
    action: impl FnOnce() -> Result<()>,
) -> Result<()> {
    // This interval verifies process order. Only the synchronized sample
    // timers inside the arm contribute to the throughput estimate.
    let begin = SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos();
    action()?;
    let end = SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos();
    println!("training_arm_v1 engine={engine} start_ns={begin} end_ns={end}");
    Ok(())
}

fn interval(log: &str, engine: &str) -> Result<(u64, u64)> {
    let mut lines = log.lines().filter(|s| s.starts_with("training_arm_v1 "));
    let fields = record(lines.next().context("missing process interval")?)?;
    let start = number(&fields, "start_ns")?;
    let end = number(&fields, "end_ns")?;
    ensure!(
        fields.get("engine") == Some(&engine) && lines.next().is_none() && start < end,
        "invalid {engine} process interval"
    );
    Ok((start, end))
}

pub(super) fn order(native: &str, reference: &str) -> Result<Order> {
    let (a, b) = interval(native, "rumoca")?;
    let (c, d) = interval(reference, "warp")?;
    ensure!(b <= c || d <= a, "overlapping measurement processes");
    Ok(if b <= c { Order::Rumoca } else { Order::Warp })
}

pub(super) struct Health {
    pub reward: f64,
    pub falls: u64,
    pub flagged: u64,
}

impl Health {
    fn checked(self, worlds: u64) -> Result<Self> {
        ensure!(
            self.reward.is_finite() && self.falls <= worlds * 48 && self.flagged <= worlds,
            "invalid training reward, reset count or solver flags"
        );
        Ok(self)
    }
}

pub(super) fn check_sample(fields: &Fields<'_>, worlds: u64) -> Result<Health> {
    let float = |key: &str| fields.get(key).and_then(|s| s.parse::<f64>().ok());
    ensure!(
        number(fields, "warmup_updates")? == 2
            && float("max_change").is_some_and(|n| n.is_finite() && n > 0.),
        "invalid native sample warmup or weight change"
    );
    Health {
        reward: float("mean_reward").context("missing reward")?,
        falls: number(fields, "falls")?,
        flagged: number(fields, "worlds_with_iteration_flags")?,
    }
    .checked(worlds)
}

pub(super) fn check_reference(run: &Value, worlds: u64) -> Result<Vec<Health>> {
    ensure!(
        run["default_graph_verified"] == true && run["warmup_updates"] == 2,
        "expected a verified default Warp graph and two warmup updates"
    );
    run["samples"]
        .as_array()
        .context("missing reference samples")?
        .iter()
        .map(|sample| {
            Health {
                reward: sample["mean_reward"]
                    .as_f64()
                    .context("missing mean reward")?,
                falls: sample["fall_resets"].as_u64().context("missing resets")?,
                flagged: sample["worlds_with_iteration_flags"]
                    .as_u64()
                    .context("missing solver flags")?,
            }
            .checked(worlds)
        })
        .collect()
}

pub(super) fn agibot(
    run: &Value,
    native: &str,
    worlds: u64,
    seed: Option<u32>,
) -> Result<Option<[String; 2]>> {
    let mut inputs = native
        .lines()
        .filter(|s| s.starts_with("rumoca_mjlab_inputs_v1 "));
    let Some(receipt) = inputs.next() else {
        ensure!(
            seed.is_none(),
            "seeded trials require an initial network receipt"
        );
        return Ok(None);
    };
    let fields = record(receipt)?;
    ensure!(
        inputs.next().is_none()
            && number(&fields, "seed")? == u64::from(seed.unwrap_or(42))
            && number(&fields, "worlds")? == worlds,
        "duplicate or mismatched AgiBot trial inputs"
    );
    let samples = run["samples"]
        .as_array()
        .context("missing MJLab sample list")?;
    ensure!(!samples.is_empty(), "empty MJLab sample list");
    let mut policy = [String::new(), String::new()];
    for (name, hash) in ["actor", "critic"].into_iter().zip(&mut policy) {
        let expected = *fields.get(name).context("missing initial network digest")?;
        ensure!(
            expected.len() == 64
                && expected.bytes().all(|x| x.is_ascii_hexdigit())
                && samples
                    .iter()
                    .all(|s| s["initial_weight_sha256"][name] == expected),
            "initial {name} parameters differ between engines or samples"
        );
        expected.clone_into(hash);
    }
    Ok(Some(policy))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn require_same_full_warmup_and_verified_default_graph() -> Result<()> {
        let row = "trial warmup_updates=2 falls=0 mean_reward=0.6 max_change=2e-4 worlds_with_iteration_flags=1";
        check_sample(&record(row)?, 1)?;
        for (from, to) in [
            ("=2 ", "=1 "),
            ("=0.6", "=NaN"),
            ("=2e-4", "=0"),
            ("falls=0", "falls=49"),
            ("flags=1", "flags=2"),
        ] {
            assert!(check_sample(&record(&row.replace(from, to))?, 1).is_err());
        }
        let mut run = json!({
            "warmup_updates": 2, "default_graph_verified": true,
            "samples": [{"mean_reward": 0.6, "fall_resets": 0, "worlds_with_iteration_flags": 1}],
        });
        check_reference(&run, 1)?;
        run["default_graph_verified"] = json!(false);
        assert!(check_reference(&run, 1).is_err());
        Ok(())
    }

    #[test]
    fn match_task_code_and_layout_before_combining_times() -> Result<()> {
        let task = format!(
            "training_task_v1 signals={} layout={}",
            "a".repeat(64),
            "b".repeat(64)
        );
        let native = format!("{task}\ntraining_build_v1 native={}", "c".repeat(64));
        assert_eq!(deployment(&native, &task)?.len(), 3);
        assert!(deployment(&task, &task).is_err());
        assert!(deployment(&native, &task.replace("bb", "cc")).is_err());
        assert!(deployment(&native, &task.replace("aa", "ff")).is_err());
        Ok(())
    }

    #[test]
    fn check_measurement_order_and_reject_overlap() -> Result<()> {
        let native = "training_arm_v1 engine=rumoca start_ns=3 end_ns=6";
        let warp = "training_arm_v1 engine=warp start_ns=1 end_ns=2";
        assert_eq!(order(native, warp)?, Order::Warp);
        assert_eq!(
            order(native, &warp.replace("=1", "=7").replace("=2", "=8"))?,
            Order::Rumoca
        );
        assert!(order(native, &warp.replace("=2", "=4")).is_err());
        assert!(order(native, &format!("{warp}\n{warp}")).is_err());
        assert!(order(warp, native).is_err());
        Ok(())
    }

    #[test]
    fn require_both_network_hashes_in_every_trial() -> Result<()> {
        let actor = "aa".repeat(32);
        let critic = "bb".repeat(32);
        let log = format!("rumoca_mjlab_inputs_v1 seed=101 worlds=1 actor={actor} critic={critic}");
        let sample = json!({"initial_weight_sha256": {"actor": actor, "critic": critic}});
        let mut reference = json!({"samples": [sample,sample]});
        assert_eq!(
            agibot(&reference, &log, 1, Some(101))?,
            Some([actor, critic])
        );
        assert!(agibot(&reference, "", 1, Some(101)).is_err());
        assert!(agibot(&reference, &log, 1, Some(102)).is_err());
        assert!(agibot(&reference, &log, 2, Some(101)).is_err());
        assert!(agibot(&reference, &format!("{log}\n{log}"), 1, Some(101)).is_err());
        reference["samples"][1]["initial_weight_sha256"]["critic"] = Value::Null;
        assert!(agibot(&reference, &log, 1, Some(101)).is_err());
        assert!(agibot(&reference, "", 1, None)?.is_none());
        Ok(())
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checked open-loop and closed-loop returns and action gradients from the upstream trainer.
use super::{Fields, checked_file, device_stamp, fields, hash, walking::check_engine};
use crate::benchmark_cmd::{cuda_builds::checked, nabla::NABLAPO};
use anyhow::{Context, Result, ensure};
use std::{
    fmt::Write,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(in crate::benchmark_cmd::nabla) struct Request {
    /// Number of independent lanes in one window.
    #[arg(long, default_value_t=1, value_parser=clap::value_parser!(u32).range(1..=8192))]
    worlds: u32,
    /// Control intervals at 50 Hz.
    #[arg(long, default_value_t=64, value_parser=clap::value_parser!(u32).range(1..=64))]
    horizon: u32,
    /// Reproducible independent reset, action and disturbance streams.
    #[arg(long, default_value_t = 20261228)]
    seed: u32,
    /// Use the demo’s real BF16 actor, critic and exploration noise.
    #[arg(long)]
    policy: bool,
    /// Record optimized XLA HLO for the upstream loss in the output directory.
    #[arg(long)]
    dump_hlo: bool,
    /// Also audit the first packed actor observation at each layer.
    #[arg(long, requires = "policy")]
    layers: bool,
    /// Include the upstream action fit, actor EMA, critic fit and observation statistics.
    #[arg(long, requires = "policy", conflicts_with = "layers")]
    update: bool,
    /// Replay the first learner update this many times after warmup.
    #[arg(long, requires = "update", value_parser=clap::value_parser!(u32).range(1..=1000))]
    timing_repeats: Option<u32>,
}

fn adapter(policy: bool) -> PathBuf {
    let file = if policy {
        "joystick_policy.py"
    } else {
        "joystick_window.py"
    };
    crate::repo_root()
        .join("examples/benchmarks/unitree_g1/first_order")
        .join(file)
}

fn layer_trace() -> PathBuf {
    adapter(true).with_file_name("joystick_layers.py")
}

fn parameters(widths: &[u64]) -> u64 {
    widths.windows(2).map(|w| (w[0] + 1) * w[1]).sum()
}

fn layout(n: u32, h: u32, policy: bool) -> Vec<(&'static str, u64)> {
    let worlds = u64::from(n);
    let rows = worlds * u64::from(h);
    let mut fields = vec![
        ("initial", 304 * worlds),
        ("restart", 304 * worlds),
        ("action", 29 * rows),
        ("draws", 104 * rows),
        ("critic", 170 * rows),
        ("metrics", 5 * rows),
        ("gradient", 29 * rows),
        ("final", 304 * worlds),
        ("hist", 930 * worlds),
        ("pelvis", 192 * worlds),
        ("loss", 1),
    ];
    if policy {
        fields.extend([
            (
                "actor_weights",
                parameters(&[8, 2048, 1024, 512, 256, 32])
                    + parameters(&[962, 2048, 1024, 512, 256, 29]),
            ),
            ("critic_weights", parameters(&[170, 256, 128, 1])),
            ("noise", 29 * rows),
            ("policy", 29 * rows),
            ("goal", 8 * rows),
            ("pre", 170 * rows),
            ("bound", 1),
        ]);
    }
    fields
}

fn learner_layout(n: u32, h: u32) -> Vec<(&'static str, u64)> {
    let rows = u64::from(n) * u64::from(h);
    let actor =
        parameters(&[8, 2048, 1024, 512, 256, 32]) + parameters(&[962, 2048, 1024, 512, 256, 29]);
    let critic = parameters(&[170, 256, 128, 1]);
    vec![
        ("actor_after", actor),
        ("actor_first", actor),
        ("actor_second", actor),
        ("actor_average", actor),
        ("actor_loss", 1),
        ("actor_ids", 8 * 16384),
        ("actor_rates", 8),
        ("target", 29 * rows),
        ("live", rows),
        ("scale", 29),
        ("history_map", 930),
        ("goal_map", 8),
        ("action_map", 29),
        ("critic_after", critic),
        ("critic_first", critic),
        ("critic_second", critic),
        ("critic_targets", rows),
        ("critic_rates", 20),
        ("critic_ids", 5 * rows),
        ("critic_loss", 1),
        ("quality", 4),
        ("norm_after", 340),
    ]
}

fn learner_trace() -> PathBuf {
    adapter(true).with_file_name("joystick_update.py")
}

fn source(policy: bool, layers: bool, update: bool) -> Result<String> {
    let mut id = format!("nablapo\t{NABLAPO}\nadapter\t{}\n", hash(&adapter(false))?);
    if policy {
        writeln!(id, "policy\t{}", hash(&adapter(true))?)?;
    }
    if layers {
        writeln!(id, "layers\t{}", hash(&layer_trace())?)?;
    }
    if update {
        writeln!(id, "update\t{}", hash(&learner_trace())?)?;
        writeln!(
            id,
            "draws\t{}",
            hash(&adapter(true).with_file_name("nablapo_regression.py"))?
        )?;
    }
    Ok(id)
}

impl Request {
    pub(in crate::benchmark_cmd::nabla) fn invoke(
        &self,
        mut cmd: Command,
        dir: &Path,
        out: &Path,
    ) -> Result<()> {
        let id = source(self.policy, self.layers, self.update)?;
        let stamp = device_stamp(&mut cmd)?;
        fs::create_dir(out)?;
        let mut flags = String::from("--xla_gpu_deterministic_ops=true");
        if self.dump_hlo {
            let dump = out.canonicalize()?.join("hlo");
            let path = dump.to_str().context("non-UTF8 dump directory")?;
            ensure!(
                !path.contains(char::is_whitespace),
                "XLA dump path contains whitespace"
            );
            let filter = if self.update {
                "jit_(loss|fit|update)"
            } else {
                "jit_loss"
            };
            write!(
                flags,
                " --xla_dump_to={path} --xla_dump_hlo_as_text --xla_dump_hlo_module_re={filter}"
            )?;
        }
        checked(
            cmd.env("PYTHONPATH", dir.join("src"))
                .env("XLA_FLAGS", flags)
                .env_remove("DK_ENGINE")
                .env_remove("DK_FIXTURES")
                .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
                .arg(if self.update {
                    learner_trace()
                } else if self.layers {
                    layer_trace()
                } else {
                    adapter(self.policy)
                })
                .arg(out)
                .arg(self.worlds.to_string())
                .arg(self.horizon.to_string())
                .arg(self.seed.to_string())
                .args(
                    self.update
                        .then(|| self.timing_repeats.unwrap_or(0).to_string()),
                ),
        )?;
        ensure!(
            id == source(self.policy, self.layers, self.update)?,
            "window adapter changed during capture"
        );
        fs::write(out.join("identity.tsv"), id)?;
        fs::write(out.join("provenance.tsv"), stamp)?;
        let mut hashes = String::from("path\tsha256\n");
        let mut record = |name: &str| -> Result<()> {
            writeln!(hashes, "{name}\t{}", hash(&out.join(name))?)?;
            Ok(())
        };
        for name in ["identity.tsv", "provenance.tsv", "window.tsv"] {
            record(name)?;
        }
        for (name, _) in layout(self.worlds, self.horizon, self.policy) {
            record(&format!("{name}.bin"))?;
        }
        if self.update {
            for (name, _) in learner_layout(self.worlds, self.horizon) {
                record(&format!("{name}.bin"))?;
            }
        }
        if self.timing_repeats.is_some() {
            record("timing.tsv")?;
        }
        if self.layers {
            record("layers.bin")?;
        }
        fs::write(out.join("sha256.tsv"), hashes)?;
        Ok(())
    }

    pub(in crate::benchmark_cmd::nabla) fn report(&self, out: &Path) -> Result<()> {
        let (horizon, seed, policy, update) = check(out, self.worlds)?;
        if let Some(n) = self.timing_repeats {
            let timings = fs::read_to_string(out.join("timing.tsv"))?;
            validate_timings(&timings, n)?;
        }
        ensure!(
            horizon == self.horizon
                && seed == self.seed
                && policy == self.policy
                && update == self.update,
            "window configuration mismatch"
        );
        Ok(())
    }
}

fn validate_timings(text: &str, n: u32) -> Result<()> {
    let mut rows = text.lines();
    ensure!(
        rows.next() == Some("repeat\telapsed_ns"),
        "bad timing header"
    );
    for i in 0..n {
        let (index, elapsed) = rows
            .next()
            .and_then(|s| s.split_once('\t'))
            .context("missing time")?;
        ensure!(
            index.parse::<u32>()? == i && elapsed.parse::<u64>()? > 0,
            "invalid sample"
        );
    }
    ensure!(rows.next().is_none(), "unexpected timing rows");
    Ok(())
}

fn count(meta: &Fields, key: &str) -> Result<u32> {
    Ok(meta
        .get(key)
        .with_context(|| format!("missing {key}"))?
        .parse()?)
}

/// Verify identity, physics settings, dimensions and contents before any device copies.
pub(crate) fn check(out: &Path, worlds: u32) -> Result<(u32, u32, bool, bool)> {
    let hashes = fields(&fs::read_to_string(out.join("sha256.tsv"))?, "path\tsha256")?;
    for name in ["identity.tsv", "provenance.tsv", "window.tsv"] {
        checked_file(out, &hashes, name)?;
    }
    if hashes.contains_key("timing.tsv") {
        checked_file(out, &hashes, "timing.tsv")?;
    }
    let id = fs::read_to_string(out.join("identity.tsv"))?;
    let policy = id.lines().any(|line| line.starts_with("policy\t"));
    let layers = id.lines().any(|line| line.starts_with("layers\t"));
    let update = id.lines().any(|line| line.starts_with("update\t"));
    ensure!(!update || (policy && !layers), "invalid learner mode");
    if layers {
        let width = 8 + 962 + 2 * (2048 + 1024 + 512 + 256);
        ensure!(
            policy && checked_file(out, &hashes, "layers.bin")? == 2 * width * u64::from(worlds),
            "invalid layer trace"
        );
    }
    ensure!(
        source(policy, layers, update)? == id,
        "wrong window adapter or upstream checkout"
    );
    let meta = fields(&fs::read_to_string(out.join("window.tsv"))?, "key\tvalue")?;
    check_engine(&meta)?;
    let h = count(&meta, "horizon")?;
    let seed = count(&meta, "seed")?;
    ensure!(
        count(&meta, "worlds")? == worlds && (1..=8192).contains(&worlds) && (1..=64).contains(&h),
        "invalid window shape"
    );
    ensure!(
        count(&meta, "episode")? == 1000 && meta.get("gamma").map(String::as_str) == Some("0.99"),
        "different return settings"
    );
    check_counts(&meta, worlds, h)?;
    let mut expected = layout(worlds, h, policy);
    if update {
        ensure!(
            (worlds * h).is_multiple_of(4),
            "critic minibatches must divide the observation count"
        );
        expected.extend(learner_layout(worlds, h));
    }
    for (name, width) in expected {
        ensure!(
            checked_file(out, &hashes, &format!("{name}.bin"))? == 4 * width,
            "incorrect {name} extent"
        );
    }
    let mode = if update {
        "learner"
    } else if policy {
        "closed-loop"
    } else {
        "open-loop"
    };
    println!("NablaPO {mode} window, {worlds} worlds × {h} intervals, seed {seed}");
    Ok((h, seed, policy, update))
}

fn check_counts(meta: &Fields, n: u32, h: u32) -> Result<()> {
    let rows = n * h;
    // Rematerialization repeats every forward interval on the reverse sweep.
    for (key, expected) in [
        ("fwd_calls", 2 * h),
        ("fwd_worlds", 2 * rows),
        ("tape_records", 8 * rows),
        ("bwd_calls", h),
        ("bwd_rows", rows),
        ("replay_mismatch_worlds", 0),
        ("fwd_unsupported_worlds", 0),
        ("fwd_contact_overflow_worlds", 0),
        ("fwd_row_overflow_worlds", 0),
        ("nonfinite_rows", 0),
        ("nonfinite_cotangent_rows", 0),
        ("nonfinite_ctrl_rows", 0),
        ("nonfinite_qpos_rows", 0),
        ("nonfinite_qvel_rows", 0),
    ] {
        ensure!(
            count(meta, key)? == expected,
            "unexpected forest counter {key}"
        );
    }
    println!(
        "Physics records with iteration limit {}, refactorization {}, singularity {}",
        count(meta, "nonconv_records")?,
        count(meta, "refact_records")?,
        count(meta, "singular_records")?
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_count_complete_sequential_samples() {
        let rows = "repeat\telapsed_ns\n0\t132\n1\t101\n";
        assert!(validate_timings(rows, 2).is_ok());
        assert!(validate_timings(rows, 1).is_err());
        assert!(validate_timings(rows, 3).is_err());
        assert!(validate_timings(&rows.replace("101", "0"), 2).is_err());
        assert!(validate_timings(&rows.replace("1\t", "0\t"), 2).is_err());
    }

    #[test]
    fn learner_layout_separates_optimizer_from_observation_history() {
        let sizes = learner_layout(2048, 64)
            .into_iter()
            .collect::<std::collections::BTreeMap<_, _>>();
        assert_eq!(sizes["actor_first"], 7_514_941);
        assert_eq!(sizes["critic_second"], 76_801);
        assert_eq!(sizes["critic_ids"], 5 * 2048 * 64);
        assert_eq!(sizes["target"], 29 * 2048 * 64);
        assert_eq!(sizes["actor_ids"], 8 * 16384);
        assert_eq!(sizes["norm_after"], 2 * 170);
    }

    #[test]
    fn policy_capture_separates_model_parameters_and_time_varying_inputs() {
        let count = |h, key| {
            layout(2048, h, true)
                .into_iter()
                .find_map(|(name, n)| (name == key).then_some(n))
        };
        for h in [1, 64] {
            assert_eq!(count(h, "actor_weights"), Some(7_514_941));
            assert_eq!(count(h, "critic_weights"), Some(76_801));
            let rows = 2048 * u64::from(h);
            assert_eq!(count(h, "pre"), Some(170 * rows));
            assert_eq!(count(h, "noise"), Some(29 * rows));
            assert_eq!(count(h, "policy"), Some(29 * rows));
        }
        assert!(!layout(2048, 64, false).iter().any(|(k, _)| *k == "policy"));
    }
}

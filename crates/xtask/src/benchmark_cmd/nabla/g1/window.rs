// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Checked open-loop returns and action gradients from the upstream trainer.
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
}

fn adapter() -> PathBuf {
    crate::repo_root().join("examples/benchmarks/unitree_g1/first_order/joystick_window.py")
}

fn layout(n: u32, h: u32) -> [(&'static str, u64); 11] {
    let worlds = u64::from(n);
    let rows = worlds * u64::from(h);
    [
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
    ]
}

fn source() -> Result<String> {
    Ok(format!(
        "nablapo\t{NABLAPO}\nadapter\t{}\n",
        hash(&adapter())?
    ))
}

impl Request {
    pub(in crate::benchmark_cmd::nabla) fn invoke(
        &self,
        mut cmd: Command,
        dir: &Path,
        out: &Path,
    ) -> Result<()> {
        let id = source()?;
        let stamp = device_stamp(&mut cmd)?;
        fs::create_dir(out)?;
        checked(
            cmd.env("PYTHONPATH", dir.join("src"))
                .env("XLA_FLAGS", "--xla_gpu_deterministic_ops=true")
                .env_remove("DK_ENGINE")
                .env_remove("DK_FIXTURES")
                .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
                .arg(adapter())
                .arg(out)
                .arg(self.worlds.to_string())
                .arg(self.horizon.to_string())
                .arg(self.seed.to_string()),
        )?;
        ensure!(id == source()?, "window adapter changed during capture");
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
        for (name, _) in layout(self.worlds, self.horizon) {
            record(&format!("{name}.bin"))?;
        }
        fs::write(out.join("sha256.tsv"), hashes)?;
        Ok(())
    }

    pub(in crate::benchmark_cmd::nabla) fn report(&self, out: &Path) -> Result<()> {
        let (horizon, seed) = check(out, self.worlds)?;
        ensure!(
            horizon == self.horizon && seed == self.seed,
            "window configuration mismatch"
        );
        Ok(())
    }
}

fn count(meta: &Fields, key: &str) -> Result<u32> {
    Ok(meta
        .get(key)
        .with_context(|| format!("missing {key}"))?
        .parse()?)
}

/// Verify identity, physics settings, dimensions and contents before any device copies.
pub(crate) fn check(out: &Path, worlds: u32) -> Result<(u32, u32)> {
    let hashes = fields(&fs::read_to_string(out.join("sha256.tsv"))?, "path\tsha256")?;
    for name in ["identity.tsv", "provenance.tsv", "window.tsv"] {
        checked_file(out, &hashes, name)?;
    }
    ensure!(
        source()? == fs::read_to_string(out.join("identity.tsv"))?,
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
    for (name, width) in layout(worlds, h) {
        ensure!(
            checked_file(out, &hashes, &format!("{name}.bin"))? == 4 * width,
            "incorrect {name} extent"
        );
    }
    println!("NablaPO open-loop window, {worlds} worlds × {h} intervals, seed {seed}");
    Ok((h, seed))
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

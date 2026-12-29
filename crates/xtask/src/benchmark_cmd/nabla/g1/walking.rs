// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Evaluate the upstream G1 walking physics on the same checked input and
//! seed bits as the tree comparison. The original trainer uses the forest
//! backend with distinct normal and saturated-actuator derivatives.
use super::{Capture, checked_file, fields, hash, inspect, pin};
use crate::benchmark_cmd::{cuda_builds::checked, nabla::NABLAPO};
use anyhow::{Context, Result, ensure};
use std::{
    fmt::Write,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const RETURNS: &[(&str, u64)] = &[
    ("ticks", 440),
    ("next_q", 36),
    ("next_v", 35),
    ("next_w", 35),
    ("qn", 36),
    ("xp", 93),
    ("xq", 124),
    ("cv", 186),
    ("sc", 93),
    ("cot_qn", 36),
    ("cot_xp", 93),
    ("cot_xq", 124),
    ("cot_cv", 186),
    ("cot_sc", 93),
    ("kin_q", 36),
    ("kin_v", 35),
    ("full_q", 36),
    ("full_v", 35),
    ("full_u", 29),
    ("grad_q", 36),
    ("grad_v", 35),
    ("grad_u", 29),
    ("features", 627),
    ("context", 72),
    ("cot_task", 225),
    ("task", 225),
    ("grad_reward", 627),
    ("grad_task", 627),
    ("cycle_input", 131),
    ("cycle_context", 72),
    ("events", 97),
    ("motor", 29),
    ("warm", 35),
    ("cot_cycle", 360),
    ("cycle", 360),
    ("grad_cycle", 131),
    ("sensor_seed", 567),
];
const CONSTANTS: &str = "2621b0e51e7c3ea3e1c7dcb05bcc9ffbbf816f7c76fe68c7f2ea676d95e6f7b0";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(in crate::benchmark_cmd::nabla) struct Request {
    /// Checked input and cotangent bundle from the G1 tree command.
    #[arg(long)]
    inputs: PathBuf,
    #[arg(long, default_value_t = 4096, value_parser = super::super::g1_width)]
    worlds: u32,
    /// Seed for the independent task probes, actions, output cotangents and displacements.
    #[arg(long, default_value_t = 20261228)]
    task_seed: u32,
    /// Retain production XLA reduction order instead of the reproducible comparison setting.
    #[arg(long)]
    default_reductions: bool,
}

fn adapter() -> PathBuf {
    crate::repo_root().join("examples/benchmarks/unitree_g1/first_order/joystick_interval.py")
}

fn identity(inputs: &Path, task_seed: u32, ordered: bool) -> Result<String> {
    Ok(format!(
        "nablapo\t{NABLAPO}\ntask_seed\t{task_seed}\nordered\t{ordered}\ninputs\t{}\nadapter\t{}\n",
        hash(&inputs.join("sha256.tsv"))?,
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
        let inputs = self.inputs.canonicalize()?;
        let capture = inspect(&inputs, self.worlds, false)?;
        capture.check_exact_adjoint()?;
        let id = identity(&inputs, self.task_seed, !self.default_reductions)?;
        fs::create_dir(out)?;
        pin(&mut cmd, Some(&inputs))?;
        checked(
            cmd.env("PYTHONPATH", dir.join("src"))
                .env(
                    "XLA_FLAGS",
                    format!("--xla_gpu_deterministic_ops={}", !self.default_reductions),
                )
                .env_remove("DK_ENGINE")
                .env_remove("DK_FIXTURES")
                .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
                .arg(adapter())
                .arg(&inputs)
                .arg(out)
                .arg(self.worlds.to_string())
                .arg(self.task_seed.to_string())
                .args(capture.cases),
        )?;
        ensure!(
            id == identity(&inputs, self.task_seed, !self.default_reductions)?,
            "inputs or reference adapter changed during execution"
        );
        fs::write(out.join("identity.tsv"), id)?;
        let mut manifest = String::from("path\tsha256\n");
        let mut record = |key: &str| -> Result<()> {
            writeln!(manifest, "{key}\t{}", hash(&out.join(key))?)?;
            Ok(())
        };
        record("identity.tsv")?;
        record("forest.tsv")?;
        for case in capture.cases {
            for (field, _) in RETURNS {
                record(&format!("{case}/{field}.bin"))?;
            }
        }
        fs::write(out.join("sha256.tsv"), manifest)?;
        Ok(())
    }

    pub(in crate::benchmark_cmd::nabla) fn report(&self, out: &Path) -> Result<()> {
        let capture = inspect(&self.inputs, self.worlds, false)?;
        check(&capture, &self.inputs, out, self.worlds)?;
        ensure!(
            fs::read_to_string(out.join("identity.tsv"))?
                == identity(&self.inputs, self.task_seed, !self.default_reductions)?,
            "unexpected task seed or reduction setting"
        );
        Ok(())
    }
}

pub(crate) fn check(capture: &Capture, inputs: &Path, out: &Path, worlds: u32) -> Result<()> {
    capture.check_exact_adjoint()?;
    let sums = fields(&fs::read_to_string(out.join("sha256.tsv"))?, "path\tsha256")?;
    for name in ["forest.tsv", "identity.tsv"] {
        checked_file(out, &sums, name)?;
    }
    let meta = fields(&fs::read_to_string(out.join("forest.tsv"))?, "key\tvalue")?;
    let task_seed = meta
        .get("task.seed")
        .context("missing task seed")?
        .parse::<u32>()?;
    let ordered = meta
        .get("task.ordered")
        .context("missing task reduction setting")?
        .parse::<bool>()?;
    ensure!(
        fs::read_to_string(out.join("identity.tsv"))? == identity(inputs, task_seed, ordered)?,
        "wrong NablaPO inputs, task seed, checkout or adapter version"
    );
    println!("NablaPO task seed {task_seed}, XLA deterministic reductions {ordered}");
    check_engine(&meta)?;
    for case in capture.cases {
        let count = |key: &str| -> Result<u32> {
            let name = format!("{case}.{key}");
            Ok(meta
                .get(&name)
                .with_context(|| format!("missing {name}"))?
                .parse()?)
        };
        for (key, expected) in [
            ("fwd_calls", 1),
            ("fwd_worlds", worlds),
            ("bwd_calls", 1),
            ("bwd_rows", worlds),
            ("full.bwd_calls", 1),
            ("full.bwd_rows", worlds),
            ("full.nonfinite_rows", 0),
            ("full.replay_mismatch_worlds", 0),
            ("tape_records", 4 * worlds),
            ("fwd_unsupported_worlds", 0),
            ("nonfinite_rows", 0),
            ("replay_mismatch_worlds", 0),
            ("fwd_contact_overflow_worlds", 0),
            ("fwd_row_overflow_worlds", 0),
        ] {
            ensure!(count(key)? == expected, "unexpected {case}.{key} count");
        }
        for (field, width) in RETURNS {
            ensure!(
                checked_file(out, &sums, &format!("{case}/{field}.bin"))?
                    == u64::from(worlds) * 4 * width,
                "wrong shape for {case}/{field}"
            );
        }
        println!(
            "NablaPO forest {case} {worlds} worlds, refactored {}, nonconverged {}, singular {}",
            count("refact_records")?,
            count("nonconv_records")?,
            count("singular_records")?
        );
    }
    Ok(())
}

pub(super) fn check_engine(meta: &super::Fields) -> Result<()> {
    for (key, expected) in [
        ("task.recipe", "demos/joystick_early"),
        ("task.matmul", "highest"),
        ("engine", "forest"),
        ("consts_sha256", CONSTANTS),
        ("iterations", "10"),
        ("substeps", "4"),
        ("normal", "3"),
        ("clamp_kv", "0"),
        ("clamp_soft", "None"),
        ("grad_decay", "1.0"),
        ("kinematics", "True"),
        ("cone_mu", "0.0"),
        ("impulse_clip", "None"),
        ("packages.nablaengine", "1.0.5"),
        ("packages.mujoco", "3.17.0"),
        ("packages.jax", "0.12.0.1"),
    ] {
        ensure!(
            meta.get(key).map(String::as_str) == Some(expected),
            "unexpected forest setting {key} = {:?}",
            meta.get(key)
        );
    }
    Ok(())
}

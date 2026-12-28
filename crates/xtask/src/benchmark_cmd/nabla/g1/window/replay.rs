// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Exclude sampling from both measurements. Apply the input substitution
//! only to an isolated reference tree. A replay cannot serve as an oracle.

use super::{
    adapter, check, checked, device_stamp, hash, layout, learner_layout, validate_timings,
};
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(in crate::benchmark_cmd::nabla) struct Request {
    /// Checked joystick-window capture with --policy and --update.
    #[arg(long)]
    capture: PathBuf,
    #[arg(long, value_parser=clap::value_parser!(u32).range(1..=8192))]
    worlds: u32,
    #[arg(long, default_value_t = 7, value_parser=clap::value_parser!(u32).range(1..=1000))]
    timing_repeats: u32,
}

fn patch() -> PathBuf {
    adapter(false).with_file_name("replay_draws.patch")
}

fn stage(dir: &Path, scratch: &Path) -> Result<()> {
    let archive = scratch.join("sources.tar");
    checked(
        Command::new("git")
            .current_dir(dir)
            .arg("archive")
            .arg("-o")
            .arg(&archive)
            .args([super::NABLAPO, "src", "NOTICE", "LICENSE"]),
    )?;
    checked(
        Command::new("tar")
            .current_dir(scratch)
            .args(["-xf", "sources.tar"]),
    )?;
    for name in [
        "joystick_policy.py",
        "joystick_update.py",
        "joystick_window.py",
        "nablapo_regression.py",
    ] {
        fs::copy(adapter(false).with_file_name(name), scratch.join(name))?;
    }
    checked(
        Command::new("git")
            .current_dir(scratch)
            .env(
                "GIT_CEILING_DIRECTORIES",
                scratch.parent().unwrap_or(scratch),
            )
            .args(["apply", "--unidiff-zero", "-p1"])
            .arg(patch()),
    )
}

impl Request {
    fn reference(&self) -> Result<(u32, u32, String)> {
        let (h, seed, policy, update) = check(&self.capture, self.worlds)?;
        ensure!(policy && update, "expected an original learner capture");
        let id = format!(
            "mode\trecorded-draws\ncapture\t{}\nsubstitution\t{}\n",
            hash(&self.capture.join("sha256.tsv"))?,
            hash(&patch())?,
        );
        Ok((h, seed, id))
    }

    pub(in crate::benchmark_cmd::nabla) fn invoke(
        &self,
        mut cmd: Command,
        dir: &Path,
        out: &Path,
    ) -> Result<()> {
        let (h, seed, id) = self.reference()?;
        let stamp = device_stamp(&mut cmd)?;
        ensure!(
            stamp == fs::read_to_string(self.capture.join("provenance.tsv"))?,
            "different GPU or driver"
        );
        let scratch = tempfile::tempdir()?;
        let root = scratch.path().canonicalize()?;
        stage(dir, &root)?;
        fs::create_dir(out)?;
        checked(
            cmd.env("PYTHONPATH", root.join("src"))
                .env("XLA_FLAGS", "--xla_gpu_deterministic_ops=true")
                .env_remove("DK_ENGINE")
                .env_remove("DK_FIXTURES")
                .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
                .arg(root.join("joystick_update.py"))
                .arg(out)
                .arg(self.worlds.to_string())
                .arg(h.to_string())
                .arg(seed.to_string())
                .arg(self.timing_repeats.to_string())
                .arg(self.capture.canonicalize()?),
        )?;
        fs::write(out.join("provenance.tsv"), stamp)?;
        fs::write(
            out.join("replay.tsv"),
            format!("{id}timing\t{}\n", hash(&out.join("timing.tsv"))?),
        )?;
        Ok(())
    }

    pub(in crate::benchmark_cmd::nabla) fn report(&self, out: &Path) -> Result<()> {
        let (h, _, id) = self.reference()?;
        ensure!(
            fs::read_to_string(out.join("provenance.tsv"))?
                == fs::read_to_string(self.capture.join("provenance.tsv"))?,
            "replay hardware differs"
        );
        let times = out.join("timing.tsv");
        ensure!(
            fs::read_to_string(out.join("replay.tsv"))?
                == format!("{id}timing\t{}\n", hash(&times)?),
            "unexpected replay identity"
        );
        let mut changed = vec![];
        for (name, _) in layout(self.worlds, h, true)
            .into_iter()
            .chain(learner_layout(self.worlds, h))
        {
            let file = format!("{name}.bin");
            if hash(&self.capture.join(&file))? != hash(&out.join(file))? {
                changed.push(name);
            }
        }
        ensure!(changed.is_empty(), "replay changed fields {changed:?}");
        validate_timings(&fs::read_to_string(times)?, self.timing_repeats)?;
        println!(
            "Verified recorded-draw NablaPO update for {} worlds × {h} controls",
            self.worlds
        );
        Ok(())
    }
}

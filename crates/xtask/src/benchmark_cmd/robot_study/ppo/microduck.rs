// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fifteen-motor flat walking. The checkpoint initializes the reference
//! environment. Both measured learners use the shared hosted linear policy.

use super::{Fixture, Pair};
use anyhow::{Result, ensure};
use std::{fs, path::PathBuf, process::Command};

const TASK: &str = "Mjlab-Velocity-Flat-MicroDuck";

// Pollen numbers the initial rollout update zero. Its 6th and final
// checkpoint initializes the environment for the matched hosted policy.
const SETUP_UPDATES: u32 = 6;
const SETUP_WORLDS: u32 = 1024;
const SETUP_SEED: u32 = 42;

fn walking_checkpoint(f: &Fixture<'_>, python: &std::path::Path) -> Result<PathBuf> {
    if let Some(path) = &f.ctx.external.ppo_walking_checkpoint {
        ensure!(
            path.is_file(),
            "missing walking checkpoint {}",
            path.display()
        );
        return Ok(path.canonicalize()?);
    }
    let train = f.ctx.out.join("pollen");
    let mut cmd = f.ctx.command(python);
    cmd.env("PYTHONPATH", f.refs.join("warp41"))
        .env("MUJOCO_GL", "disable")
        .arg("examples/benchmarks/microduck_training/run.py")
        .arg(&train)
        .arg("--upstream")
        .arg(f.refs.join("pollen-env"))
        .args(["--no-sync", "--task", TASK])
        .arg("--seed")
        .arg(SETUP_SEED.to_string())
        .arg("--environments")
        .arg(SETUP_WORLDS.to_string())
        .arg("--iterations")
        .arg(SETUP_UPDATES.to_string());
    f.ctx.exec(&mut cmd, "ppo-pollen.log")?;
    let dir = train.join(TASK);
    let meta: serde_json::Value = serde_json::from_slice(&fs::read(dir.join("metrics.json"))?)?;
    let name = format!("model_{}.pt", SETUP_UPDATES - 1);
    ensure!(
        meta["task"] == TASK
            && meta["seed"] == SETUP_SEED
            && meta["device"] == "cuda"
            && meta["environments"] == SETUP_WORLDS
            && meta["iterations"] == SETUP_UPDATES
            && meta["checkpoints"][&name].is_number()
            && dir.join(&name).is_file(),
        "incomplete Pollen setup or missing final {name}"
    );
    Ok(dir.join(name))
}

pub(super) struct Walking<'a> {
    f: &'a Fixture<'a>,
    python: PathBuf,
    checkpoint: PathBuf,
    binned: PathBuf,
}

impl<'a> Walking<'a> {
    pub(super) fn build(f: &'a Fixture<'a>) -> Result<Self> {
        let ctx = f.ctx;
        let python = f.refs.join("pollen-env/.venv/bin/python");
        let checkpoint = walking_checkpoint(f, &python)?;
        let walking = Self {
            binned: f.binned()?,
            f,
            python,
            checkpoint,
        };
        let mut cmd = walking.command(8, 17, 1);
        let trace = tempfile::tempdir_in(&ctx.out)?;
        cmd.arg("--walking-contact")
            .arg(trace.path().join("build"))
            .arg("--walking-servo-build")
            .arg(ctx.out.join("servo"))
            .arg("--build-walking-policy")
            .arg("--cccl-include")
            .arg(&f.include)
            .arg("--cudart-dir")
            .arg(&f.lib);
        ctx.exec(&mut cmd, "ppo-walking.log")?;
        f.fingerprints(&[
            &walking.checkpoint,
            &ctx.out.join("walking/walking-contact.cubin"),
            &ctx.out.join("walking/newton/walking-newton.cubin"),
            &ctx.out.join("servo/walking-servo.cubin"),
            &ctx.out.join("policy/microduck_policy.cubin"),
            &ctx.out.join("policy/policy_actor.cubin"),
            &ctx.out.join("policy/update/policy_update.cubin"),
        ])?;
        Ok(walking)
    }

    fn command(&self, worlds: usize, seed: u64, samples: usize) -> Command {
        let ctx = self.f.ctx;
        let mut cmd = self.f.verify("microduck-cuda");
        cmd.arg(&ctx.compiler)
            .arg(&ctx.msl)
            .arg(ctx.out.join("walking"))
            .arg("--nvcc")
            .arg(&self.f.nvcc)
            .arg("--cuda-arch")
            .arg(&ctx.machine.arch)
            .arg("--binned")
            .arg(&self.binned)
            .arg("--walking-policy-build")
            .arg(ctx.out.join("policy"))
            .arg("--walking-reference")
            .arg(&self.python)
            .arg(&self.checkpoint)
            .arg("--walking-worlds")
            .arg(worlds.to_string())
            .arg("--walking-seed")
            .arg(seed.to_string())
            .arg("--timing-samples")
            .arg(samples.to_string())
            .args(["--ppo-epochs", "5"]);
        cmd
    }

    pub(super) fn acquire(&self, pair: &Pair) -> Result<()> {
        let ctx = self.f.ctx;
        let replay = ctx.out.join(&pair.logs).join("replays");
        fs::create_dir(&replay)?;
        let first = pair.tapes.path().join("warp-first");
        for (order, suffix) in [("warp-first", ""), ("rumoca-first", "-repeat")] {
            let mut cmd = self.command(self.f.worlds, pair.seed, 5);
            let record = pair.tapes.path().join(format!("record{suffix}"));
            cmd.args([
                "--replay-walking",
                "--default-warp-control",
                "--compare-nondeterministic",
            ])
            .arg("--walking-servo-cubin")
            .arg(ctx.out.join("servo/walking-servo.cubin"))
            .arg("--walking-contact")
            .arg(pair.tapes.path().join(order))
            .arg("--walking-record-live")
            .arg(&record);
            if self.f.worlds == 8192 {
                cmd.arg("--reuse-physics-graphs");
            }
            if order == "rumoca-first" {
                cmd.arg("--walking-native-first").arg(&first);
            }
            ctx.exec(&mut cmd, &pair.log(order))?;
            for name in ["warp", "rumoca"] {
                fs::rename(record.join(name), replay.join(format!("{name}{suffix}")))?;
            }
        }
        Ok(())
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Experimental MicroDuck walking with the 14-joint BAM fixture and 8-decision ∇PO windows.

mod artifacts;
mod trainer;

use super::{Context, Engine, Sample, nabla};
use anyhow::{Result, ensure};
use std::{path::Path, process::Command};

const SCRIPT: &str = "examples/benchmarks/microduck_training/first_order/reference/study.py";
const HORIZON: u64 = 8;

struct Trial<'a> {
    ctx: &'a Context,
    env: &'a nabla::Environment,
    seed: u64,
    worlds: u32,
    updates: u32,
}

impl Trial<'_> {
    fn transitions(&self) -> u64 {
        u64::from(self.worlds) * u64::from(self.updates) * HORIZON
    }

    fn adapter(&self, mode: &str, out: &Path) -> Command {
        let mut cmd = self.ctx.command(&self.env.python);
        self.env.configure(&mut cmd);
        cmd.args([SCRIPT, mode, "--engine"])
            .arg(&self.env.checkout)
            .arg("--po")
            .arg(&self.env.po)
            .arg("--worlds")
            .arg(self.worlds.to_string())
            .arg("--updates")
            .arg(self.updates.to_string())
            .arg("--seed")
            .arg(self.seed.to_string())
            .arg("--out")
            .arg(out);
        cmd
    }

    fn sample(
        &self,
        engine: Engine,
        policy: &Path,
        seconds: f64,
        evidence: &Path,
    ) -> Result<Sample> {
        let name = format!("score-{}", self.seed);
        let score = self.ctx.out.join(&name);
        let mut cmd = self.adapter("evaluate", &score);
        self.ctx
            .exec(cmd.arg("--policy").arg(policy), &format!("{name}.log"))?;
        let source = match engine {
            Engine::Nabla => self.ctx.out.join(format!("seed-{}", self.seed)),
            Engine::Rumoca => self.ctx.out.join("projection"),
            Engine::Warp => anyhow::bail!("missing Warp BAM pullback"),
        };
        artifacts::same_engine(&source, &score)?;
        let quality = artifacts::score(self, &score, policy)?;
        Ok(Sample {
            engine,
            seed: self.seed,
            block: "full".into(),
            seconds,
            quality,
            curve: Default::default(),
            evidence: evidence.strip_prefix(&self.ctx.out)?.into(),
            transitions: self.transitions(),
        })
    }

    fn reference(&self) -> Result<Sample> {
        let name = format!("seed-{}", self.seed);
        let run = self.ctx.out.join(&name);
        self.ctx
            .exec(&mut self.adapter("train", &run), &format!("{name}.log"))?;
        let policy = run.join(format!("ckpt/actor_{:06}.npz", self.updates));
        let evidence = run.join("training.json");
        let seconds = artifacts::training(self, &policy, &evidence)?;
        self.sample(Engine::Nabla, &policy, seconds, &evidence)?
            .upstream_clock(&run, self.updates)
    }
}

fn acquire(ctx: &Context, worlds: usize, engine: Engine) -> Result<Vec<Sample>> {
    let worlds = u32::try_from(worlds)?;
    ensure!(worlds > 0 && !ctx.seeds.is_empty(), "empty walking study");
    let env = nabla::engine(ctx)?;
    let mut samples = Vec::new();
    for &seed in &ctx.seeds {
        u32::try_from(seed)?;
        let trial = Trial {
            ctx,
            env: &env,
            worlds,
            seed,
            updates: if ctx.smoke { 3 } else { 600 },
        };
        samples.push(match engine {
            Engine::Nabla => trial.reference()?,
            Engine::Rumoca => trainer::run(&trial)?,
            Engine::Warp => anyhow::bail!("missing Warp BAM pullback"),
        });
    }
    Ok(samples)
}

pub(super) fn run(ctx: &Context, worlds: usize) -> Result<Vec<Sample>> {
    acquire(ctx, worlds, Engine::Nabla)
}

pub(super) fn native(ctx: &Context, worlds: usize) -> Result<Vec<Sample>> {
    acquire(ctx, worlds, Engine::Rumoca)
}

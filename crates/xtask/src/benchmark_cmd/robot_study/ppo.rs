// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Complete PPO updates. Each acquisition uses the ordinary verification
//! commands and a fresh set of matching logs and live trajectory checks.

mod agibot;
mod g1;
mod microduck;
mod samples;
mod setup;

use super::{Context, Engine, Robot, Sample};
use anyhow::{Result, ensure};
use setup::Fixture;
use std::{collections::BTreeSet, fmt::Write, fs, path::PathBuf};

#[derive(clap::Args, Clone, Debug, Default, PartialEq, Eq)]
#[group(id = "PpoExternal")]
pub(super) struct External {
    /// External PPO references. Defaults to the study cache under ppo.
    #[arg(long)]
    ppo_references: Option<PathBuf>,
    /// CUDA 13.4.92 nvcc with CCCL 3.4.3 for PPO physics. Installed in the reference cache by default.
    #[arg(long)]
    ppo_nvcc: Option<PathBuf>,
    /// Optional split-install NVRTC 13.4.92 and nvJitLink library directory for AgiBot.
    #[arg(long)]
    ppo_toolkit_lib: Option<PathBuf>,
    /// CUDA 12.9.86 nvcc for the MJLab learner. Defaults to the study NVCC.
    #[arg(long)]
    ppo_learner_nvcc: Option<PathBuf>,
    /// cuBLASLt from MJLab's locked cu130 installation.
    #[arg(long)]
    ppo_cublaslt: Option<PathBuf>,
    /// cuRAND headers from MJLab's locked cu130 installation.
    #[arg(long)]
    ppo_curand_include: Option<PathBuf>,
    /// Trusted flat-walking Pollen checkpoint for environment setup. Created locally if omitted.
    #[arg(long)]
    ppo_walking_checkpoint: Option<PathBuf>,
}

pub(super) fn run(ctx: &Context, robot: Robot, worlds: usize) -> Result<Vec<Sample>> {
    let width = if robot == Robot::G1 { 4096 } else { 8192 };
    ensure!(
        worlds == 1 || worlds == width,
        "PPO expects 1 or {width} worlds"
    );
    let seeds = ctx.seeds.iter().copied().collect::<BTreeSet<_>>();
    ensure!(
        seeds.len() == ctx.seeds.len()
            && seeds.iter().all(|&s| u32::try_from(s).is_ok())
            && if ctx.smoke {
                seeds.len() == 1
            } else {
                seeds.len() >= 4
            },
        "use distinct 32-bit seeds, one for smoke or four or more for a study"
    );
    ctx.machine.check_driver_for_cuda13()?;
    let fixture = Fixture::new(ctx, robot, worlds)?;
    match robot {
        Robot::G1 => g1::run(&fixture),
        Robot::Microduck => {
            let walking = microduck::Walking::build(&fixture)?;
            paired(&fixture, "microduck", |p| walking.acquire(p))
        }
        Robot::Agibot => {
            let sonic = agibot::Sonic::build(&fixture)?;
            paired(&fixture, "agibot", |p| sonic.acquire(p))
        }
    }
}

struct Pair {
    seed: u64,
    // Raw logs and numeric checks survive after the rollout tapes expire.
    logs: String,
    tapes: tempfile::TempDir,
}

impl Pair {
    fn log(&self, name: &str) -> String {
        format!("{}/{name}.log", self.logs)
    }
}

fn paired(
    f: &Fixture<'_>,
    task: &str,
    acquire: impl Fn(&Pair) -> Result<()>,
) -> Result<Vec<Sample>> {
    let ctx = f.ctx;
    let mut plan = String::new();
    let mut results = Vec::new();
    for &seed in &ctx.seeds {
        writeln!(plan, "{seed} {}", f.worlds)?;
        let pair = Pair {
            seed,
            logs: format!("{seed}/{}", f.worlds),
            tapes: tempfile::tempdir_in(&ctx.out)?,
        };
        let dir = ctx.out.join(&pair.logs);
        fs::create_dir_all(&dir)?;
        acquire(&pair)?;
        let mut reduce = f.verify("training-study");
        reduce
            .arg(task)
            .arg(&ctx.out)
            .arg("--check-pair")
            .arg(seed.to_string())
            .arg(f.worlds.to_string())
            .arg("--sample-report")
            .arg(dir.join("samples.tsv"))
            .arg("--replay-report")
            .arg(dir.join("errors.tsv"));
        ctx.exec(&mut reduce, &pair.log("check"))?;
        results.extend(samples::paired(f, task, &pair)?);
        fs::rename(dir.join("replays"), pair.tapes.path().join("checked"))?;
    }
    fs::write(ctx.out.join("plan.tsv"), plan)?;
    if !ctx.smoke {
        // Recheck the complete cohort, including cross-seed invariants and input hashes.
        let mut reduce = f.verify("training-study");
        reduce
            .arg(task)
            .arg(&ctx.out)
            .arg("--sample-report")
            .arg(ctx.out.join("samples.tsv"));
        ctx.exec(&mut reduce, "ppo-rates.log")?;
    }
    Ok(results)
}

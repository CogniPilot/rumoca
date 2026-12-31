// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Independent G1 pick-up and carry trainer and full-clip evaluator.

mod assessment;
mod quality;
mod setup;
#[cfg(test)]
mod tests;

use super::{Context, Engine, Robot, Sample, curve::Curve, plan::CarryResets};
use crate::benchmark_cmd::{
    microduck_cuda::hash,
    nabla::{ENGINE, NABLAPO},
};
use anyhow::{Context as _, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const EVAL: &str = "eval_hoi_box_nominal.json";
const UPDATES: u32 = 600;
const SMOKE: u32 = 3;

#[derive(clap::Args, Debug, Clone, Default, PartialEq, Eq)]
#[group(id = "NablaExternal")]
pub(super) struct External {
    // Fixed by the benchmark protocol. The general study CLI keeps its original recipe.
    #[arg(skip)]
    pub(super) carry_resets: CarryResets,
    /// Use the existing Python 3.12 interpreter from NablaPO's locked environment.
    #[arg(long)]
    nabla_python: Option<PathBuf>,
    /// Clean NablaPO checkout at the study revision.
    #[arg(long)]
    nabla_po: Option<PathBuf>,
    /// Clean NablaEngine checkout for the paper G1 forward capture.
    #[arg(long)]
    nabla_engine: Option<PathBuf>,
    /// MuJoCo Menagerie root containing the pinned unitree_g1 directory.
    #[arg(long)]
    nabla_menagerie: Option<PathBuf>,
    /// Directory containing the original OmniRetarget robot-object motion.
    #[arg(long)]
    nabla_clips: Option<PathBuf>,
    /// Reuse a local NablaEngine CUDA library cache.
    #[arg(long)]
    nabla_libraries: Option<PathBuf>,
    /// CUDA 12.9.86 nvcc for NablaEngine. Defaults to the study nvcc.
    #[arg(long)]
    nabla_nvcc: Option<PathBuf>,
}

pub(super) struct Environment {
    pub(super) checkout: PathBuf,
    pub(super) python: PathBuf,
    pub(super) lib_cache: PathBuf,
    pub(super) po: PathBuf,
    data: PathBuf,
    menagerie: PathBuf,
    nvcc: PathBuf,
    arch: String,
}

pub(super) fn engine(ctx: &Context) -> Result<Environment> {
    setup::environment(ctx)
}

pub(super) fn clip(ctx: &Context) -> Result<PathBuf> {
    setup::clip(ctx)
}

impl Environment {
    pub(super) fn configure(&self, cmd: &mut Command) {
        for (key, _) in std::env::vars_os() {
            if key.as_encoded_bytes().starts_with(b"DK_") {
                cmd.env_remove(key);
            }
        }
        cmd.env_remove("PYTHONPATH")
            .env("PYTHONDONTWRITEBYTECODE", "1")
            .env("PYTHONNOUSERSITE", "1")
            .env("MUJOCO_GL", "disable")
            .env("JAX_PLATFORMS", "cuda")
            .env("NVCC", &self.nvcc)
            .env("DK_ARCH", &self.arch)
            .env("DK_CACHE_DIR", &self.lib_cache)
            .env("NABLAPO_DATA", &self.data)
            .env("NABLAPO_JAX_CACHE", self.data.join("jax"))
            .env("MENAGERIE_DIR", &self.menagerie)
            .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false");
    }

    fn hoi(&self, ctx: &Context, run: &Path, recipe: Recipe) -> Result<Command> {
        let mut cmd = ctx.xtask();
        self.configure(&mut cmd);
        cmd.env_remove("XLA_PYTHON_CLIENT_MEM_FRACTION")
            .env("XLA_CLIENT_MEM_FRACTION", "0.856")
            .env("XLA_PYTHON_CLIENT_ALLOCATOR", "cuda_async")
            .args(["verify", "nabla"])
            .arg(&self.po)
            .arg(run)
            .arg("--python")
            .arg(&self.python)
            .args(["hoi", "--clips"])
            .arg(clip(ctx)?)
            .arg("--learners")
            .arg(recipe.width.to_string())
            .arg("--collectors")
            .arg(recipe.width.to_string())
            .arg("--updates")
            .arg(recipe.updates.to_string())
            .arg("--seed")
            .arg(recipe.seed.to_string());
        if recipe.robot == Robot::Agibot {
            cmd.arg("--agibot-task")
                .arg(ctx.modules.join("agibot/task"));
        }
        Ok(cmd)
    }

    fn carry_run(&self, ctx: &Context, run: &Path, recipe: Recipe) -> Result<Command> {
        let mut cmd = self.hoi(ctx, run, recipe)?;
        if ctx.nabla.carry_resets == CarryResets::UniformValidFrames {
            cmd.arg("--uniform-frame-resets");
        }
        Ok(cmd)
    }

    fn library(&self, key: &str) -> Result<PathBuf> {
        ensure!(
            key.len() == 20 && key.bytes().all(|c| c.is_ascii_hexdigit()),
            "invalid forest library key"
        );
        Ok(self
            .lib_cache
            .join(format!("libdk_g1_{}_{key}.so", self.arch)))
    }

    fn provenance(&self, ctx: &Context, run: &Path, recipe: Recipe) -> Result<()> {
        let meta: serde_json::Value = serde_json::from_slice(&fs::read(run.join("run.jsonl"))?)?;
        let physics = &meta["task"]["physics"];
        let key = physics["key"]
            .as_str()
            .context("missing forest library key")?;
        ensure!(physics["arch"] == self.arch, "wrong forest architecture");
        let library = self.library(key)?;
        let digest = hash(&library)?;
        let label = super::native::carry_label(recipe.robot)?;
        assessment::check_training_library(
            &ctx.modules.join(format!("{label}-assessment")),
            key,
            &digest,
        )?;
        let last = format!("{:06}.npz", recipe.updates);
        let info = serde_json::json!({
            "nablapo": NABLAPO,
            "engine": "nablaengine==1.0.5",
            "robot": recipe.robot,
            "adapted": recipe.robot == Robot::Agibot,
            "library": library.file_name().and_then(|s| s.to_str()),
            "library_sha256": digest,
            "actor_sha256": hash(&run.join("ckpt").join(format!("actor_{last}")))?,
            "checkpoint_sha256": hash(&run.join("ckpt").join(format!("full_{last}")))?,
            "allocator": "cuda_async",
            "client_mem_fraction": 0.856,
            "preallocate": false,
        });
        fs::write(
            run.join("provenance.json"),
            serde_json::to_vec_pretty(&info)?,
        )?;
        Ok(())
    }
}

#[derive(Clone, Copy)]
struct Recipe {
    robot: Robot,
    width: u32,
    updates: u32,
    seed: u32,
}

pub(super) fn check_plant(ctx: &Context, robot: Robot) -> Result<Environment> {
    let env = engine(ctx)?;
    assessment::verify(ctx, robot, &env)?;
    Ok(env)
}

pub(super) fn run(ctx: &Context, robot: Robot, worlds: usize) -> Result<Vec<Sample>> {
    ensure!(
        matches!(robot, Robot::G1 | Robot::Agibot),
        "the HOI recipe needs a compatible 29-axis humanoid"
    );
    let width = u32::try_from(worlds)?;
    ensure!(width > 0, "the learner needs at least one world");
    let updates = if ctx.smoke { SMOKE } else { UPDATES };
    let env = check_plant(ctx, robot)?;
    let mut samples = Vec::new();
    for &seed in &ctx.seeds {
        let recipe = Recipe {
            robot,
            width,
            updates,
            seed: seed.try_into()?,
        };
        let name = format!("seed-{seed}");
        let run = ctx.out.join(&name);
        ctx.exec(
            &mut env.carry_run(ctx, &run, recipe)?,
            &format!("{name}.log"),
        )?;
        env.provenance(ctx, &run, recipe)?;
        let (seconds, curve) = quality::reference(&run, updates)?;
        // The upstream clock starts after compilation and excludes protocol evaluations.
        // The collector and all exports run inside this clock. Count learner windows once.
        samples.push(
            Sample {
                engine: Engine::Nabla,
                seed,
                block: "full".into(),
                transitions: u64::from(width) * u64::from(updates) * 64,
                seconds,
                evidence: Path::new(&name).join(EVAL),
                quality: curve.summary()?,
                curve,
            }
            .upstream_clock(&run, updates)?,
        );
        setup::evaluator_files(ctx, robot, Some(&run), &env)?;
    }
    Ok(samples)
}

pub(super) fn score(
    ctx: &Context,
    env: &Environment,
    run: &Path,
    seed: u64,
    robot: Robot,
    clock: impl Fn(u32) -> Result<f64>,
) -> Result<Curve> {
    let (reference, recipe) = setup::evaluator(ctx, env, robot)?;
    let checkpoints = quality::checkpoints(run, ctx.smoke)?;
    let mut cmd = env.carry_run(ctx, &reference, recipe)?;
    cmd.arg("--score-native").args(checkpoints.values());
    let log = format!("score-{seed}.log");
    ctx.exec(&mut cmd, &log)?;
    quality::native(&fs::read_to_string(ctx.out.join(log))?, &checkpoints, clock)
}

impl External {
    pub(super) fn cublas(&self, cache: &Path) -> Option<PathBuf> {
        let python = self
            .nabla_python
            .clone()
            .unwrap_or_else(|| cache.join("nabla/venv/bin/python"));
        let lib = python
            .parent()?
            .parent()?
            .join("lib/python3.12/site-packages/nvidia/cublas/lib/libcublas.so.12");
        lib.canonicalize().ok().filter(|p| p.is_file())
    }
}

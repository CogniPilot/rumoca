// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Standalone Rust and Modelica carry training. Only the independent
//! checkpoint assessment invokes the upstream evaluation environment.

use super::{Context, Engine, Robot, Sample, nabla};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context as _, Result, ensure};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const MJCF: &str = "a3_ultra_t3d0.xml";
const A3_SHA: &str = "0ee7c21aa48849fc4deefd405a1c311a3479715781670dc4d7c1ac12f7c51c6b";
const A3_URL: &str = "https://raw.githubusercontent.com/AgibotTech/A3-A3U-robot-model/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/a3_ultra_p1d0/mjcf/a3_ultra_t3d0.xml";
const DEPLOYMENT: &str = "examples/benchmarks/unitree_g1/deployments/carry-record.toml";
const BATCH: usize = 16_384;
const HORIZON: usize = 64;

fn mjcf(ctx: &Context) -> Result<PathBuf> {
    let path = ctx
        .agibot_mjcf
        .clone()
        .unwrap_or_else(|| ctx.cache.join(MJCF));
    if !path.is_file() && ctx.agibot_mjcf.is_none() && !ctx.offline {
        let tmp = tempfile::NamedTempFile::new_in(&ctx.cache)?;
        ctx.exec(
            ctx.command("curl")
                .args([
                    "--fail",
                    "--location",
                    "--silent",
                    "--show-error",
                    "--retry",
                    "3",
                    "--proto",
                    "=https",
                    A3_URL,
                    "-o",
                ])
                .arg(tmp.path()),
            "agibot-download.log",
        )?;
        ensure!(hash(tmp.path())? == A3_SHA, "A3 model digest mismatch");
        tmp.persist_noclobber(&path)?;
    }
    ensure!(
        path.is_file() && hash(&path)? == A3_SHA,
        "expected pinned {MJCF} at {}",
        path.display()
    );
    Ok(path.canonicalize()?)
}

fn build(ctx: &Context, stage: &str, path: &Path) -> Command {
    let mut cmd = ctx.xtask();
    cmd.args(["verify", stage])
        .arg(path)
        .arg("--compiler")
        .arg(&ctx.compiler)
        .arg("--nvcc")
        .arg(&ctx.nvcc)
        .arg("--arch")
        .arg(&ctx.machine.arch);
    cmd
}

fn learner(ctx: &Context, dir: &Path) -> Result<()> {
    for stage in ["projection", "regression"] {
        let mut cmd = build(ctx, "cuda-action-targets", &dir.join(stage));
        ctx.exec(cmd.args(["--stage", stage]), &format!("build-{stage}.log"))?;
    }
    Ok(())
}

fn carry(ctx: &Context, dir: &Path, robot: Robot) -> Result<()> {
    let clip = nabla::clip(ctx)?;
    let cache = ctx.cache.join("build");
    let path = dir.join("physics");
    let mut module = build(ctx, "cuda-g1-carry", &path);
    let mut task = build(ctx, "cuda-g1-hoi", &dir.join("task"));
    if robot == Robot::Agibot {
        let model = mjcf(ctx)?;
        let profile = dir.join("profile");
        ctx.exec(
            ctx.command("cargo")
                .args([
                    "run",
                    "--locked",
                    "--release",
                    "--manifest-path",
                    "infra/benchmarks/agibot/Cargo.toml",
                    "--",
                ])
                .arg(&model)
                .arg(&profile),
            "agibot-plant.log",
        )?;
        module.arg(profile).arg("--agibot");
        task.arg("--agibot-mjcf").arg(model);
    }
    ctx.exec(
        module
            .arg("--msl")
            .arg(&ctx.msl)
            .args([
                "--deployment",
                DEPLOYMENT,
                "--pullback",
                "--pack-root-q",
                "--contact-cache",
                "40",
                "--compile-only",
                "--build-cache",
            ])
            .arg(&cache),
        "build-carry.log",
    )?;
    ctx.exec(
        task.arg("--msl")
            .arg(&ctx.msl)
            .arg("--clips")
            .arg(clip)
            .arg("--physics")
            .arg(path.join("carry.cubin"))
            .arg("--build-cache")
            .arg(cache),
        "build-task.log",
    )?;
    Ok(())
}

// Only share checked immutable modules within a run. Digest the motion and
// contact mask alongside the kernels on every reuse, including --resume.
pub(super) fn artifacts(
    ctx: &Context,
    label: &str,
    entries: &[&str],
    compile: impl FnOnce(&Path) -> Result<()>,
) -> Result<PathBuf> {
    fs::create_dir_all(&ctx.modules)?;
    let target = ctx.modules.join(label);
    let build = || -> Result<()> {
        let tmp = tempfile::tempdir_in(&ctx.modules)?;
        compile(tmp.path())?;
        let ids = digests(tmp.path(), entries)?;
        fs::write(
            tmp.path().join("modules.json"),
            serde_json::to_vec_pretty(&ids)?,
        )?;
        fs::rename(tmp.path(), &target)?;
        Ok(())
    };
    if !target.exists() {
        build()?;
    }
    let expected = serde_json::to_vec_pretty(&digests(&target, entries)?)?;
    ensure!(
        fs::read(target.join("modules.json"))? == expected,
        "{label} module or input changed"
    );
    fs::write(ctx.out.join(format!("{label}-modules.json")), expected)?;
    Ok(target)
}

fn digests<'a>(dir: &Path, entries: &[&'a str]) -> Result<BTreeMap<&'a str, String>> {
    entries
        .iter()
        .map(|&name| Ok((name, hash(&dir.join(name))?)))
        .collect()
}

pub(super) fn carry_label(robot: Robot) -> Result<&'static str> {
    match robot {
        Robot::G1 => Ok("g1"),
        Robot::Agibot => Ok("agibot"),
        Robot::Microduck => anyhow::bail!("expected a carry plant"),
    }
}

pub(super) fn plant(ctx: &Context, robot: Robot) -> Result<PathBuf> {
    let mut sources = vec![
        "physics/carry.cubin",
        "task/task.cubin",
        "task/labels.f32",
        "task/goal.f32",
        "task/motion.f32",
        "task/valid.u8",
    ];
    if robot == Robot::Agibot {
        sources.extend([
            "task/agibot.sha256",
            "task/A3CarryPlant.mo",
            "task/qpos.bin",
        ]);
    }
    let label = carry_label(robot)?;
    artifacts(ctx, label, &sources, |dir| carry(ctx, dir, robot))
}

pub(super) fn run(ctx: &Context, robot: Robot, worlds: usize) -> Result<Vec<Sample>> {
    ensure!(
        matches!(robot, Robot::Agibot | Robot::G1),
        "unsupported native carry rig"
    );
    let learner = artifacts(
        ctx,
        "learner",
        &["projection/targets.cubin", "regression/fit.cubin"],
        |dir| learner(ctx, dir),
    )?;
    let plant = plant(ctx, robot)?;
    let evaluator = (!ctx.native_only)
        .then(|| nabla::check_plant(ctx, robot))
        .transpose()?;
    let mut train = ctx.xtask();
    train
        .args(["verify", "cuda-g1-train"])
        .arg("--physics")
        .arg(plant.join("physics/carry.cubin"))
        .arg("--task")
        .arg(plant.join("task"))
        .arg("--fit")
        .arg(learner.join("regression/fit.cubin"))
        .arg("--targets")
        .arg(learner.join("projection/targets.cubin"))
        .arg("--cublas")
        .arg(&ctx.cublas)
        .arg("--worlds")
        .arg(worlds.to_string())
        .args(["--updates", if ctx.smoke { "3" } else { "600" }])
        .arg("--batch")
        .arg(BATCH.to_string())
        .args([
            "--checkpoint-span",
            "0",
            "--cache-products",
            "--checked-input-slice",
        ]);
    if robot == Robot::Agibot {
        train.arg("--agibot");
    }
    if ctx.mapped_replay {
        train.arg("--mapped-replay");
    }
    let [seed] = *ctx.seeds.as_slice() else {
        anyhow::bail!("expected one carry seed");
    };
    let run = ctx.out.join("training");
    ctx.exec(
        train.arg("--seed").arg(seed.to_string()).arg(&run),
        "training.log",
    )?;
    let updates = if ctx.smoke { 3 } else { 600 };
    let mut sample = result(&run, worlds, updates, seed)?;
    if let Some(env) = evaluator {
        let log = fs::read_to_string(ctx.out.join("training.log"))?;
        sample.curve = nabla::score(ctx, &env, &run, seed, robot, |update| {
            if ctx.smoke {
                Ok(sample.seconds)
            } else {
                checkpoint(&log, update)
            }
        })?;
        sample.quality.extend(sample.curve.summary()?);
    }
    Ok(vec![sample])
}

fn checkpoint(log: &str, update: u32) -> Result<f64> {
    let prefix = format!("checkpoint {update} after ");
    let mut rows = log.lines().filter_map(|line| line.strip_prefix(&prefix));
    let time: f64 = rows
        .next()
        .and_then(|s| s.split_once(" s including logging and weights, "))
        .context("missing checkpoint clock")?
        .0
        .parse()?;
    ensure!(
        time > 0. && time.is_finite() && rows.next().is_none(),
        "invalid checkpoint clock"
    );
    Ok(time)
}

fn elapsed(clock: &str, worlds: usize, updates: usize, seed: u64) -> Result<f64> {
    let mut lines = clock.lines();
    ensure!(
        lines.next() == Some("worlds\thorizon\tupdates\tbatch\tseed\tseconds"),
        "unknown training clock"
    );
    let key = format!("{worlds}\t{HORIZON}\t{updates}\t{BATCH}\t{seed}\t");
    let seconds: f64 = lines
        .next()
        .and_then(|s| s.strip_prefix(&key))
        .context("training clock belongs to a different experiment")?
        .parse()?;
    ensure!(
        lines.next().is_none() && seconds > 0. && seconds.is_finite(),
        "invalid exported training time"
    );
    Ok(seconds)
}

fn result(dir: &Path, worlds: usize, updates: usize, seed: u64) -> Result<Sample> {
    let seconds = elapsed(
        &fs::read_to_string(dir.join("training.tsv"))?,
        worlds,
        updates,
        seed,
    )?;
    let body = fs::read_to_string(dir.join("updates.tsv"))?;
    let mut rows = body.lines();
    ensure!(
        rows.next()
            == Some(
                "update\tseconds\tsteps_per_s\treward\tterminations\tactive\tpolicy_loss\tcritic_loss"
            ),
        "wrong learning curve"
    );
    let steps = (worlds * HORIZON) as u64;
    let mut train = 0.;
    let mut reward = 0.;
    let mut active = 0u64;
    let mut ended = 0u64;
    for update in 1..=updates {
        let fields = rows
            .next()
            .context("truncated learning curve")?
            .split('\t')
            .collect::<Vec<_>>();
        ensure!(
            fields.len() == 8 && fields[0].parse::<usize>()? == update,
            "wrong update {update}"
        );
        let dt: f64 = fields[1].parse()?;
        let rate: f64 = fields[2].parse()?;
        ensure!(
            dt > 0. && (rate * dt - steps as f64).abs() < 1e-5,
            "wrong transition count at {update}"
        );
        reward = fields[3].parse::<f64>()?;
        let done = fields[4].parse::<u64>()?;
        let moved = fields[5].parse::<u64>()?;
        ensure!(
            done <= steps
                && moved <= steps
                && reward.is_finite()
                && fields[6].parse::<f64>()?.is_finite()
                && fields[7].parse::<f64>()?.is_finite(),
            "invalid measurements at update {update}"
        );
        train += dt;
        ended += done;
        active += moved;
    }
    ensure!(
        rows.next().is_none() && train <= seconds,
        "training and export clocks disagree"
    );
    let transitions = steps * updates as u64;
    let quality = BTreeMap::from([
        ("final_step_reward".into(), reward),
        ("active_fraction".into(), active as f64 / transitions as f64),
        ("terminations".into(), ended as f64),
        ("learner_s".into(), train),
    ]);
    let first = fs::read_to_string(dir.join("first-update.tsv"))?;
    let first_s = first
        .strip_prefix("seconds\n")
        .context("missing first update")?
        .trim()
        .parse()?;
    let weights = ["actor.f32", "ema.f32", "critic.f32", "ema-0000.f32"];
    fs::write(
        dir.join("weights.json"),
        serde_json::to_vec_pretty(&digests(dir, &weights)?)?,
    )?;
    Sample {
        engine: Engine::Rumoca,
        seed,
        block: "full".into(),
        transitions,
        seconds,
        evidence: "training/training.tsv".into(),
        quality,
        curve: Default::default(),
    }
    .first_clock(first_s, updates.try_into()?)
}

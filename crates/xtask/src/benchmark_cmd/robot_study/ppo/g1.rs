// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Capture a fresh G1 corpus, then run the paired forward-physics ablation.
//! Both arms execute the same CUDA learner for six consecutive updates.

use super::{Fixture, Sample, samples};
use crate::benchmark_cmd::{nabla::g1, robot_study::nabla};
use anyhow::{Result, bail};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

fn library(cache: &Path, reference: &Path, worlds: usize) -> Result<PathBuf> {
    let capture = g1::inspect(reference, u32::try_from(worlds)?, false)?;
    for entry in fs::read_dir(cache)? {
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == "so")
            && capture.check_split_replay(reference, &path).is_ok()
        {
            return Ok(path);
        }
    }
    bail!(
        "no G1 split library matches the capture under {}",
        cache.display()
    );
}

fn configure(f: &Fixture<'_>, cmd: &mut Command) {
    cmd.arg("--compiler")
        .arg(&f.ctx.compiler)
        .arg("--msl")
        .arg(&f.ctx.msl)
        .arg("--nvcc")
        .arg(&f.nvcc)
        .arg("--arch")
        .arg(&f.ctx.machine.arch);
}

fn build(f: &Fixture<'_>, reference: &Path) -> Result<()> {
    let ctx = f.ctx;
    let trace = ctx.out.join("trace");
    let mut cmd = f.verify("cuda-g1");
    cmd.arg(&trace)
        .arg(reference)
        .args(["--compile-only", "--check-only"]);
    configure(f, &mut cmd);
    ctx.exec(&mut cmd, "ppo-trace.log")?;
    let mut cmd = f.verify("cuda-g1");
    cmd.arg(ctx.out.join("forward"))
        .arg(reference)
        .arg("--trace-build")
        .arg(&trace)
        .args([
            "--check-only",
            "--split",
            "--tiled",
            "--tree",
            "--parallel-build",
            "--integer-deployment",
            "compact",
            "--deployment",
            "examples/benchmarks/robot-training/data/g1-packet.toml",
        ]);
    configure(f, &mut cmd);
    ctx.exec(&mut cmd, "ppo-forward.log")?;
    let mut cmd = f.verify("cuda-g1-ppo");
    cmd.arg("build").arg(ctx.out.join("task"));
    configure(f, &mut cmd);
    ctx.exec(&mut cmd, "ppo-task.log")
}

pub(super) fn run(f: &Fixture<'_>) -> Result<Vec<Sample>> {
    let ctx = f.ctx;
    let env = nabla::engine(ctx)?;
    let reference = ctx.out.join("states");
    let mut cmd = ctx.xtask();
    cmd.args(["verify", "nabla"])
        .arg(&env.checkout)
        .arg(&reference)
        .arg("--python")
        .arg(&env.python)
        .args(["g1", "--worlds"])
        .arg(f.worlds.to_string());
    env.configure(&mut cmd);
    ctx.exec(&mut cmd, "ppo-nabla.log")?;
    let lib = library(&env.lib_cache, &reference, f.worlds)?;
    build(f, &reference)?;
    let learner = f.learner()?;
    let seeds = ctx
        .seeds
        .iter()
        .map(u64::to_string)
        .collect::<Vec<_>>()
        .join(",");
    let mut cmd = f.verify("cuda-g1-ppo");
    cmd.arg("study")
        .arg(&reference)
        .arg(ctx.out.join("task"))
        .arg("--nabla")
        .arg(lib)
        .arg("--rumoca")
        .arg(ctx.out.join("forward"))
        .arg("--policy")
        .arg(&learner.policy)
        .arg("--initial")
        .arg(&learner.initial)
        .arg("--cublaslt")
        .arg(&learner.cublas)
        .args(["--samples", "5", "--updates", "6", "--seeds"])
        .arg(seeds)
        .arg("--output")
        .arg(ctx.out.join("study"));
    if ctx.smoke {
        cmd.arg("--smoke");
    }
    ctx.exec(&mut cmd, "ppo-study.log")?;
    samples::g1(f)
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build each workload with two pinned toolchains. A cache may supply
//! dependencies but never a learner, a trace or a timing measurement.

use super::{Context, Robot};
use crate::benchmark_cmd::{
    cuda_radix::binned::GRADIENT_HEADERS, microduck_cuda::hash, robot_study::native::artifacts,
};
use anyhow::{Context as _, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

pub(super) struct Fixture<'a> {
    pub ctx: &'a Context,
    pub refs: PathBuf,
    pub nvcc: PathBuf,
    pub include: PathBuf,
    pub lib: PathBuf,
    pub worlds: usize,
}

fn absolute(path: &Path) -> Result<PathBuf> {
    std::path::absolute(path).with_context(|| format!("resolve {}", path.display()))
}

impl<'a> Fixture<'a> {
    pub(super) fn new(ctx: &'a Context, robot: Robot, worlds: usize) -> Result<Self> {
        let ext = &ctx.external;
        let refs = absolute(
            &ext.ppo_references
                .clone()
                .unwrap_or_else(|| ctx.cache.join("ppo")),
        )?;
        if robot != Robot::Microduck {
            let learner = ext.ppo_learner_nvcc.as_deref().unwrap_or(&ctx.nvcc);
            ctx.verify_nvcc(learner, "12.9.86", "ppo-learner-nvcc.log")
                .context("MJLab requires --ppo-learner-nvcc from CUDA 12.9.86")?;
        }
        let mut cmd = ctx.command("bash");
        cmd.arg("examples/benchmarks/robot-ppo.sh")
            .arg(&refs)
            .arg(if ctx.offline { "offline" } else { "online" })
            .arg(if robot == Robot::Microduck {
                "microduck"
            } else {
                "mjlab"
            })
            .arg(if ext.ppo_nvcc.is_some() {
                "existing"
            } else {
                "install"
            });
        ctx.exec(&mut cmd, "ppo-setup.log")?;
        let nvcc = match &ext.ppo_nvcc {
            Some(path) => absolute(path)?,
            None => refs.join("cuda-13.4.92/nvidia/cu13/bin/nvcc"),
        };
        let root = nvcc
            .parent()
            .and_then(Path::parent)
            .context("expected CUDA/bin/nvcc")?;
        let include = root.join("include/cccl");
        let lib = if root.join("lib/libcudart.so").is_file() {
            root.join("lib")
        } else {
            root.join("lib64")
        };
        ensure!(
            include.join("cub/cub.cuh").is_file() && lib.join("libcudart.so").is_file(),
            "expected CUDA 13.4.92 and CCCL 3.4.3 under {}",
            root.display()
        );
        ctx.verify_nvcc(&nvcc, "13.4.92", "ppo-nvcc.log")
            .context("PPO physics requires --ppo-nvcc from CUDA 13.4.92")?;
        Ok(Self {
            ctx,
            refs,
            nvcc,
            include,
            lib,
            worlds,
        })
    }

    pub(super) fn verify(&self, name: &str) -> Command {
        let mut cmd = self.ctx.xtask();
        cmd.env("OMP_NUM_THREADS", "1")
            .env("MUJOCO_GL", "disable")
            .env("PYTHONPATH", self.refs.join("warp41"))
            .args(["verify", name]);
        cmd
    }

    pub(super) fn dev(&self, name: &str, target: &Path) -> Command {
        let mut cmd = self.verify(name);
        cmd.arg(&self.ctx.compiler)
            .arg(&self.ctx.msl)
            .arg(target)
            .arg("--arch")
            .arg(&self.ctx.machine.arch)
            .arg("--nvcc")
            .arg(&self.nvcc)
            .arg("--cccl-include")
            .arg(&self.include)
            .arg("--cudart-dir")
            .arg(&self.lib);
        cmd
    }

    pub(super) fn binned(&self) -> Result<PathBuf> {
        const BINARIES: &[&str] = &[
            "binned/binned_apply.cubin",
            "binned/binned_reduce.cubin",
            "binned/librumoca_binned_apply.so",
            "binned/librumoca_binned_reduce.so",
            "binned/librumoca_scatter_graph.so",
        ];
        let headers = GRADIENT_HEADERS.map(|name| format!("binned/generated/{name}"));
        let mut files = BINARIES.to_vec();
        files.extend(headers.iter().map(String::as_str));
        let path = artifacts(self.ctx, "ppo-binned", &files, |root| {
            self.ctx.exec(
                self.dev("cuda-binned", &root.join("binned"))
                    .arg("--aligned-bins"),
                "ppo-binned.log",
            )
        })?;
        Ok(path.join("binned"))
    }

    pub(super) fn mjlab(&self, signals: &Path) -> Command {
        let mut cmd = self.verify("mjlab-agibot");
        cmd.arg(self.refs.join("mjlab"))
            .arg(self.refs.join("a3-089-assets"))
            .arg(signals)
            .arg("--python")
            .arg(self.refs.join("mjlab/.venv/bin/python"))
            .arg("--warp41-libraries")
            .arg(self.refs.join("warp41"));
        cmd
    }

    pub(super) fn learner(&self) -> Result<Learner> {
        let ctx = self.ctx;
        let ext = &ctx.external;
        let nvcc = ext.ppo_learner_nvcc.as_ref().unwrap_or(&ctx.nvcc);
        let cu = self
            .refs
            .join("mjlab/.venv/lib/python3.12/site-packages/nvidia/cu13");
        let cublas = ext
            .ppo_cublaslt
            .clone()
            .unwrap_or_else(|| cu.join("lib/libcublasLt.so.13"));
        let curand = ext
            .ppo_curand_include
            .clone()
            .unwrap_or_else(|| cu.join("include"));
        ensure!(
            cublas.is_file() && curand.join("curand_kernel.h").is_file(),
            "missing MJLab cu130 cuBLASLt or cuRAND headers"
        );
        let initial = ctx.out.join("mlp-reference");
        let policy = ctx.out.join("mlp-replay");
        let task = ctx.out.join("signals");
        ctx.exec(
            &mut self.dev("cuda-mjlab-signals", &task),
            "ppo-signals.log",
        )?;
        let mut capture = self.mjlab(&task.join("signals/policy_signals.cubin"));
        capture
            .args([
                "--worlds",
                "32",
                "--updates",
                "1",
                "--repeats",
                "1",
                "--deterministic",
                "--capture-policy",
            ])
            .arg(&initial);
        ctx.exec(&mut capture, "ppo-capture.log")?;
        let mut build = self.verify("cuda-mjlab-policy");
        build
            .arg(&ctx.compiler)
            .arg(&policy)
            .arg("--arch")
            .arg(&ctx.machine.arch)
            .arg("--nvcc")
            .arg(nvcc)
            .args(["--check", "--capture"])
            .arg(&initial)
            .arg("--cublas-lt")
            .arg(&cublas)
            .arg("--curand-include")
            .arg(curand);
        ctx.exec(&mut build, "ppo-learner.log")?;
        Ok(Learner {
            initial,
            policy,
            cublas,
        })
    }

    pub(super) fn fingerprints(&self, paths: &[&Path]) -> Result<()> {
        use std::fmt::Write;
        let mut files = String::new();
        for path in paths {
            writeln!(files, "{}  {}", hash(path)?, path.display())?;
        }
        fs::write(self.ctx.out.join("ppo-inputs.sha256"), files)?;
        Ok(())
    }
}

pub(super) struct Learner {
    pub initial: PathBuf,
    pub policy: PathBuf,
    pub cublas: PathBuf,
}

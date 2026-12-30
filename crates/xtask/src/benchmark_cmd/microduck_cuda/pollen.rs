// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One isolated source root for the 3.8.1 mesh contact operators, sharing
//! the Modelica support, simplex and feature operations with Sonic.

use super::{Benchmark, CudaTarget, MicroduckCudaArgs, log, stage_compiler};
use anyhow::Result;
use std::{fs, io::Write, path::Path, time::Instant};

const MODEL: &str = "MicroDuckSelfContact";

pub(super) fn build_self_contact(
    bench: &Benchmark,
    root: &Path,
    args: &MicroduckCudaArgs,
) -> Result<()> {
    let dir = args.output.join("self");
    fs::create_dir(&dir)?;
    let target = dir.join("target");
    bench.stage_target(&target, CudaTarget::SelfContact)?;
    let template = target.join("walking_self.cu.jinja");
    let frames = fs::read_to_string(bench.training.join("walking_self_frames.cuh.jinja"))?;
    let source = fs::read_to_string(&template)?;
    fs::write(template, format!("{frames}\n{source}"))?;
    super::super::compile_cuda_scene(
        "microduck/walking-self",
        true,
        || export(bench, root, &dir),
        || bench.compile_cubin(&dir, MODEL, "walking-self.cubin"),
    )
}

fn export(bench: &Benchmark, root: &Path, dir: &Path) -> Result<()> {
    let start = Instant::now();
    let unit = dir.join("model");
    fs::create_dir(&unit)?;
    let shared = root.join("examples/benchmarks/agibot_speed");
    for suffix in ["Support", "Gjk", "Epa", "Manifold"] {
        let name = format!("Agibot089Convex{suffix}.mo");
        fs::copy(shared.join(&name), unit.join(&name))?;
    }
    for entry in ["PollenConvex", "PollenManifold", MODEL] {
        let name = format!("{entry}.mo");
        fs::copy(bench.training.join(&name), unit.join(&name))?;
    }
    let roots = super::super::cuda_radix::resident_sources::walking(
        &bench.library,
        dir,
        &bench.msl,
        MODEL,
        bench.full_source_roots,
    )?;
    let mut command = stage_compiler(&bench.compiler);
    command
        .arg("--cache-dir")
        .arg(dir.join("cache"))
        .arg("compile")
        .arg(unit.join(format!("{MODEL}.mo")))
        .args(["--model", MODEL]);
    for root in roots {
        command.arg("--source-root").arg(root);
    }
    let path = dir.join("export.log");
    let result = log(
        command
            .arg("--target")
            .arg(dir.join("target"))
            .arg("-o")
            .arg(dir.join("generated")),
        &path,
    );
    writeln!(
        fs::File::options().append(true).open(path)?,
        "wall_seconds={:.3}",
        start.elapsed().as_secs_f64()
    )?;
    result
}

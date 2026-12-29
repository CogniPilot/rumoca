// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the G1 and its second free body against recorded contact-start intervals.
use super::{
    checked, compile_with_roots, g1,
    g1_deployment::{self, Policy, Program},
};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// A new build directory or a previous build with --replay.
    output: PathBuf,
    /// Output of verify nabla ... hoi --capture-dynamics.
    reference: PathBuf,
    #[arg(long, required_unless_present = "replay")]
    compiler: Option<PathBuf>,
    #[arg(long, required_unless_present = "replay", requires = "compiler")]
    msl: Option<PathBuf>,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    #[arg(long)]
    deployment: Option<PathBuf>,
    #[arg(long, conflicts_with_all = ["compiler","deployment","compile_only"])]
    replay: bool,
    #[arg(long)]
    compile_only: bool,
}

const PAIRS: &str = "4c598ca8244f196a2ea1368eac6be0e1b2c8f7b52deb8a57796a192db9a85195";
const PROTOCOL: &str = "66822979b8dee91664497fe9f86826240ba8fbabf197ac90d8d7198b427dfa42";

#[derive(Deserialize)]
struct Metadata {
    worlds: usize,
    iterations: usize,
    order: String,
    engine: String,
    version: String,
    key: String,
    actor: String,
    protocol: String,
    pairs: String,
    input: String,
    contacts: String,
    implicit: String,
    constraint: String,
    step1: String,
    step4: String,
}

impl Metadata {
    fn check(&self, dir: &Path) -> Result<()> {
        ensure!(
            self.worlds == 4 * 656
                && self.iterations == 5
                && matches!(self.order.as_str(), "ordered" | "default")
                && self.engine == "forest"
                && self.version == "1.0.5"
                && self.protocol == PROTOCOL
                && self.pairs == PAIRS,
            "expected the nominal five-iteration G1 box scene and contact table"
        );
        ensure!(
            !self.key.is_empty()
                && self.actor.len() == 64
                && self.actor.bytes().all(|b| b.is_ascii_hexdigit()),
            "missing engine or checkpoint identity"
        );
        for (name, expected, count) in [
            ("pairs", &self.pairs, 536 * 4),
            ("input", &self.input, self.worlds * 238),
            ("contacts", &self.contacts, self.worlds * 64 * 9),
            ("implicit", &self.implicit, self.worlds * 902),
            ("constraint", &self.constraint, self.worlds * 1181),
            ("step1", &self.step1, self.worlds * 242),
            ("step4", &self.step4, self.worlds * 254),
        ] {
            let path = dir.join(format!("{name}.bin"));
            ensure!(
                fs::metadata(&path)?.len() == (count * 4) as u64 && hash(&path)? == *expected,
                "wrong length or digest for {name}.bin"
            );
        }
        println!(
            "NablaEngine {} {} model {}, actor {}",
            self.version, self.order, self.key, self.actor
        );
        Ok(())
    }
}

fn compile(root: &Path, args: &Args, cubin: &Path) -> Result<()> {
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let policy = fixture.join("deployments/rtx3090-adjoint.toml");
    ensure!(
        args.arch == "sm_86" || args.deployment.is_some(),
        "supply --deployment for {}",
        args.arch
    );
    let start = Instant::now();
    fs::create_dir(&args.output)?;
    let binding = "g1_tree.cuh";
    g1_deployment::stage(
        root,
        &fixture,
        &args.output.join("target"),
        binding,
        Policy {
            program: Program::Carry,
            integer: None,
            deployment: Some(args.deployment.as_deref().unwrap_or(&policy)),
            warp_maps: false,
        },
    )?;
    let msl = args.msl.as_deref().context("missing MSL root")?;
    let sources = g1::sources(root, &args.output, msl, false)?;
    compile_with_roots(
        args.compiler.as_deref().context("missing compiler")?,
        &args.output,
        &fixture,
        "G1Carry",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )?;
    let generated = start.elapsed().as_secs_f64();
    checked(
        Command::new(&args.nvcc)
            .args([
                "-x",
                "cu",
                "-arch",
                &args.arch,
                "--fmad=false",
                "-Xptxas=-v",
                "--cubin",
            ])
            .arg(args.output.join("generated").join(binding))
            .arg("-o")
            .arg(cubin),
    )?;
    println!(
        "Carry Modelica to CUDA {generated:.3} s, through cubin {:.3} s",
        start.elapsed().as_secs_f64()
    );
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let metadata: Metadata =
        toml::from_str(&fs::read_to_string(args.reference.join("capture.toml"))?)?;
    metadata.check(&args.reference)?;
    let companion = args.reference.join("ordered");
    let compare_orders = metadata.order == "default" && companion.exists();
    if compare_orders {
        let ordered: Metadata =
            toml::from_str(&fs::read_to_string(companion.join("capture.toml"))?)?;
        ordered.check(&companion)?;
        ensure!(
            ordered.order == "ordered"
                && ordered.input == metadata.input
                && ordered.actor == metadata.actor
                && ordered.key != metadata.key,
            "expected distinct deployments on the same actor, states and adjoint seeds"
        );
    }
    let cubin = args.output.join("carry.cubin");
    if !args.replay {
        compile(root, args, &cubin)?;
    }
    if args.compile_only {
        return Ok(());
    }
    checked(
        Command::new("cargo")
            .args([
                "run",
                "--quiet",
                "--locked",
                "--profile",
                "msl-fast",
                "-p",
                "rumoca-exec-cuda",
                "--example",
                "g1_carry",
                "--",
            ])
            .arg(&cubin)
            .arg(&args.reference)
            .args((metadata.order == "ordered").then_some("--ordered"))
            .args(compare_orders.then_some("--compare-orders")),
    )
}

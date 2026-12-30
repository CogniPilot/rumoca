// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Prepare local training programs once, outside all timing probes.

mod agibot;
mod study;

use crate::{run_status, verify_cmd::cargo_target_dir};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::{
    env, fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(Debug, clap::Args, Clone)]
pub(crate) struct Args {
    /// Local trainer activations. Omit to browse the discovered tasks without running them.
    #[arg(long)]
    tasks: Option<PathBuf>,
    #[command(flatten)]
    sources: study::Sources,
    /// Existing Rumoca Lab site with a library directory. Otherwise build the model browser.
    #[arg(long)]
    site: Option<PathBuf>,
    /// Working directory for profiles, recordings and checkpoint files.
    #[arg(long, default_value = "target/lab-training")]
    output: PathBuf,
    /// Listen only on the loopback interface.
    #[arg(long, default_value_t = 48652)]
    port: u16,
}

#[derive(Deserialize, Serialize)]
struct Activation {
    kind: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    program: Option<PathBuf>,
    #[serde(skip_serializing_if = "Option::is_none")]
    assets: Option<PathBuf>,
    #[serde(skip_serializing_if = "Option::is_none")]
    task: Option<PathBuf>,
    #[serde(skip_serializing)]
    mjcf: Option<PathBuf>,
    #[serde(skip_serializing)]
    meshes: Option<PathBuf>,
    #[serde(flatten)]
    other: Map<String, Value>,
}

impl Activation {
    fn assets(&mut self, root: &Path, output: &Path) -> Result<()> {
        if self.kind != "carry"
            || self.other.get("robot").and_then(Value::as_str) != Some("agibot")
            || self.assets.is_some()
        {
            return Ok(());
        }
        let task = root.join(self.task.as_deref().context("missing carry task")?);
        if task.join("rig.json").is_file() && task.join("robot.glb").is_file() {
            return Ok(());
        }
        let mjcf = self
            .mjcf
            .as_deref()
            .context("a headless AgiBot task needs assets or the P1 mjcf and meshes")?;
        let meshes = self
            .meshes
            .clone()
            .or_else(|| {
                let source = root.join(mjcf);
                Some(source.parent()?.parent()?.join("meshes"))
            })
            .context("missing P1 mesh directory")?;
        self.assets = Some(agibot::prepare(root, output, &task, mjcf, &meshes)?);
        Ok(())
    }
}

fn binary(dir: &Path, name: &str) -> PathBuf {
    dir.join(format!("{name}{}", env::consts::EXE_SUFFIX))
}

fn build(root: &Path, args: &[&str]) -> Result<()> {
    let mut cargo = Command::new("cargo");
    cargo
        .current_dir(root)
        .args(["build", "--locked"])
        .args(args);
    run_status(cargo)
}

fn programs(root: &Path, command: &mut Command, tasks: &[Activation]) -> Result<()> {
    let target = cargo_target_dir(root);
    let debug = target.join("debug");
    let examples = target.join("msl-fast/examples");
    eprintln!("Compiling Modelica task discovery and the Lab scheduler");
    build(root, &["-p", "rumoca-lab-codegen"])?;
    command.env("RUMOCA_LAB_CODEGEN", binary(&debug, "rumoca-lab-codegen"));
    if tasks.is_empty() {
        return Ok(());
    }
    build(
        root,
        &[
            "--manifest-path",
            "crates/rumoca-lab/Cargo.toml",
            "--no-default-features",
            "--features",
            "hardware",
            "--bin",
            "rumoca-lab",
        ],
    )?;
    command.env("RUMOCA_LAB", binary(&debug, "rumoca-lab"));
    for (kind, name, key) in [
        ("carry", "g1_adjoint", "RUMOCA_CARRY_TRAINER"),
        (
            "microduck-bam",
            "microduck_first_order",
            "RUMOCA_WALK_TRAINER",
        ),
    ] {
        if tasks
            .iter()
            .any(|t| t.kind == kind && (kind == "carry" || t.program.is_none()))
        {
            eprintln!("Preparing {name} for repeated training runs");
            build(
                root,
                &[
                    "--profile",
                    "msl-fast",
                    "-p",
                    "rumoca-exec-cuda",
                    "--example",
                    name,
                ],
            )?;
            command.env(key, binary(&examples, name));
        }
    }
    command.env("RUMOCA_LAB_XTASK", env::current_exe()?);
    Ok(())
}

fn activations(path: Option<&Path>) -> Result<Vec<Activation>> {
    let Some(file) = path else {
        return Ok(Vec::new());
    };
    let bytes = fs::read(file).with_context(|| format!("reading {}", file.display()))?;
    serde_json::from_slice(&bytes).context("expected an array of local trainer activations")
}

pub(crate) fn run(args: Args, root: &Path) -> Result<()> {
    let mut tasks = activations(args.tasks.as_deref())?;
    args.sources.activate(&mut tasks)?;
    let mut server = Command::new("node");
    server
        .current_dir(root)
        .arg("packages/lab/training/serve.mjs");
    let output = root.join(&args.output);
    let local_catalog = args.site.is_none();
    let site = if let Some(dir) = args.site {
        ensure!(
            dir.join("library/index.html").is_file(),
            "expected a Lab site containing library/index.html"
        );
        dir.canonicalize()?
    } else {
        output.join("site")
    };
    programs(root, &mut server, &tasks)?;
    if local_catalog {
        eprintln!("Collecting training entities from the Modelica library");
        let mut browser = Command::new("node");
        browser
            .current_dir(root)
            .arg("packages/model-browser/build.mjs")
            .arg(site.join("library"))
            .arg("--training")
            .env(
                "RUMOCA_LAB_CODEGEN",
                binary(&cargo_target_dir(root).join("debug"), "rumoca-lab-codegen"),
            );
        run_status(browser)?;
    }
    for task in &mut tasks {
        task.assets(root, &output)?;
    }
    let mut file = tempfile::NamedTempFile::new()?;
    serde_json::to_writer(file.as_file_mut(), &tasks)?;
    server.arg("--tasks").arg(file.path());
    server
        .arg("--site")
        .arg(site)
        .arg("--output")
        .arg(&output)
        .arg("--views")
        .arg(output.join("views"))
        .arg("--port")
        .arg(args.port.to_string());
    run_status(server)
}

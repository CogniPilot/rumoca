// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Obtain map boundaries and uses from the compiler, including shared inputs.

use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::{Table, Value};

#[derive(clap::Args, Debug, Clone, Default)]
pub(super) struct Request {
    /// Price the eligible pointwise stages of this Modelica model.
    #[arg(long)]
    pub(super) modelica: Option<PathBuf>,
    /// Qualified model name, defaulting to the top-level file stem.
    #[arg(long, requires = "modelica")]
    model: Option<String>,
    /// Source tree containing packages used by the model.
    #[arg(long, requires = "modelica")]
    source_root: Option<PathBuf>,
    /// Number of independent copies of the graph, default 1.
    #[arg(long,requires="modelica",value_parser=clap::value_parser!(u32).range(1..))]
    worlds: Option<u32>,
}

fn target(root: &Path, dir: &Path) -> Result<()> {
    let path = root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode/target.toml");
    let mut manifest: Table = fs::read_to_string(path)?.parse()?;
    manifest.remove("partials");
    manifest.remove("files");
    manifest["completion_message"] = Value::String("Map graph written to {{ out_dir }}".to_owned());
    let options: Table = r#"
        [cuda_maps]
        min_points = 1
        block_threads = 128
        [[files]]
        path = "graph.rs"
        template = "graph.rs.jinja"
    "#
    .parse()?;
    manifest.extend(options);
    fs::create_dir(dir)?;
    fs::write(dir.join("target.toml"), toml::to_string(&manifest)?)?;
    fs::copy(
        root.join("examples/benchmarks/compute_identification/graph.rs.jinja"),
        dir.join("graph.rs.jinja"),
    )?;
    Ok(())
}

pub(super) fn stage(root: &Path, compiler: &Path, output: &Path, args: &Request) -> Result<()> {
    let generated = output.join("generated");
    let graph = generated.join("graph.rs");
    let Some(path) = &args.modelica else {
        fs::write(
            graph,
            "pub(super) const MAPS:&[super::workload::Map]=&[];\npub(super) const COMPOSITIONS:&[super::workload::Composition]=&[];\npub(super) const WORLDS:u32=1;\n",
        )?;
        return Ok(());
    };
    let name = args
        .model
        .as_deref()
        .or_else(|| path.file_stem()?.to_str())
        .context("model name is required")?;
    ensure!(!name.is_empty(), "model name is required");
    let profile = output.join("placement-target");
    target(root, &profile)?;
    let mut cmd = Command::new(compiler);
    cmd.arg("compile").arg(path).arg("--model").arg(name);
    if let Some(sources) = &args.source_root {
        cmd.arg("--source-root").arg(sources);
    }
    cmd.arg("--target")
        .arg(profile)
        .arg("--output")
        .arg(generated);
    run_status(cmd)?;
    let mut source = fs::read_to_string(&graph)?;
    let worlds = args.worlds.unwrap_or(1);
    source.push_str(&format!("\npub(super) const WORLDS:u32={worlds};\n"));
    fs::write(graph, source)?;
    Ok(())
}

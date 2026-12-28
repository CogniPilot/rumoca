// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Profile complete derivative products before replaying the selected plan.
use super::{Args, CHECKS, checked, compile};
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

fn module(root: &Path, args: &Args, name: &str) -> Result<PathBuf> {
    let policy = args.output.join(format!("{name}.toml"));
    if name != "selected" {
        fs::write(&policy, format!("[differentiation]\nmode = \"{name}\"\n"))?;
    }
    let build = Args {
        output: args.output.join(name),
        deployment: Some(policy),
        ..args.clone()
    };
    let file = build.output.join("pullback.cubin");
    compile(root, &build, &file)?;
    Ok(file.canonicalize()?)
}

fn probe(root: &Path, args: &Args, modules: &[PathBuf]) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.current_dir(root)
        .args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "check_pullbacks",
            "--",
            if modules.len() == 2 {
                "--identify"
            } else {
                "--validate"
            },
        ])
        .arg(args.output.canonicalize()?)
        .arg(args.worlds.to_string())
        .args(modules)
        .args(CHECKS);
    checked(&mut cmd)
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(args.worlds > 0, "AD profiling needs at least one world");
    fs::create_dir(&args.output)?;
    let mut modules = vec![
        module(root, args, "forward")?,
        module(root, args, "reverse")?,
    ];
    probe(root, args, &modules)?;
    modules.push(module(root, args, "selected")?);
    probe(root, args, &modules)
}

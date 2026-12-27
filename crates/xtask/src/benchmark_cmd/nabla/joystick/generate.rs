// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile the same library functions for replay indexing and target verification.

use super::checked;
use anyhow::Result;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

pub(super) fn fixtures() -> PathBuf {
    crate::repo_root().join("examples/benchmarks/unitree_g1/first_order")
}

struct Program {
    library: &'static str,
    model: &'static str,
    module: &'static str,
    harness: &'static str,
    template: Option<&'static str>,
}

impl Program {
    fn compile(&self, compiler: &Path, stage: &Path) -> Result<Command> {
        let root = crate::repo_root();
        let src = stage.join("src");
        let target = stage.join("target");
        fs::create_dir(&src)?;
        fs::create_dir(&target)?;
        let library = format!("{}.mo", self.library);
        let entry = format!("{}.mo", self.model);
        fs::copy(
            root.join("modelica/Rumoca/ReinforcementLearning")
                .join(&library),
            src.join(library),
        )?;
        fs::copy(fixtures().join(&entry), src.join(&entry))?;

        let functions = root.join("examples/benchmarks/compute_identification/functions");
        fs::copy(functions.join("target.toml"), target.join("target.toml"))?;
        let template = self.template.map_or_else(
            || functions.join("model_ode.rs.jinja"),
            |name| fixtures().join(name),
        );
        fs::copy(template, target.join("model_ode.rs.jinja"))?;
        let owners = "typed_owners.rs.jinja";
        fs::copy(
            root.join("crates/rumoca-phase-codegen/src/templates/rust-ode")
                .join(owners),
            target.join(owners),
        )?;
        let name = format!("Rumoca.ReinforcementLearning.{}", self.model);
        checked(
            Command::new(compiler)
                .arg("compile")
                .arg(src.join(entry))
                .arg("--source-root")
                .arg(&src)
                .args(["--model", &name, "--target"])
                .arg(target)
                .arg("--output")
                .arg(stage),
        )?;
        fs::rename(
            stage.join(format!("{}_ode.rs", name.replace('.', "_"))),
            stage.join(format!("{}.rs", self.module)),
        )?;
        let program = format!("{}.rs", self.harness);
        fs::copy(fixtures().join(&program), stage.join(&program))?;
        checked(Command::new("rustc").current_dir(stage).args([
            "--edition=2024",
            "-O",
            &program,
            "-o",
            self.harness,
        ]))?;
        let mut command = Command::new(stage.join(self.harness));
        command.current_dir(stage);
        Ok(command)
    }
}

pub(super) fn plan(compiler: &Path, stage: &Path) -> Result<()> {
    let program = Program {
        library: "ReplayHistory",
        model: "HistoryAddress",
        module: "address",
        harness: "plan",
        template: None,
    };
    checked(
        program
            .compile(compiler, stage)?
            .args(["history.bin", "1000", "10/asc", "96/desc"]),
    )
}

pub(super) fn targets(compiler: &Path, data: &Path, worlds: u32) -> Result<()> {
    let program = Program {
        library: "ActionTargets",
        model: "TargetOperators",
        module: "operators",
        harness: "verify_targets",
        template: Some("target_operators.rs.jinja"),
    };
    let temp = tempfile::tempdir()?;
    let rows = u64::from(worlds) * 64;
    checked(
        program
            .compile(compiler, temp.path())?
            .arg(data.canonicalize()?)
            .arg(rows.to_string()),
    )
}

pub(super) fn guidance(compiler: &Path, stage: &Path) -> Result<PathBuf> {
    let dir = stage.join("guidance");
    fs::create_dir(&dir)?;
    let library = "VelocityTracking.mo";
    fs::copy(
        crate::repo_root()
            .join("modelica/Rumoca/ReinforcementLearning")
            .join(library),
        dir.join(library),
    )?;
    let entry = "TrackingGuidance.mo";
    fs::copy(fixtures().join(entry), dir.join(entry))?;
    let model = "Rumoca.ReinforcementLearning.TrackingGuidance";
    checked(
        Command::new(compiler)
            .arg("compile")
            .arg(dir.join(entry))
            .arg("--source-root")
            .arg(&dir)
            .args(["--model", model, "--target", "jax-ode", "--output"])
            .arg(&dir),
    )?;
    Ok(dir.join(format!("{}_jax_ode.py", model.replace('.', "_"))))
}

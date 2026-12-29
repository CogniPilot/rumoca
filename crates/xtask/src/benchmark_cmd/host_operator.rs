// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generate checked Rust operators for offline preparation and validation.

use super::cuda_builds::checked;
use anyhow::Result;
use std::{fs, path::Path, process::Command};

pub(super) struct Program<'a> {
    pub fixture: &'a Path,
    pub model: &'a str,
    /// The file under `src` that declares the model.
    pub entry: &'a str,
    pub module: &'a str,
    pub harness: &'a str,
    pub template: Option<&'a str>,
}

impl Program<'_> {
    /// The caller stages exactly the selected Modelica closure under src.
    pub(super) fn compile(&self, root: &Path, compiler: &Path, stage: &Path) -> Result<Command> {
        let stage = stage.canonicalize()?;
        let src = stage.join("src");
        let target = stage.join("target");
        fs::create_dir(&target)?;
        let name = self.model;
        let functions = root.join("examples/benchmarks/compute_identification/functions");
        fs::copy(functions.join("target.toml"), target.join("target.toml"))?;
        let template = self.template.map_or_else(
            || functions.join("model_ode.rs.jinja"),
            |name| self.fixture.join(name),
        );
        fs::copy(template, target.join("model_ode.rs.jinja"))?;
        let owners = "typed_owners.rs.jinja";
        fs::copy(
            root.join("crates/rumoca-phase-codegen/src/templates/rust-ode")
                .join(owners),
            target.join(owners),
        )?;
        checked(
            Command::new(compiler)
                .arg("compile")
                .arg(src.join(self.entry))
                .arg("--source-root")
                .arg(&src)
                .args(["--model", name, "--target"])
                .arg(target)
                .arg("--output")
                .arg(&stage),
        )?;
        fs::rename(
            stage.join(format!("{}_ode.rs", name.replace('.', "_"))),
            stage.join(format!("{}.rs", self.module)),
        )?;
        let program = format!("{}.rs", self.harness);
        fs::copy(self.fixture.join(&program), stage.join(&program))?;
        checked(Command::new("rustc").current_dir(&stage).args([
            "--edition=2024",
            "-O",
            &program,
            "-o",
            self.harness,
        ]))?;
        let mut command = Command::new(stage.join(self.harness));
        command.current_dir(&stage);
        Ok(command)
    }
}

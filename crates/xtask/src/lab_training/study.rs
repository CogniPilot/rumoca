// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind optional local robot-study outputs without changing their evidence.

use super::Activation;
use anyhow::{Context, Result, ensure};
use serde_json::json;
use std::{
    fs,
    path::{Path, PathBuf},
};

#[derive(Debug, clap::Args, Clone)]
pub(super) struct Sources {
    /// Activate the native tasks produced by a local robot-study run.
    #[arg(long)]
    study: Option<PathBuf>,
    /// Local cuBLAS library used for the study's carry tasks.
    #[arg(long, requires = "study")]
    cublas: Option<PathBuf>,
    /// A3 Ultra P1 source XML. Its sibling meshes directory supplies the visual rig.
    #[arg(long, requires = "study")]
    agibot_mjcf: Option<PathBuf>,
    /// Override the study's widest MicroDuck initial.json, for example to size more worlds.
    #[arg(long, requires = "study")]
    duck_initial: Option<PathBuf>,
    /// Pinned MicroDuck RL checkout including its prepared .venv for the official PPO comparison.
    #[arg(long)]
    pollen: Option<PathBuf>,
}

impl Sources {
    pub(super) fn activate(&self, tasks: &mut Vec<Activation>) -> Result<()> {
        if let Some(dir) = &self.pollen {
            ensure!(
                dir.join(".venv/bin/python").is_file(),
                "expected a prepared Pollen checkout"
            );
            tasks.push(serde_json::from_value(
                json!({"kind":"pollen-ppo","upstream":dir.canonicalize()?}),
            )?);
        }
        let Some(path) = &self.study else {
            return Ok(());
        };
        let study = path.canonicalize()?;
        let modules = study.join("modules");
        ensure!(
            modules.is_dir(),
            "expected a robot-study output with modules"
        );
        let walk = modules.join("microduck");
        if walk.join("walk.cubin").is_file() {
            let initial = match &self.duck_initial {
                Some(path) => path.canonicalize()?,
                None => widest(&study.join("raw"))?,
            };
            tasks.push(serde_json::from_value(
                json!({"kind":"microduck-bam","bundle":walk,"initial":initial}),
            )?);
        }
        for robot in ["g1", "agibot"] {
            if let Some(config) = self.carry(&modules, robot)? {
                tasks.push(config);
            }
        }
        Ok(())
    }

    fn carry(&self, modules: &Path, robot: &str) -> Result<Option<Activation>> {
        let root = modules.join(robot);
        let task = root.join("task");
        if !task.join("task.cubin").is_file() {
            return Ok(None);
        }
        let Some(blas) = &self.cublas else {
            eprintln!("Skipping {robot} carry. Supply --cublas to activate it.");
            return Ok(None);
        };
        if robot == "agibot" && !task.join("robot.glb").is_file() && self.agibot_mjcf.is_none() {
            eprintln!("Skipping AgiBot carry. Supply --agibot-mjcf to build its visual rig.");
            return Ok(None);
        }
        let learner = modules.join("learner");
        Ok(Some(serde_json::from_value(json!({
            "id":format!("{robot}-carry"),"kind":"carry","robot":robot,
            "task":task,"physics":root.join("physics/carry.cubin"),
            "fit":learner.join("regression/fit.cubin"),
            "targets":learner.join("projection/targets.cubin"),
            "cublas":blas.canonicalize()?,"mjcf":self.agibot_mjcf
        }))?))
    }
}

fn width(name: &str) -> Option<u32> {
    let cell = name.strip_prefix("microduck-nablapo-")?;
    let (n, seed) = cell.split_once("-rumoca-seed")?;
    seed.parse::<u32>().ok()?;
    n.parse::<u32>().ok().filter(|&n| n > 0)
}

fn widest(raw: &Path) -> Result<PathBuf> {
    let mut options = Vec::new();
    for item in fs::read_dir(raw)? {
        let item = item?;
        let Some(n) = width(&item.file_name().to_string_lossy()) else {
            continue;
        };
        for run in fs::read_dir(item.path())? {
            let run = run?;
            let path = run.path().join("initial/initial.json");
            if run.file_name().to_string_lossy().starts_with("run-") && path.is_file() {
                options.push((std::cmp::Reverse(n), path));
            }
        }
    }
    options
        .into_iter()
        .min()
        .map(|(_, p)| p)
        .context("no native MicroDuck initial state, supply --duck-initial")
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn select_widest_native_fixture_with_stable_tie_breaking() -> Result<()> {
        let dir = tempfile::tempdir()?;
        for name in [
            "1-rumoca-seed0",
            "256-rumoca-seed1",
            "256-rumoca-seed0",
            "2048-nabla-seed0",
            "8192-rumoca-seedx",
        ] {
            let run = dir
                .path()
                .join(format!("microduck-nablapo-{name}/run-abc/initial"));
            fs::create_dir_all(&run)?;
            fs::write(run.join("initial.json"), "{}")?;
        }
        assert!(
            widest(dir.path())?
                .ends_with("microduck-nablapo-256-rumoca-seed0/run-abc/initial/initial.json")
        );
        Ok(())
    }
}

// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bind a headless carry deployment to its matching articulated P1 visual export.

use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const PLANT: &str = "A3CarryPlant.mo";

pub(super) fn prepare(
    root: &Path,
    output: &Path,
    task: &Path,
    mjcf: &Path,
    meshes: &Path,
) -> Result<PathBuf> {
    let mjcf = root.join(mjcf);
    let meshes = root.join(meshes);
    ensure!(mjcf.is_file(), "missing AgiBot MJCF {}", mjcf.display());
    ensure!(
        meshes.is_dir(),
        "missing AgiBot meshes {}",
        meshes.display()
    );
    publish(&root.join(output), &root.join(task), |stage| {
        let mut cargo = Command::new("cargo");
        cargo
            .current_dir(root)
            .args([
                "run",
                "--quiet",
                "--locked",
                "--release",
                "--manifest-path",
                "examples/benchmarks/agibot/Cargo.toml",
                "--",
            ])
            .arg(mjcf)
            .arg(stage)
            .arg("--meshes")
            .arg(meshes);
        crate::run_status(cargo)
    })
}

fn fingerprint(dir: &Path) -> Result<blake3::Hash> {
    let mut hash = blake3::Hasher::new();
    for name in [PLANT, "rig.json", "robot.glb"] {
        let file = fs::File::open(dir.join(name)).with_context(|| format!("missing {name}"))?;
        let meta = file.metadata()?;
        ensure!(meta.is_file() && meta.len() > 0, "invalid AgiBot {name}");
        hash.update(&meta.len().to_le_bytes()).update_reader(file)?;
    }
    Ok(hash.finalize())
}

fn publish(
    output: &Path,
    task: &Path,
    export: impl FnOnce(&Path) -> Result<()>,
) -> Result<PathBuf> {
    let plant = fs::read(task.join(PLANT))
        .with_context(|| format!("reading {PLANT} in {}", task.display()))?;
    let parent = output
        .ancestors()
        .find(|dir| dir.is_dir())
        .context("missing Lab output parent")?;
    ensure!(
        !parent.canonicalize()?.starts_with(task.canonicalize()?),
        "store Lab assets outside the carry task"
    );
    fs::create_dir_all(output)?;
    let output = output.canonicalize()?;
    let stage = tempfile::tempdir_in(&output)?;
    export(stage.path())?;
    ensure!(
        fs::read(stage.path().join(PLANT))? == plant,
        "AgiBot visual export disagrees with the training plant"
    );
    let key = fingerprint(stage.path())?;
    let dir = output.join(format!("agibot-{key}"));
    if dir.try_exists()? {
        ensure!(
            fingerprint(&dir)? == key,
            "AgiBot assets changed in {}",
            dir.display()
        );
    } else {
        fs::rename(stage.path(), &dir)?;
    }
    Ok(dir)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture(dir: &Path) -> Result<()> {
        fs::write(dir.join(PLANT), "plant")?;
        fs::write(dir.join("rig.json"), "rig")?;
        fs::write(dir.join("robot.glb"), "mesh")?;
        Ok(())
    }

    #[test]
    fn export_reuses_only_identical_assets_outside_the_task() -> Result<()> {
        let task = tempfile::tempdir()?;
        let output = tempfile::tempdir()?;
        fs::write(task.path().join(PLANT), "plant")?;
        assert!(publish(&task.path().join("assets"), task.path(), fixture).is_err());
        let prepare = || publish(output.path(), task.path(), fixture);
        let first = prepare()?;
        assert_eq!(first, prepare()?);
        assert_eq!(fs::read_dir(task.path())?.count(), 1);
        fs::write(first.join("robot.glb"), "edited")?;
        assert!(prepare().is_err());
        assert_eq!(fs::read(first.join("robot.glb"))?, b"edited");
        Ok(())
    }

    #[test]
    fn wrong_plant_and_incomplete_export_leave_no_assets() -> Result<()> {
        let task = tempfile::tempdir()?;
        let output = tempfile::tempdir()?;
        fs::write(task.path().join(PLANT), "different plant")?;
        assert!(publish(output.path(), task.path(), fixture).is_err());
        fs::write(task.path().join(PLANT), "plant")?;
        assert!(
            publish(output.path(), task.path(), |stage| {
                fixture(stage)?;
                fs::remove_file(stage.join("rig.json"))?;
                Ok(())
            })
            .is_err()
        );
        assert_eq!(fs::read_dir(output.path())?.count(), 0);
        Ok(())
    }
}

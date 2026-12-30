// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Gate both carry training backends on the same untimed task and dynamics replay.

use super::{Context, Environment, NABLAPO, Recipe, Robot, SMOKE, hash};
use crate::benchmark_cmd::robot_study::native;
use anyhow::{Context as _, Result, ensure};
use std::{fs, path::Path};

fn files() -> Vec<String> {
    let mut files = vec!["inputs.json".to_string()];
    for case in ["bounds", "perturbed"] {
        for order in ["", "ordered/"] {
            for leaf in [
                "capture.toml",
                "probe.json",
                "pairs.bin",
                "input.bin",
                "contacts.bin",
                "implicit.bin",
                "constraint.bin",
                "step1.bin",
                "step4.bin",
            ] {
                files.push(format!("probes/{case}/{order}{leaf}"));
            }
        }
    }
    let task = "probes/perturbed/ordered";
    files.push(format!("{task}/task.toml"));
    for field in [
        "data", "values", "force", "obs", "seed", "dr", "ds", "smooth", "markers", "gap64",
    ] {
        files.push(format!("{task}/{field}.f32"));
    }
    files
}

fn library_key(dir: &Path) -> Result<String> {
    let deployment: toml::Table = toml::from_str(&fs::read_to_string(dir.join("capture.toml"))?)?;
    deployment
        .get("key")
        .and_then(|s| s.as_str())
        .context("missing forest library key")
        .map(str::to_owned)
}

pub(super) fn check_training_library(root: &Path, key: &str, digest: &str) -> Result<()> {
    let inputs: serde_json::Value = serde_json::from_slice(&fs::read(root.join("inputs.json"))?)?;
    ensure!(
        library_key(&root.join("probes/perturbed"))? == key && inputs["default"] == digest,
        "Trainer used a different forest deployment from the default control probe"
    );
    Ok(())
}

fn inputs(ctx: &Context, env: &Environment, root: &Path, label: &str) -> Result<Vec<u8>> {
    let mut values = std::collections::BTreeMap::from([
        ("device", ctx.machine.uuid.clone()),
        ("arch", ctx.machine.arch.clone()),
        ("nablapo", NABLAPO.to_owned()),
        (
            "native",
            hash(&ctx.modules.join(label).join("modules.json"))?,
        ),
        ("xtask", hash(&ctx.xtask)?),
    ]);
    let fixture = ctx
        .root
        .join("examples/benchmarks/unitree_g1/first_order/hoi");
    for file in [
        "interval.py",
        "capture.py",
        "task_reference.py",
        "reference/controls.py",
        "reference/check_controls.py",
        "reference/assess.py",
        "reference/agibot.py",
        "reference/agibot_scene.py",
    ] {
        values.insert(file, hash(&fixture.join(file))?);
    }
    for (name, suffix) in [("default", ""), ("ordered", "ordered")] {
        let key = library_key(&root.join("probes/perturbed").join(suffix))?;
        ensure!(
            library_key(&root.join("probes/bounds").join(suffix))? == key,
            "Dynamics probes used different {name} libraries"
        );
        values.insert(name, hash(&env.library(&key)?)?);
    }
    Ok(serde_json::to_vec_pretty(&values)?)
}

pub(super) fn verify(ctx: &Context, robot: Robot, env: &Environment) -> Result<()> {
    let label = native::carry_label(robot)?;
    let plant = ctx.modules.join(label);
    let assessment = format!("{label}-assessment");
    let names = files();
    let entries: Vec<_> = names.iter().map(String::as_str).collect();
    let checked = native::artifacts(ctx, &assessment, &entries, |dir| {
        // Capture mode ignores the learner settings and never runs the actor.
        let recipe = Recipe {
            robot,
            width: 1,
            updates: SMOKE,
            seed: 0,
        };
        let mut cmd = env.hoi(ctx, &dir.join("probes"), recipe)?;
        if robot == Robot::G1 {
            cmd.arg("--g1-task").arg(plant.join("task"));
        }
        ctx.exec(
            cmd.args(["--capture-controls", "--assess-native"])
                .arg(plant.join("physics/carry.cubin")),
            &format!("{assessment}.log"),
        )?;
        fs::write(dir.join("inputs.json"), inputs(ctx, env, dir, label)?)?;
        Ok(())
    })?;
    ensure!(
        fs::read(checked.join("inputs.json"))? == inputs(ctx, env, &checked, label)?,
        "{label} replay inputs or deployment changed, use a fresh study"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn trainer_must_use_the_default_library_with_the_same_bytes() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let root = tmp.path();
        let probe = root.join("probes/perturbed");
        fs::create_dir_all(&probe)?;
        fs::write(probe.join("capture.toml"), "key = 'original'")?;
        fs::write(
            root.join("inputs.json"),
            r#"{"default":"first","ordered":"other"}"#,
        )?;
        check_training_library(root, "original", "first")?;
        assert!(check_training_library(root, "ordered", "first").is_err());
        assert!(check_training_library(root, "original", "other").is_err());
        Ok(())
    }
}

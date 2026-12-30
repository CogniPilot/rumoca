// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Labels, pins and checks for the external A3 port of the G1 HOI recipe.

use super::INPUT_SHA;
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Result, ensure};
use std::{fs, path::Path, process::Command};

pub(super) const RETARGET_SHA: &str =
    "3ef1540d22af995b13ccc6e9750cbba755f25a484516367a8222508130142e8f";
const PLANT_SHA: &str = "46493a4ffbd0807329dd91aab848159220801b9f9c9c6cfef0acf5cae917c972";
const VALID_SHA: &str = "6a21be5be27b6c76333b638c97ed22c17644ed47f642f48464f1369d9537cc8a";
const MODEL: &str = "agibot-a3-ultra-p1-carry";

fn inputs(task: &Path) -> Result<()> {
    for (name, expected) in [
        ("A3CarryPlant.mo", PLANT_SHA),
        ("qpos.bin", RETARGET_SHA),
        ("valid.u8", VALID_SHA),
    ] {
        ensure!(
            hash(&task.join(name))? == expected,
            "unexpected A3 input {name}"
        );
    }
    Ok(())
}

pub(super) fn adapt(cmd: &mut Command, task: &Path, mode: &str) -> Result<()> {
    inputs(task)?;
    cmd.arg(
        crate::repo_root()
            .join("examples/benchmarks/unitree_g1/first_order/hoi/reference/agibot.py"),
    )
    .arg(mode)
    .arg(task.canonicalize()?)
    .arg(MODEL)
    .arg(INPUT_SHA);
    Ok(())
}

pub(super) fn validate(out: &Path, task: &Path, starts: &serde_json::Value) -> Result<()> {
    inputs(task)?;
    let info: serde_json::Value = serde_json::from_slice(&fs::read(out.join("agibot.json"))?)?;
    let policy: serde_json::Value =
        serde_json::from_slice(&fs::read(out.join("policy_spec.json"))?)?;
    ensure!(
        policy["robot"]["model"] == MODEL
            && info["model"] == MODEL
            && info["adapter"] == "NablaPO HOI"
            && info["source_clip_sha256"] == INPUT_SHA
            && info["files"]["qpos.bin"] == RETARGET_SHA
            && info["files"]["A3CarryPlant.mo"] == PLANT_SHA
            && info["files"]["valid.u8"] == VALID_SHA
            && starts["clear"] == 320
            && starts["candidates"] == 335
            && starts["settled"] == 307
            && starts["valid"] == 627,
        "unexpected A3 task provenance or contact starts"
    );
    for name in ["labels.f32", "motion.f32", "goal.f32"] {
        ensure!(
            info["files"][name] == hash(&task.join(name))?,
            "changed A3 task data {name}"
        );
    }
    Ok(())
}
